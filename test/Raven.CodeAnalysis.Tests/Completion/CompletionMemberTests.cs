using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class CompletionMemberTests
{
    [Fact]
    public void InstanceLookupIsLazyDistinctAndOrderedAcrossBaseAndInterfacePaths()
    {
        var first = Member("First");
        var second = Member("Second");
        var third = Member("Third");
        var contract = Owner("Contract", null, second, third);
        var parent = Owner("Base", null, first, second);
        var type = Owner("Derived", parent, first, Member("Static", isStatic: true), Member("Hidden", visible: false));
        Set(type, "get_AllInterfaces", ImmutableArray.Create(contract));
        var reads = 0;
        Set(contract, "GetMembers", (Func<object?[]?, object?>)(_ =>
        {
            reads++;
            return ImmutableArray.Create<Symbol>(second, third);
        }));

        var members = CompletionMembers.GetInstanceMembersIncludingBase(type);
        Assert.Same(first, members.First());
        Assert.Equal(0, reads);
        Assert.Equal(new Symbol[] { first, second, third }, members);
        Assert.Equal(1, reads);
        Assert.Equal(new Symbol[] { first, second, third }, members);
        Assert.Equal(2, reads);
    }

    [Fact]
    public void MetadataLookupSeparatesInstanceStaticAndReadablePatternMembers()
    {
        var compilation = Compilation.Create("test", [SyntaxTree.ParseText("")],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var text = compilation.GetTypeByMetadataName("System.String")!;
        var names = CompletionMembers.GetInstanceMembersIncludingBase(text).Select(member => member.Name).ToArray();
        Assert.Contains("Length", names);
        Assert.Contains("Substring", names);
        Assert.DoesNotContain("get_Length", names);
        Assert.DoesNotContain("Empty", names);
        var patterns = CompletionMembers.GetInstanceMembersIncludingBase(text, forPattern: true).Select(member => member.Name).ToArray();
        Assert.Contains("Length", patterns);
        Assert.DoesNotContain("Chars", patterns);
        Assert.DoesNotContain("Substring", patterns);
        Assert.DoesNotContain("Empty", patterns);
        var statics = text.GetMembers().Where(CompletionMembers.IsTypeCompletionMember).Select(member => member.Name).ToArray();
        Assert.Contains("Empty", statics);
        Assert.DoesNotContain("Length", statics);
    }

    [Theory]
    [InlineData("get_Length", MethodKind.PropertyGet, true)]
    [InlineData("set_Name", MethodKind.PropertySet, true)]
    [InlineData("set_Name", MethodKind.InitOnly, true)]
    [InlineData("remove_Changed", MethodKind.EventRemove, true)]
    [InlineData("add_Changed", MethodKind.EventAdd, true)]
    [InlineData("op_Implicit", MethodKind.Conversion, true)]
    [InlineData("op_Addition", MethodKind.UserDefinedOperator, true)]
    [InlineData(".ctor", MethodKind.Constructor, true)]
    [InlineData(".cctor", MethodKind.StaticConstructor, true)]
    [InlineData("Finalize", MethodKind.Ordinary, true)]
    [InlineData("get_Length", MethodKind.Ordinary, false)]
    [InlineData("set_Name", MethodKind.Ordinary, false)]
    [InlineData("remove_Changed", MethodKind.Ordinary, false)]
    [InlineData("add_Changed", MethodKind.Ordinary, false)]
    [InlineData("op_Implicit", MethodKind.Ordinary, false)]
    [InlineData("Get_Value", MethodKind.Ordinary, false)]
    [InlineData("Map", MethodKind.Ordinary, false)]
    public void MethodFilteringReadsTheNameOnce(string name, MethodKind kind, bool hidden)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_MethodKind", kind);
        Set(method, "get_IsConstructor", false);
        ((IdentityProxy)(object)method).ReadOnce.UnionWith(["get_Name", "get_MethodKind"]);
        Assert.Equal(hidden, CompletionMembers.IsSuppressedCompletionMethod(method));
    }

    [Theory]
    [InlineData(false, "", false)]
    [InlineData(false, "M", true)]
    [InlineData(true, "", true)]
    public void ExtensionReceiverIsReadOnce(bool specific, string prefix, bool expected)
    {
        var type = Named("Core", "Receiver");
        Set(type, "get_SpecialType", specific ? SpecialType.System_String : SpecialType.System_Object);
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "receiver");
        Set(parameter, "get_Type", type);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Map");
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        ((IdentityProxy)(object)method).ReadOnce.Add("get_Parameters");
        Assert.Equal(expected, CompletionMembers.ShouldIncludeExtensionMethod(method, prefix));
    }

    [Fact]
    public void MethodInsertionDoesNotRepositionAnExistingArgumentList()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Map");
        Assert.Equal(4, CompletionMembers.GetDefaultCursorOffset(method, "Map()"));
        Assert.Null(CompletionMembers.GetDefaultCursorOffset(method, "Map"));
        Assert.Null(CompletionMembers.GetDefaultCursorOffset(Member("Map"), "Map()"));
    }

    [Fact]
    public void ConstructorAndLambdaUseTheCallableValueType()
    {
        var owner = Named("Core", "Owner");
        var constructor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        Set(constructor, "get_MethodKind", MethodKind.Constructor);
        Set(constructor, "get_ContainingType", owner);
        Assert.Same(owner, SymbolTypeFacts.GetTypeFromSymbol(constructor));
        var lambda = Make<LambdaSymbol>(SymbolKind.Method, "lambda");
        Set(lambda, "get_DelegateType", null);
        Assert.Null(SymbolTypeFacts.GetTypeFromSymbol(lambda));
        Set(lambda, "get_DelegateType", owner);
        Assert.Same(owner, SymbolTypeFacts.GetTypeFromSymbol(lambda));
    }

    [Fact]
    public void TypeAccessRequiresMatchingSymbolAndType()
    {
        var type = Named("Core", "Owner");
        Assert.Same(type, CompletionMembers.TryGetTypeAccessSymbol(type, type));
        Assert.Null(CompletionMembers.TryGetTypeAccessSymbol(type, null));
        Assert.Null(CompletionMembers.TryGetTypeAccessSymbol(Member("Owner"), type));
        var parameter = Parameter("T", 0);
        Assert.Same(parameter, CompletionMembers.TryGetTypeAccessSymbol(parameter, parameter));
    }

    [Theory]
    [InlineData("Optional", 1)]
    [InlineData("Result", 2)]
    public void MissingCarrierArgumentsLeaveTheReceiverIntact(string name, int arity)
    {
        var type = Named("Core", name);
        Set(type, "get_Arity", arity);
        Set(type, "get_IsNullable", false);
        Assert.Same(type, ConditionalAccessBinding.LookupType(type));
    }

    private static EventSymbol Member(string name, bool isStatic = false, bool visible = true)
    {
        var member = Make<EventSymbol>(SymbolKind.Event, name);
        Set(member, "get_IsStatic", isStatic);
        Set(member, "get_CanBeReferencedByName", visible);
        return member;
    }

    private static NamedTypeSymbol Owner(string name, NamedTypeSymbol? parent, params Symbol[] members)
    {
        var type = Named("Core", name);
        Set(type, "get_BaseType", parent);
        Set(type, "GetMembers", members.ToImmutableArray());
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        return type;
    }
}
