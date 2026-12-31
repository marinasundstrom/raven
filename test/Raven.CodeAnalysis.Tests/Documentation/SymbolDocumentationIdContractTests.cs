using System.Collections.Immutable;

using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class SymbolDocumentationIdContractTests
{
    [Fact]
    public void PublicDocumentationIdDistinguishesOverloadsAndRejectsLocals()
    {
        var f = new Fixture();
        var owner = f.Type("Widget");
        var first = f.Method(owner, "Map");
        var second = f.Method(owner, "Map");
        Set(second, "get_Parameters", ImmutableArray.Create(Arg(f.Int)));

        Assert.True(first.TryGetDocumentationId(out var empty));
        Assert.Equal("M:Example.Widget.Map", empty);
        Assert.True(second.TryGetDocumentationId(out var parameterized));
        Assert.Equal("M:Example.Widget.Map(System.Int32)", parameterized);
        Assert.False(Make<LocalSymbol>(SymbolKind.Local, "local").TryGetDocumentationId(out var unsupported));
        Assert.Empty(unsupported);
    }

    [Fact]
    public void DispatchHandlesNamespaceTypeAndUnsupportedSymbols()
    {
        var f = new Fixture();
        Assert.True(DocumentationCommentIdBuilder.TryGetMemberId(f.Namespace, out var ns));
        Assert.Equal("N:Example", ns);
        Assert.True(DocumentationCommentIdBuilder.TryGetMemberId(f.Type("Widget"), out var type));
        Assert.Equal("T:Example.Widget", type);
        Assert.False(DocumentationCommentIdBuilder.TryGetMemberId(f.Global, out var global));
        Assert.Empty(global);
        Assert.False(DocumentationCommentIdBuilder.TryGetMemberId(Make<LocalSymbol>(SymbolKind.Local, "local"), out var local));
        Assert.Empty(local);
    }

    [Fact]
    public void MethodsPreserveGenericOrdinalsRefKindsAndArrayShapes()
    {
        var f = new Fixture();
        var method = f.Method(f.Type("Widget"), "Map");
        var methodParameter = Parameter("U", 0);
        Set(methodParameter, "get_OwnerKind", TypeParameterOwnerKind.Method);
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(array, "get_ElementType", f.Int);
        Set(array, "get_Rank", 2);
        Set(array, "get_FixedLength", null);
        var nonVector = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(nonVector, "get_ElementType", f.Int);
        Set(nonVector, "get_Rank", 1);
        Set(nonVector, "get_IsSZArray", false);
        var fixedArray = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(fixedArray, "get_ElementType", f.Int);
        Set(fixedArray, "get_Rank", 1);
        Set(fixedArray, "get_FixedLength", 4);
        Set(method, "get_Arity", 1);
        Set(method, "get_Parameters", ImmutableArray.Create(Arg(methodParameter), Arg(f.Int, RefKind.In), Arg(array), Arg(nonVector), Arg(fixedArray)));
        Assert.Equal("M:Example.Widget.Map``1(``0,System.Int32@,System.Int32[0:,0:],System.Int32[0:],System.Int32[4])",
            DocumentationCommentIdBuilder.GetMethodMemberId(method));
    }

    [Fact]
    public void SourceAndConstructedExtensionOwnersKeepDeclarationIdentity()
    {
        var f = new Fixture();
        var extension = f.Type("Extensions");
        extension.MarkAsExtensionContainer();
        extension.SetTypeParameters([Parameter("T", 0)]);
        var constructed = new ConstructedNamedTypeSymbol(extension, [f.Int]);
        foreach (var owner in new NamedTypeSymbol[] { extension, constructed })
        {
            Assert.Equal("T:Example.Extensions", DocumentationCommentIdBuilder.GetTypeMemberId(owner));
            var method = f.Method(owner, "Echo");
            Set(method, "get_Arity", 1);
            Set(method, "get_Parameters", ImmutableArray.Create(Arg(f.Int)));
            Assert.Equal("M:Example.Extensions.Echo``1(System.Int32)", DocumentationCommentIdBuilder.GetMethodMemberId(method));
        }
    }

    [Fact]
    public void PropertyFieldEventAndMacroCategoriesRemainDistinct()
    {
        var f = new Fixture();
        var owner = f.Type("Widget");
        var property = Make<PropertySymbol>(SymbolKind.Property, "I.Item");
        Set(property, "get_ContainingType", owner);
        Set(property, "get_Parameters", ImmutableArray.Create(Arg(f.Int)));
        Assert.Equal("P:Example.Widget.I#Item(System.Int32)", DocumentationCommentIdBuilder.GetPropertyMemberId(property));
        var field = Make<FieldSymbol>(SymbolKind.Field, "value");
        Set(field, "get_ContainingType", owner);
        Assert.Equal("F:Example.Widget.value", DocumentationCommentIdBuilder.GetFieldMemberId(field));
        var @event = Make<EventSymbol>(SymbolKind.Event, "Changed");
        Set(@event, "get_ContainingType", owner);
        Assert.Equal("E:Example.Widget.Changed", DocumentationCommentIdBuilder.GetEventMemberId(@event));
        var macro = Make<MacroDeclarationSymbol>(SymbolKind.Macro, "expand");
        Set(macro, "get_ContainingNamespace", f.Namespace);
        Set(macro, "get_Arity", 0);
        Set(macro, "get_Parameters", ImmutableArray.Create(Arg(f.Int)));
        Assert.Equal("M:Example.expand(System.Int32)", DocumentationCommentIdBuilder.GetMacroMemberId(macro));
    }

    [Fact]
    public void GenericArgumentsAndNullableReferencesKeepSignatureIdentity()
    {
        var f = new Fixture();
        var box = f.Type("Box");
        box.SetTypeParameters([Parameter("T", 0)]);
        Assert.Equal("T:Example.Box`1", DocumentationCommentIdBuilder.GetTypeMemberId(box));
        var constructed = new ConstructedNamedTypeSymbol(box, [f.Int]);
        var nullable = new NullableTypeSymbol(f.Object, null, null, null, [], NullableAbiProjection.AnnotatedUnderlyingType);
        var method = f.Method(f.Type("Widget"), "Use");
        Set(method, "get_Parameters", ImmutableArray.Create(Arg(constructed), Arg(nullable)));
        Assert.Equal("M:Example.Widget.Use(Example.Box{System.Int32},System.Object)", DocumentationCommentIdBuilder.GetMethodMemberId(method));
    }

    [Fact]
    public void ConstructorsAndConversionsRetainSpecialNames()
    {
        var f = new Fixture();
        var owner = f.Type("Widget");
        var ctor = f.Method(owner, ".ctor");
        Set(ctor, "get_IsConstructor", true);
        Assert.Equal("M:Example.Widget.#ctor", DocumentationCommentIdBuilder.GetMethodMemberId(ctor));
        Set(ctor, "get_IsStatic", true);
        Assert.Equal("M:Example.Widget.#cctor", DocumentationCommentIdBuilder.GetMethodMemberId(ctor));
        var conversion = f.Method(owner, "op_Explicit");
        Set(conversion, "get_MethodKind", MethodKind.Conversion);
        Assert.Equal("M:Example.Widget.op_Explicit~System.Int32", DocumentationCommentIdBuilder.GetMethodMemberId(conversion));
    }

    [Theory]
    [InlineData(false, "")]
    [InlineData(true, "Example.")]
    public void MembersWithoutCarriersUseNamespaceOwnership(bool named, string prefix)
    {
        var f = new Fixture();
        var owner = named ? f.Namespace : f.Global;
        var method = f.Method(null, "Free");
        Set(method, "get_ContainingNamespace", owner);
        Assert.Equal("M:" + prefix + "Free", DocumentationCommentIdBuilder.GetMethodMemberId(method));
        var field = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(field, "get_ContainingNamespace", owner);
        Assert.Equal("F:" + prefix + "Value", DocumentationCommentIdBuilder.GetFieldMemberId(field));
    }

    [Fact]
    public void RecoveredSymbolsDoNotAbortIdLookup()
    {
        var damaged = Make<NamedTypeSymbol>(SymbolKind.Type, "Broken");
        Set(damaged, "get_Name", new Func<object?[]?, object?>(_ => throw new NullReferenceException()));
        Assert.False(DocumentationCommentIdBuilder.TryGetMemberId(damaged, out var id));
        Assert.Empty(id);
        Assert.Empty(DocumentationCommentIdBuilder.GetPropertyMemberId(Make<PropertySymbol>(SymbolKind.Property, "Detached")));
    }

    private static ParameterSymbol Arg(TypeSymbol type, RefKind refKind = RefKind.None)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", refKind);
        return parameter;
    }

    internal sealed class Fixture : IntrinsicTypeServices
    {
        public AssemblySymbol Assembly { get; } = Make<AssemblySymbol>(SymbolKind.Assembly, "Owner");
        internal SourceNamespaceSymbol Global { get; }
        internal SourceNamespaceSymbol Namespace { get; }
        internal SourceNamedTypeSymbol Int { get; }
        internal SourceNamedTypeSymbol Object { get; }
        public RuntimeUnitContract? RuntimeUnitContract => null;
        public NamedTypeSymbol? ResolveRuntimeUnitType() => null;
        public NamedTypeSymbol GetSpecialType(SpecialType type) => type == SpecialType.System_Object ? Object : Int;

        internal Fixture()
        {
            var module = Make<ModuleSymbol>(SymbolKind.Module, "Owner");
            Set(Assembly, "get_ContainingModule", module);
            Set(module, "get_ContainingAssembly", Assembly);
            Global = new SourceNamespaceSymbol("", Assembly, null, [], []);
            Namespace = new SourceNamespaceSymbol("Example", Global, Global, [], []);
            var system = new SourceNamespaceSymbol("System", Global, Global, [], []);
            Int = new SourceNamedTypeSymbol("Int32", null, TypeKind.Struct, system, null, system, [], []);
            Object = new SourceNamedTypeSymbol("Object", null, TypeKind.Class, system, null, system, [], []);
        }

        internal SourceNamedTypeSymbol Type(string name) => new(name, null, TypeKind.Class, Namespace, null, Namespace, [], []);

        internal MethodSymbol Method(NamedTypeSymbol? owner, string name)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_ContainingType", owner);
            Set(method, "get_ContainingNamespace", Namespace);
            Set(method, "get_IsConstructor", false);
            Set(method, "get_IsStatic", false);
            Set(method, "get_Arity", 0);
            Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
            Set(method, "get_ReturnType", Int);
            return method;
        }
    }
}

public sealed class TargetDocumentationOwnerContractTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNetNamespaceMembersRetainCliContainer() => AssertOwner(false, "Example.NamespaceMembers");

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrNamespaceMembersUseNativeOwnerIdentity() => AssertOwner(true, "Example");

    private static void AssertOwner(bool nativeIdentity, string expectedOwner)
    {
        var f = new SymbolDocumentationIdContractTests.Fixture();
        var owner = new SynthesizedNamespaceMembersClassSymbol(f, f.Namespace, [], [], nativeIdentity);
        Assert.Equal("M:" + expectedOwner + ".Run", DocumentationCommentIdBuilder.GetMethodMemberId(f.Method(owner, "Run")));
        var field = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(field, "get_ContainingType", owner);
        Set(field, "get_ContainingNamespace", f.Namespace);
        Assert.Equal("F:" + expectedOwner + ".Value", DocumentationCommentIdBuilder.GetFieldMemberId(field));
    }
}
