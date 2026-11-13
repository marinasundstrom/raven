using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class StructuralFunctionTypeContractTests
{
    [Fact]
    public void InvokeSignaturePreservesTypesRefKindsAndOwnership()
    {
        var root = Type("Core", "System.Object");
        var input = Type("A", "Input");
        var result = Type("A", "Result");
        var type = new StructuralFunctionTypeSymbol([input, result], [RefKind.Ref, RefKind.Out], result, root);
        Assert.Same(root, type.BaseType);
        Assert.Same(result, type.ReturnType);
        Assert.Same(type.InvokeMethod, Assert.Single(type.GetMembers()));
        Assert.Same(type, type.InvokeMethod.ContainingType);
        Assert.False(type.InvokeMethod.IsStatic);
        Assert.Equal(Accessibility.Public, type.InvokeMethod.DeclaredAccessibility);
        Assert.Same(result, type.InvokeMethod.ReturnType);
        Assert.Collection(type.InvokeMethod.Parameters,
            first => { Assert.Equal("arg0", first.Name); Assert.Same(input, first.Type); Assert.Equal(RefKind.Ref, first.RefKind); },
            second => { Assert.Equal("arg1", second.Name); Assert.Same(result, second.Type); Assert.Equal(RefKind.Out, second.RefKind); });
        Assert.All(type.InvokeMethod.Parameters, parameter => Assert.Same(type.InvokeMethod, parameter.ContainingSymbol));
        var identity = (IStructuralFunctionIdentity)type;
        Assert.Equal(type.ParameterTypes, identity.ParameterTypes);
        Assert.Equal(type.ParameterRefKinds, identity.ParameterRefKinds);
        Assert.Same(result, identity.ReturnType);
    }

    [Fact]
    public void CallableShapeHasNoNominalDefinitionOrConstructors()
    {
        var root = Type("Core", "System.Object");
        var type = new StructuralFunctionTypeSymbol([], [], root, root);
        Assert.Equal("Function", type.Name);
        Assert.Equal(string.Empty, type.MetadataName);
        Assert.True(type.IsImplicitlyDeclared);
        Assert.Equal(TypeKind.Delegate, type.TypeKind);
        Assert.False(type.IsGenericType);
        Assert.False(type.IsUnboundGenericType);
        Assert.False(type.IsValueType);
        Assert.True(type.IsClosed);
        Assert.Null(type.OriginalDefinition);
        Assert.Null(type.ConstructedFrom);
        Assert.Empty(type.Constructors);
        Assert.Empty(type.InstanceConstructors);
        Assert.Null(type.StaticConstructor);
        Assert.Empty(type.Interfaces);
        Assert.Empty(type.AllInterfaces);
        Assert.Empty(type.TypeArguments);
        Assert.Empty(type.TypeParameters);
        Assert.Same(type, type.Construct(root));
        Assert.Null(type.LookupType("Nested"));
        Assert.True(type.IsMemberDefined("Invoke", out var invoke));
        Assert.Same(type.InvokeMethod, invoke);
        Assert.False(type.IsMemberDefined("Missing", out var missing));
        Assert.Null(missing);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void SubstitutionRebuildsOnlyWhenSignatureReferencesChange(bool changeResult)
    {
        var root = Type("Core", "System.Object");
        var input = Type("A", "Input");
        var result = Type("A", "Result");
        var replacement = Type("A", "Replacement");
        var type = new StructuralFunctionTypeSymbol([input], [RefKind.Ref], result, root);
        var contract = (StructuralFunctionSubstitution)type;
        Assert.Same(type, contract.Substitute(value => value));
        var changed = Assert.IsType<StructuralFunctionTypeSymbol>(contract.Substitute(value =>
            ReferenceEquals(value, changeResult ? result : input) ? replacement : value));
        Assert.NotSame(type, changed);
        Assert.Same(changeResult ? replacement : result, changed.InvokeMethod.ReturnType);
        var parameter = Assert.Single(changed.InvokeMethod.Parameters);
        Assert.Same(changeResult ? input : replacement, parameter.Type);
        Assert.Equal(RefKind.Ref, parameter.RefKind);
        Assert.Same(root, changed.BaseType);
        Assert.Same(input, Assert.Single(type.ParameterTypes));
        Assert.Same(result, type.ReturnType);
    }

    [Fact]
    public void ContractMembersRemainLiveAndUseTheSubstitutedOwner()
    {
        var root = Type("Core", "System.Object");
        var result = Type("A", "Result");
        var member = Make<MethodSymbol>(SymbolKind.Method, "Contract");
        var services = Make<SourceDeclarationServices>(SymbolKind.Assembly, "Services");
        TypeSymbol? owner = null;
        var members = ImmutableArray<Symbol>.Empty;
        Set(services, "GetFunctionContractMembers", new Func<object?[]?, object?>(arguments =>
        {
            owner = (TypeSymbol)arguments![0]!;
            return members;
        }));
        var type = new StructuralFunctionTypeSymbol([], [], root, root, services);
        Assert.Single(type.GetMembers());
        members = [member];
        Assert.Same(member, Assert.Single(type.GetMembers("Contract")));
        Assert.Same(type, owner);
        var changed = type.Substitute(_ => result);
        Assert.Same(member, Assert.Single(changed.GetMembers("Contract")));
        Assert.Same(changed, owner);
        Assert.Equal(2, changed.GetMembers().Length);
    }
    private static NamedTypeSymbol Type(string assembly, string name)
    {
        var type = Named(assembly, name);
        Set(type, "get_IsRefLikeType", false);
        return type;
    }
}
