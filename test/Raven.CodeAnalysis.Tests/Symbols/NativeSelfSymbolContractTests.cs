using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "NeoCLR")]
public sealed class NativeSelfSymbolContractTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NeoClrConstrainedOnlyTargetAdmitsStaticSelfCallsOnTypeParameters(bool generic)
    {
        var owner = Type("Test", "Owner");
        var adapter = Method(owner, Type("Runtime", "Native.Self"));
        TypeSymbol implementation = generic ? Make<TypeParameterSymbol>(SymbolKind.TypeParameter, "T") : owner;
        var projected = new NativeSelfMethodSymbol(new Services(true), implementation, adapter);
        var builder = new LinearBodyBuilder(new EmissionCapabilities([], [LinearInstructionKind.ConstrainedCall]));
        var syntax = SyntaxFactory.IdentifierName("Call");
        builder.Emit(LinearInstructionKind.Call, syntax, method: projected);

        Assert.Equal(generic, builder.TryBuild(new LinearBodyLocals(), out var body, out var failure));
        if (generic)
        {
            Assert.NotNull(body);
            Assert.Null(failure);
        }
        else
        {
            Assert.Null(body);
            Assert.Same(syntax, failure!.Syntax);
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MethodProjectsSelfAndPreservesParameterContracts(bool enabled)
    {
        var services = new Services(enabled);
        var marker = Type("Runtime", "Native.Self");
        var owner = Type("Test", "Owner");
        var adapter = Method(owner, marker);
        var parameter = new SourceParameterSymbol("other", marker, adapter, owner, null, [], [],
            RefKind.None, true, 42, isMutable: false, isVarParams: true);
        Set(adapter, "get_Parameters", ImmutableArray.Create<ParameterSymbol>(parameter));
        var projected = new NativeSelfMethodSymbol(services, owner, adapter);
        Assert.Same(enabled ? owner : marker, projected.ReturnType);
        var actual = Assert.Single(projected.Parameters);
        Assert.Same(enabled ? owner : marker, actual.Type);
        Assert.Same(projected, actual.ContainingSymbol);
        Assert.Equal(parameter.Name, actual.Name);
        Assert.Equal(parameter.RefKind, actual.RefKind);
        Assert.Equal(parameter.IsMutable, actual.IsMutable);
        Assert.Equal(parameter.IsVarParams, actual.IsVarParams);
        Assert.Equal(parameter.HasExplicitDefaultValue, actual.HasExplicitDefaultValue);
        Assert.Equal(parameter.ExplicitDefaultValue, actual.ExplicitDefaultValue);
        Assert.Same(adapter, projected.AdapterMethod);
        Assert.Same(adapter, projected.UnderlyingSymbol);
        Assert.Same(owner, projected.ImplementingType);
        Assert.Same(projected, projected.Construct());
        Assert.Throws<InvalidOperationException>(() => projected.Construct(owner));
        Assert.Same(projected, projected.Accept(new Visitor()));
        Assert.Equal("Call", projected.Name);
        Assert.Equal("Call", projected.MetadataName);
        Assert.Equal(MethodKind.Ordinary, projected.MethodKind);
        Assert.True(projected.IsStatic);
        Assert.True(projected.IsImplicitlyDeclared);
        Assert.Empty(projected.GetReturnTypeAttributes());
        Assert.Null(projected.GetDocumentationComment());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void PropertyProjectsIndexParametersAndCachesAccessors(bool getter)
    {
        var owner = Type("Test", "Owner");
        var marker = Type("Runtime", "Native.Self");
        var accessor = Method(owner, marker);
        var index = new SourceParameterSymbol("index", marker, accessor, owner, null, [], []);
        var value = new SourceParameterSymbol("value", marker, accessor, owner, null, [], []);
        Set(accessor, "get_Parameters", getter ? ImmutableArray.Create<ParameterSymbol>(index) : ImmutableArray.Create<ParameterSymbol>(index, value));
        var original = Make<PropertySymbol>(SymbolKind.Property, "Item");
        Set(original, "get_ContainingType", owner);
        Set(original, "get_Type", marker);
        Set(original, "get_GetMethod", getter ? accessor : null);
        Set(original, "get_SetMethod", getter ? null : accessor);
        Set(original, "get_IsIndexer", true);
        var projected = new NativeSelfPropertySymbol(new Services(true), owner, original);
        Assert.Same(owner, projected.Type);
        Assert.Same(owner, projected.Type);
        Assert.Same(original, projected.OriginalDefinition);
        var first = getter ? projected.GetMethod : projected.SetMethod;
        Assert.NotNull(first);
        Assert.Same(first, getter ? projected.GetMethod : projected.SetMethod);
        Assert.Null(getter ? projected.SetMethod : projected.GetMethod);
        var actual = Assert.Single(((PropertySymbol)projected).Parameters);
        Assert.Equal("index", actual.Name);
        Assert.Same(owner, actual.Type);
        Assert.Same(projected, projected.Accept(new Visitor()));
    }

    private sealed class Visitor : SymbolVisitor<Symbol>
    {
        public override Symbol VisitMethod(MethodSymbol symbol) => symbol;
        public override Symbol VisitProperty(PropertySymbol symbol) => symbol;
    }

    private static NamedTypeSymbol Type(string assembly, string name)
    {
        var result = Named(assembly, name);
        Set(result, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, assembly));
        Set(result, "get_ContainingModule", null);
        return result;
    }

    private static MethodSymbol Method(NamedTypeSymbol owner, TypeSymbol result)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Call");
        Set(method, "get_ContainingType", owner);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        Set(method, "get_ReturnType", result);
        Set(method, "get_MethodKind", MethodKind.Ordinary);
        Set(method, "get_IsStatic", true);
        Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        Set(method, "GetDocumentationComment", null);
        return method;
    }

    private sealed class Services(bool enabled) : RuntimeSelfTypeServices
    {
        public bool HasNativeSelfContract => enabled;
        public RuntimeSelfTypeContract? RuntimeSelfTypeContract => new("Runtime", "Native.Self");
        public TypeSymbol SelfImplementingType(TypeSymbol type) => type;
        public TypeSymbol CreateArrayTypeSymbol(TypeSymbol type, int rank = 1, int? fixedLength = null)
            => new ArrayTypeSymbolImplementation(null, type, null, null, null, [], rank, fixedLength);
    }
}
