using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class CarrierOperatorBindingTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SameCarrierResolvesOnlyOnceAcrossBothSides(bool known)
    {
        var host = new Services();
        var input = new BoundTypeExpression(host.Source.UnionType);
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundPropagateExpression>(CarrierOperatorBinding.Propagate(
            host, diagnostics, input, Question(), known ? host.Source : null));

        Assert.True(diagnostics.IsEmpty);
        Assert.Equal(known ? 0 : 1, host.Resolutions);
        Assert.Same(input, result.Operand);
        Assert.Same(host.Source.OkPayloadType, result.Type);
        Assert.Same(host.Source.TryGetOutputMethod, result.TryGetOutputMethod);
        Assert.Same(host.Source.TryGetResidualMethod, result.TryGetResidualMethod);
        Assert.Same(host.Source.ResidualFactoryMethod, result.EnclosingErrorConstructor);
        Assert.True(result.ErrorConversion.IsIdentity);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void PropagationUsesSourceExtractorsAndDestinationFactory(bool implicitConversion)
    {
        var host = new Services();
        host.Target = Carrier("Next", implicitConversion ? SpecialType.System_Double : SpecialType.System_Int32);
        host.Conversion = new Conversion(isImplicit: implicitConversion, isNumeric: true);
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundPropagateExpression>(CarrierOperatorBinding.Propagate(
            host, diagnostics, new BoundTypeExpression(host.Source.UnionType), Question()));

        Assert.Equal(2, host.Resolutions);
        Assert.Same(host.Source.TryGetResidualMethod, result.TryGetResidualMethod);
        Assert.Same(host.Target.ResidualFactoryMethod, result.EnclosingErrorConstructor);
        Assert.Same(host.Target.UnionType, result.EnclosingResultType);
        Assert.Equal(implicitConversion, result.ErrorConversion.Exists);
        if (implicitConversion)
            Assert.True(diagnostics.IsEmpty);
        else
            Assert.Equal("RAV1503", Assert.Single(diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void ErrorOperandStopsBeforeDiscovery()
    {
        var host = new Services();
        var diagnostics = new DiagnosticBag();
        var input = new BoundErrorExpression(host.ErrorType);
        Assert.Same(input, CarrierOperatorBinding.Propagate(host, diagnostics, input, Question()));
        Assert.True(diagnostics.IsEmpty);
        Assert.Equal(0, host.Resolutions);
    }

    [Fact]
    public void ForcedUnwrapReturnsPayloadWithoutResidualConversion()
    {
        var host = new Services();
        var syntax = SyntaxTree.ParseText("let result = value!").GetRoot().DescendantNodes()
            .OfType<PostfixOperatorExpressionSyntax>().Single();
        var diagnostics = new DiagnosticBag();
        var result = CarrierOperatorBinding.Unwrap(host, diagnostics, syntax,
            new BoundTypeExpression(host.Source.UnionType), host.Source);

        Assert.True(diagnostics.IsEmpty);
        Assert.Same(host.Source.OkPayloadType, result.Type);
        Assert.Equal(0, host.Classifications);
        Assert.Equal(0, host.Resolutions);
    }

    private static SyntaxToken Question() => SyntaxTree.ParseText("let result = value?").GetRoot()
        .DescendantNodes().OfType<PropagateExpressionSyntax>().Single().QuestionToken;

    private static PropagationInfo Carrier(string name, SpecialType special)
    {
        var carrier = Named("A", name);
        Set(carrier, "get_IsValueType", true);
        Set(carrier, "get_IsNullable", false);
        var output = Named("A", "Output");
        var residual = Named("System", special.ToString().Replace('_', '.'));
        Set(residual, "get_Arity", 0);
        Set(residual, "get_IsValueType", true);
        Set(residual, "get_SpecialType", special);
        var read = Make<MethodSymbol>(SymbolKind.Method, "TryGetOutput");
        var boolean = Named("System", "System.Boolean");
        Set(boolean, "get_IsValueType", true);
        Set(read, "get_ReturnType", boolean);
        return new PropagationInfo(PropagationKind.Contract, carrier, null, null, null,
            output, residual, null, "Output", "Residual", true, read,
            Make<MethodSymbol>(SymbolKind.Method, "TryGetResidual"),
            Make<MethodSymbol>(SymbolKind.Method, "FromResidual"), true);
    }

    private sealed class Services : CarrierOperatorServices
    {
        public PropagationInfo Source { get; } = Carrier("Input", SpecialType.System_Int64);
        public PropagationInfo? Target { get; set; }
        public NamedTypeSymbol EnclosingCarrier => (Target ?? Source).UnionType;
        public TypeSymbol ErrorType { get; } = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        public TypeSymbol UnitType { get; } = Named("A", "Unit");
        public Conversion Conversion { get; set; } = new(isImplicit: true, isIdentity: true);
        public int Resolutions { get; private set; }
        public int Classifications { get; private set; }

        public PropagationInfo? Resolve(NamedTypeSymbol carrier)
        {
            Resolutions++;
            return ReferenceEquals(carrier, Source.UnionType) ? Source : Target;
        }

        public Conversion Classify(TypeSymbol source, TypeSymbol target)
        {
            Classifications++;
            Assert.Same(Source.ErrorPayloadType, source);
            Assert.Same((Target ?? Source).ErrorPayloadType, target);
            return Conversion;
        }

        public LocalSymbol Temp(string name, TypeSymbol type, SyntaxNode syntax)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            return local;
        }

        public BoundExpression UnwrapFailure() => new BoundDefaultValueExpression(ErrorType);
    }
}
