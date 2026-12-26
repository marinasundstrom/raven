using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadApplicabilityContractTests
{
    [Theory]
    [InlineData("\"value: ${value}\"", true)]
    [InlineData("((\"${value}\"))", true)]
    [InlineData("\"plain\"", false)]
    [InlineData("stored", false)]
    public void CaptureConversionRequiresADirectInterpolationWithHoles(string source, bool expected)
    {
        var syntax = SyntaxTree.ParseText($"Log({source})").GetRoot().DescendantNodes().OfType<ArgumentSyntax>().Single();
        var parameter = P("text");
        Set(parameter, "get_RefKind", RefKind.None);
        var services = new Services { CaptureType = parameter.Type, Reject = true };
        var argument = Arg() with { Syntax = syntax };

        Assert.Equal(expected, Match([parameter], [argument], services, out _, out _));
        Assert.False(Match([parameter], [argument with { RefKind = RefKind.Ref }], services, out _, out _));
        Set(parameter, "get_RefKind", RefKind.Ref);
        Assert.False(Match([parameter], [argument], services, out _, out _));
    }

    [Fact]
    public void EmptyCandidateIsApplicableWithoutEvaluation()
    {
        var services = new Services();
        Assert.True(Match([], [], services, out var score, out var expanded));
        Assert.Equal(0, score);
        Assert.False(expanded);
        Assert.Empty(services.Evaluations);
    }

    [Fact]
    public void NamedArgumentsEvaluateInParameterOrderAndKeepRefKinds()
    {
        var first = Arg(name: "first", kind: RefKind.Ref);
        var second = Arg(name: "second", kind: RefKind.Out);
        var services = new Services();
        Assert.True(Match([P("first"), P("second")], [second, first], services, out var score, out var expanded));
        Assert.Equal(new[] { first.Expression, second.Expression }, services.Evaluations.Select(e => e.Argument));
        Assert.Equal(new[] { RefKind.Ref, RefKind.Out }, services.Evaluations.Select(e => e.Kind));
        Assert.Equal(4, score);
        Assert.False(expanded);
    }

    [Fact]
    public void OptionalParametersReportDefaultWithoutEvaluation()
    {
        var services = new Services();
        Assert.True(Match([P("optional", optional: true)], [], services, out var score, out _));
        Assert.Equal(0, score);
        Assert.Equal(OverloadArgumentComparisonResult.DefaultValueUsed, Assert.Single(services.Reports));
        Assert.Empty(services.Evaluations);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MissingAndExcessArgumentsRejectCandidate(bool excess)
    {
        var services = new Services();
        Assert.False(Match(excess ? [] : [P("required")], excess ? [Arg()] : [], services, out _, out _));
        Assert.Empty(services.Evaluations);
    }

    [Fact]
    public void UnknownNamedArgumentRejectsBeforeEvaluation()
    {
        var services = new Services();
        Assert.False(Match([P("known")], [Arg("unknown")], services, out _, out _));
        Assert.Empty(services.Evaluations);
    }

    [Fact]
    public void ExtensionReceiverIsEvaluatedBeforeMappedArguments()
    {
        var receiver = Arg().Expression;
        var argument = Arg();
        var services = new Services();
        Assert.True(Match([P("self"), P("value")], [argument], services, out var score, out _, receiver, true));
        Assert.Equal(new[] { receiver, argument.Expression }, services.Evaluations.Select(e => e.Argument));
        Assert.Equal(4, score);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MissingOrUntypedExtensionReceiverIsRejected(bool untyped)
    {
        var services = new Services();
        Assert.False(Match([P("self")], [], services, out _, out _, untyped ? new BoundDefaultValueExpression(null!) : null, true));
        Assert.Equal(OverloadArgumentComparisonResult.NullArgumentType, Assert.Single(services.Reports));
        Assert.Empty(services.Evaluations);
    }

    [Fact]
    public void OrdinaryCandidateIgnoresReceiver()
    {
        var services = new Services();
        Assert.True(Match([], [], services, out _, out _, Arg().Expression));
        Assert.Empty(services.Evaluations);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ConvertibleSingleParamsArgumentUsesNormalForm(bool named)
    {
        var services = new Services { NormalConversion = true };
        Assert.True(Match([P("values", collector: true)], [Arg(named ? "values" : null)], services, out var score, out var expanded));
        Assert.False(expanded);
        Assert.Equal(2, score);
        Assert.False(Assert.Single(services.Evaluations).Element);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(3)]
    public void ExpandedParamsChargesOnePenaltyAndEvaluatesEachElement(int count)
    {
        var services = new Services();
        Assert.True(Match([P("values", collector: true)], Enumerable.Range(0, count).Select(_ => Arg()).ToArray(), services, out var score, out var expanded));
        Assert.True(expanded);
        Assert.Equal(1 + count * 3, score);
        Assert.Equal(count, services.Evaluations.Count);
        Assert.All(services.Evaluations, e => Assert.True(e.Element));
    }

    [Fact]
    public void SpreadUsesWholeArgumentEvaluationWithoutNormalFormProbe()
    {
        var services = new Services { NormalConversion = true };
        var spread = new BoundArgument(Arg().Expression, RefKind.None, null, IsSpread: true);
        Assert.True(Match([P("values", collector: true)], [spread], services, out var score, out var expanded));
        Assert.True(expanded);
        Assert.Equal(3, score);
        Assert.False(Assert.Single(services.Evaluations).Element);
        Assert.Equal(0, services.ConversionCalls);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void FailedEvaluationStopsBeforeLaterArguments(bool collector)
    {
        var services = new Services { Reject = true };
        Assert.False(Match(collector ? [P("values", collector: true)] : [P("a"), P("b")], [Arg(), Arg()], services, out _, out _));
        Assert.Single(services.Evaluations);
    }

    [Fact]
    public void CancellationPropagatesBeforeEvaluation()
    {
        var services = new Services { Cancel = true };
        Assert.Throws<OperationCanceledException>(() => Match([P("value")], [Arg()], services, out _, out _));
        Assert.Empty(services.Evaluations);
    }

    private static bool Match(ParameterSymbol[] parameters, BoundArgument[] arguments, Services services, out int score,
        out bool expanded, BoundExpression? receiver = null, bool extension = false)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "M");
        Set(method, "get_Parameters", parameters.ToImmutableArray());
        return OverloadApplicability.TryMatch(method, arguments, receiver, extension, services, out score, out expanded);
    }

    private static ParameterSymbol P(string name, bool optional = false, bool collector = false)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
        Set(parameter, "get_Type", Type());
        Set(parameter, "get_HasExplicitDefaultValue", optional);
        Set(parameter, "get_IsVarParams", collector);
        return parameter;
    }

    private static NamedTypeSymbol Type() => Make<NamedTypeSymbol>(SymbolKind.Type, "Value", TypeKind.Class);
    private static BoundArgument Arg(string? name = null, RefKind kind = RefKind.None) => new(new BoundDefaultValueExpression(Type()), kind, name);

    private sealed class Services : OverloadApplicabilityServices
    {
        internal TypeSymbol? CaptureType { get; init; }
        public bool IsInterpolationCapture(TypeSymbol? type, RefKind refKind) => refKind == RefKind.None && type is not null && ReferenceEquals(type, CaptureType);

        public bool NormalConversion { get; init; }
        public bool Reject { get; init; }
        public bool Cancel { get; init; }
        public int ConversionCalls { get; private set; }
        public List<(BoundExpression Argument, RefKind Kind, bool Element)> Evaluations { get; } = [];
        public List<OverloadArgumentComparisonResult> Reports { get; } = [];

        public void ThrowIfCancellationRequested() { if (Cancel) throw new OperationCanceledException(); }
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Assert.True(includeUserDefined);
            ConversionCalls++;
            return NormalConversion ? new Conversion(isImplicit: true) : Conversion.None;
        }
        public bool TryEvaluateArgument(ParameterSymbol parameter, BoundExpression argument, RefKind kind, ref int score)
        {
            Evaluations.Add((argument, kind, false));
            score += 2;
            return !Reject;
        }
        public bool TryEvaluateParamsElement(ParameterSymbol parameter, BoundExpression argument, ref int score)
        {
            Evaluations.Add((argument, RefKind.None, true));
            score += 3;
            return !Reject;
        }
        public void ReportComparison(ParameterSymbol parameter, TypeSymbol? argumentType, OverloadArgumentComparisonResult result, string? detail)
            => Reports.Add(result);
    }
}
