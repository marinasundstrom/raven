using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class RefSafetyContractTests
{
    private readonly Location _fallback = Location.Create("fallback.rvn", new TextSpan(2, 1), default);

    [Theory]
    [InlineData(ScopedKind.None, ScopedKind.ScopedValue)]
    [InlineData(ScopedKind.ScopedRef, ScopedKind.ScopedRef)]
    [InlineData(ScopedKind.ScopedValue, ScopedKind.ScopedRef)]
    public void ImplementationMayMaintainOrStrengthenScope(ScopedKind contract, ScopedKind implementation)
    {
        var diagnostics = new DiagnosticBag();
        RefSafetyContractAnalyzer.ReportWeakenedParameterContracts(Method(contract), Method(implementation), default, diagnostics);
        Assert.True(diagnostics.IsEmpty);
    }

    [Fact]
    public void WeakenedParametersUseTheirIdentifiersAndIgnoreExtraParameters()
    {
        var syntax = Parameters();
        var diagnostics = new DiagnosticBag();
        RefSafetyContractAnalyzer.ReportWeakenedParameterContracts(
            Method(ScopedKind.ScopedValue, ScopedKind.ScopedRef),
            Method(ScopedKind.None, ScopedKind.None, ScopedKind.None), syntax, diagnostics);
        var errors = diagnostics.AsEnumerable().OrderBy(d => d.Location.SourceSpan.Start).ToArray();
        Assert.Equal(2, errors.Length);
        for (var i = 0; i < errors.Length; i++)
        {
            Assert.Equal(CompilerDiagnostics.ScopedParameterContractCannotBeWeakened.Id, errors[i].Id);
            Assert.Equal(syntax[i].Identifier.Span, errors[i].Location.SourceSpan);
            Assert.Equal($"p{i}", errors[i].GetMessageArgs().First());
        }
    }

    [Theory]
    [InlineData(ScopedKind.None, ScopedKind.ScopedRef)]
    [InlineData(ScopedKind.ScopedValue, ScopedKind.None)]
    [InlineData(ScopedKind.ScopedValue, ScopedKind.ScopedRef)]
    public void PartialPartsRequireExactAgreementAndFallBackToSymbolLocation(ScopedKind existing, ScopedKind incoming)
    {
        var diagnostics = new DiagnosticBag();
        RefSafetyContractAnalyzer.ReportMismatchedPartialParameters(
            [existing, ScopedKind.None], Method(incoming), default, diagnostics);
        var error = Assert.Single(diagnostics.AsEnumerable());
        Assert.Same(_fallback, error.Location);
        Assert.Equal(CompilerDiagnostics.ScopedParameterDoesNotMatchPartialDefinition.Id, error.Id);
    }

    [Fact]
    public void MatchingPartialParameterHasNoDiagnostic()
    {
        var diagnostics = new DiagnosticBag();
        RefSafetyContractAnalyzer.ReportMismatchedPartialParameters(
            [ScopedKind.ScopedValue], Method(ScopedKind.ScopedValue, ScopedKind.ScopedRef), Parameters(), diagnostics);
        Assert.True(diagnostics.IsEmpty);
    }

    private static SeparatedSyntaxList<ParameterSyntax> Parameters() =>
        SyntaxTree.ParseText("func Run(p0: int, p1: int) {}").GetRoot().DescendantNodes()
            .OfType<FunctionStatementSyntax>().Single().ParameterList.Parameters;

    private SourceMethodSymbol Method(params ScopedKind[] kinds)
    {
        var type = Named("Core", "Example.Buffer");
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", 0);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsUnionCase", false);
        var method = new SourceMethodSymbol("Run", type, [], Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], []);
        method.SetParameters(kinds.Select((kind, i) =>
            new SourceParameterSymbol($"p{i}", type, method, null, null, [_fallback], [], scopedKind: kind)));
        return method;
    }
}
