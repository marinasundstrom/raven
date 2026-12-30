using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class MethodLocalCollectorTests
{
    [Fact]
    public void RepeatedReferencesKeepFirstUseOrderAndPinnedStatus()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var type = Named("Lib", "Example.Value");
        SourceLocalSymbol Local(string name, bool mutable = false) => new(name, type, mutable, method, null, null, [], []);
        var storage = Local("storage");
        var pointer = Local("pointer");
        var other = Local("storage", mutable: true);
        var collector = new LocalCollector();
        collector.VisitLocalAccess(new BoundLocalAccess(storage));
        collector.VisitVariableDeclarator(new BoundVariableDeclarator(pointer, null, fixedPinnedLocal: storage));
        collector.VisitLocalAccess(new BoundLocalAccess(Local("storage")));
        collector.VisitLocalAccess(new BoundLocalAccess(other));
        collector.VisitLocalAccess(new BoundLocalAccess(pointer));

        Assert.Equal<LocalSymbol>([storage, pointer, other], collector.Locals.Keys);
        Assert.Equal([true, false, false], collector.Locals.Values);
    }

    [Fact]
    public void LogicalPatternsCollectBothBranchesAndSkipRepeatedDesignators()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var type = Named("Lib", "Example.Value");
        var left = new SourceLocalSymbol("left", type, false, method, null, null, [], []);
        var right = new SourceLocalSymbol("right", type, false, method, null, null, [], []);
        var first = new BoundDeclarationPattern(type, new BoundSingleVariableDesignator(left));
        var second = new BoundDeclarationPattern(type, new BoundSingleVariableDesignator(right));
        var pattern = new BoundNotPattern(new BoundOrPattern(first, new BoundAndPattern(first, second)));
        var input = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, type);
        var condition = new BoundIsPatternExpression(input, pattern, type);
        var collector = new LocalCollector();
        collector.VisitConditionalGotoStatement(new BoundConditionalGotoStatement(
            Make<LabelSymbol>(SymbolKind.Label, "done"), condition, true));

        Assert.Equal<LocalSymbol>([left, right], collector.Locals.Keys);
    }
}
