using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Text;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class RefSafetyStorageTests
{
    private readonly NamedTypeSymbol _type = Named("Core", "Example.Buffer");
    private readonly SourceMethodSymbol _method;
    private readonly Location _location = Location.Create("source.rvn", new TextSpan(4, 3), default);

    public RefSafetyStorageTests()
    {
        Set(_type, "get_IsRefLikeType", true);
        Set(_type, "get_IsUnion", false);
        Set(_type, "get_IsUnionCase", false);
        Set(_type, "get_Arity", 0);
        Set(_type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        _method = new SourceMethodSymbol("Run", _type, [], _type, null, null, [], []);
    }

    [Fact]
    public void StorageTypeIncludesFieldsPropertiesAndTypesButNotMethodReturnTypes()
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, "field");
        var property = Make<PropertySymbol>(SymbolKind.Property, "property");
        Set(field, "get_Type", _type);
        Set(property, "get_Type", _type);
        Assert.Same(_type, field.UnwrapType());
        Assert.Same(_type, property.UnwrapType());
        Assert.Same(_type, _type.UnwrapType());
        Assert.Null(_method.UnwrapType());
    }

    [Theory]
    [InlineData(ScopedKind.None)]
    [InlineData(ScopedKind.ScopedValue)]
    public void CaptureFallsBackToTheClosureLocation(ScopedKind kind)
    {
        var local = new SourceLocalSymbol("value", _type, false, _method, null, null, [], [], scopedKind: kind);
        var diagnostics = new DiagnosticBag();
        RefSafetyDiagnosticReporter.ReportCaptures([local], _location, diagnostics);
        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Same(_location, diagnostic.Location);
        Assert.Equal(kind == ScopedKind.None ? CompilerDiagnostics.RefLikeVariableCannotBeCaptured.Id
            : CompilerDiagnostics.ScopedVariableCannotBeCaptured.Id, diagnostic.Id);
    }

    [Theory]
    [InlineData(false, ScopedKind.None)]
    [InlineData(false, ScopedKind.ScopedRef)]
    [InlineData(true, ScopedKind.None)]
    [InlineData(true, ScopedKind.ScopedRef)]
    public void ParametersUseStorageSpecificDiagnostics(bool iterator, ScopedKind kind)
    {
        var parameter = new SourceParameterSymbol("input", _type, _method, null, null, [_location], [], scopedKind: kind);
        _method.SetParameters([parameter]);
        var diagnostics = new DiagnosticBag();
        if (iterator)
            RefSafetyDiagnosticReporter.ReportIteratorStorage(new BoundBlockStatement([]), _method, diagnostics);
        else
            RefSafetyDiagnosticReporter.ReportParametersAcrossAwait(_method, diagnostics);

        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Same(_location, diagnostic.Location);
        var expected = kind != ScopedKind.None ? CompilerDiagnostics.ScopedVariableCannotCrossSuspension
            : iterator ? CompilerDiagnostics.RefLikeVariableCannotBeStoredInIterator
            : CompilerDiagnostics.RefLikeVariableCannotCrossAwait;
        Assert.Equal(expected.Id, diagnostic.Id);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void OnlyLiveOuterLocalsCrossImplicitAwait(bool refLike)
    {
        Set(_type, "get_IsRefLikeType", refLike);
        var local = new SourceLocalSymbol("value", _type, false, _method, null, null, [_location], []);
        var iteration = ForIterationInfo.ForAsync(_type, _method, _method, _method);
        var body = new BoundBlockStatement([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, null)]),
            new BoundForStatement(null, iteration, new BoundDefaultValueExpression(_type), new BoundBlockStatement([]))
        ]);
        var diagnostics = new DiagnosticBag();
        RefSafetyDiagnosticReporter.ReportLocalsAcrossAwait(body, diagnostics);
        if (!refLike)
        {
            Assert.True(diagnostics.IsEmpty);
            return;
        }

        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Same(_location, diagnostic.Location);
        Assert.Equal(CompilerDiagnostics.RefLikeVariableCannotCrossAwait.Id, diagnostic.Id);
        Assert.Equal(["value", "Buffer"], diagnostic.GetMessageArgs());
    }

    [Fact]
    public void IteratorCollectsLoopLocalsAndSkipsNestedFunctions()
    {
        var local = new SourceLocalSymbol("item", _type, false, _method, null, null, [_location], []);
        var nested = new SourceLocalSymbol("nested", _type, false, _method, null, null, [], []);
        var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(nested, null)]);
        var lambda = new BoundFunctionExpression([], _type, new BoundBlockExpression([declaration], _type), _method, _type, [], []);
        var loop = new BoundForStatement(local, ForIterationInfo.ForNonGeneric(_type), new BoundDefaultValueExpression(_type),
            new BoundExpressionStatement(lambda));
        var diagnostics = new DiagnosticBag();
        RefSafetyDiagnosticReporter.ReportIteratorStorage(loop, _method, diagnostics);
        Assert.Same(_location, Assert.Single(diagnostics.AsEnumerable()).Location);
    }
}
