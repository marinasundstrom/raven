using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class UnionPatternTargetTests
{
    [Theory]
    [InlineData("Ok", null)]
    [InlineData("Ok<int>", 1)]
    [InlineData("Result<int>.Ok", null)]
    [InlineData("Result.Ok<int, string>", 2)]
    public void ArityUsesOnlyTheCaseName(string text, int? expected)
    {
        var parser = new NameSyntaxParser(new BaseParseContext(new Lexer(new StringReader(text))));
        var syntax = (TypeSyntax)parser.ParseTypeName().CreateRed();
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(expected, UnionPatternTargets.GetTypeArgumentCount(syntax));
    }

    [Fact]
    public void CarrierProjectionsSharingADefinitionNeedNoNamespaceDisplay()
    {
        var definition = Make<NamedTypeSymbol>(SymbolKind.Type, "Result");
        var projection = Make<NamedTypeSymbol>(SymbolKind.Type, "Result");
        Set(projection, "get_OriginalDefinition", definition);
        Assert.True(UnionPatternTargets.SameCarrier(projection, definition));
    }

    [Fact]
    public void CarrierComparisonUsesOrdinalNamesArityAndNamespace()
    {
        var left = Carrier("Result");
        var right = Carrier("Result");
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
        Set(left, "get_ContainingNamespace", ns);
        Set(right, "get_ContainingNamespace", ns);
        Assert.True(UnionPatternTargets.SameCarrier(left, right));
        Assert.False(UnionPatternTargets.SameCarrier(left, Carrier("result")));
        Set(right, "get_TypeParameters", ImmutableArray.Create(Parameter("T", 0)));
        Assert.False(UnionPatternTargets.SameCarrier(left, right));
        Set(right, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(ns, "ToDisplayString", "Example");
        Set(right, "get_ContainingNamespace", null);
        Assert.False(UnionPatternTargets.SameCarrier(left, right));
    }

    [Fact]
    public void ContainingCaseAcceptsCaseOwnersAndReadsInputNullabilityOnce()
    {
        var union = Carrier("Result");
        var item = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Ok", TypeKind.Class);
        Set(item, "get_IsUnion", false);
        Set(item, "get_IsUnionCase", true);
        Set(item, "get_Union", union);
        Set(item, "get_IsNullable", false);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(item));
        var method = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(method, "get_ContainingType", item);
        ((IdentityProxy)item).ReadOnce.Add("get_IsNullable");
        Assert.True(UnionPatternTargets.IsContainingCase(method, item, "Ok"));
        Assert.False(UnionPatternTargets.IsContainingCase(union, union, "ok"));
        Assert.False(UnionPatternTargets.IsContainingCase(null, union, "Ok"));
        Assert.False(UnionPatternTargets.IsContainingCase(union, null, "Ok"));
    }

    [Fact]
    public void NullConstantRequiresNullableContentOrNullMember()
    {
        var value = Named("Lib", "Example.Item");
        Set(value, "get_IsNullable", false);
        var nil = Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Null);
        Assert.False(UnionPatternTargets.MatchesConstant(value, nil));
        Assert.True(UnionPatternTargets.MatchesConstant(Annotated(value), nil));
        Assert.True(UnionPatternTargets.MatchesConstant(nil, nil));
        Assert.True(UnionPatternTargets.MatchesConstant(Annotated(value), value));
        Assert.True(UnionPatternTargets.MatchesDeclaration(value, value));
    }

    private static UnionSymbol Carrier(string name)
    {
        var union = Make<UnionSymbol>(SymbolKind.Type, name, TypeKind.Class);
        Set(union, "get_IsUnion", true);
        Set(union, "get_IsNullable", false);
        Set(union, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        return union;
    }
}
