using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Services = Raven.CodeAnalysis.ElementTypeServices;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ElementTypeBindingTests
{
    [Fact]
    public void ArrayRanksWrapThePreviousResultInSourceOrder()
    {
        var services = Make<Services>(SymbolKind.Assembly, "Compilation");
        var item = Named("Library", "Item");
        TypeSymbol previous = item;
        var shapes = new List<(int Rank, int? Length)>();
        Set(services, "CreateArrayTypeSymbol", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(previous, args![0]);
            shapes.Add(((int)args[1]!, (int?)args[2]));
            previous = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
            return previous;
        }));

        var result = BindArray(services, Parse<ArrayTypeSyntax>("Item[10][,][]"), new ResolveTypeResult { ResolvedType = item });

        Assert.True(result.Success);
        Assert.Same(previous, result.ResolvedType);
        Assert.Equal(new (int, int?)[] { (1, 10), (2, null), (1, null) }, shapes);
    }

    [Fact]
    public void PointerConstructionUsesTargetService()
    {
        var services = Make<Services>(SymbolKind.Assembly, "Compilation");
        var element = Named("Library", "Item");
        var pointer = Make<PointerTypeSymbol>(SymbolKind.Type, "Pointer", TypeKind.Pointer);
        Set(services, "CreatePointerTypeForTarget", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(element, args![0]);
            return pointer;
        }));
        var result = BindPointer(services, Parse<PointerTypeSyntax>("*Item"), new ResolveTypeResult { ResolvedType = element });
        Assert.Same(pointer, result.ResolvedType);
    }

    [Fact]
    public void ByRefPreservesElementIdentity()
    {
        var element = Named("Library", "Item");
        var result = BindByRef(Parse<ByRefTypeSyntax>("&Item"), new ResolveTypeResult { ResolvedType = element });
        Assert.Same(element, Assert.IsType<RefTypeSymbol>(result.ResolvedType).ElementType);
    }

    [Fact]
    public void NullableKeepsExistingAnnotationAndUnderlyingIdentity()
    {
        var element = Named("Library", "Item");
        Set(element, "get_IsNullable", false);
        Set(element, "get_IsValueType", false);
        Set(element, "get_IsReferenceType", true);
        Set(element, "get_BaseType", null);
        var syntax = Parse<NullableTypeSyntax>("Item?");
        var result = BindNullable(syntax, new ResolveTypeResult { ResolvedType = element });
        Assert.Same(element, Assert.IsType<NullableTypeSymbol>(result.ResolvedType).UnderlyingType);
        Assert.Same(result.ResolvedType, BindNullable(syntax, result).ResolvedType);
    }

    [Theory]
    [InlineData("Item[]", (int)TypeResolutionFailureKind.ArrayElementFailed)]
    [InlineData("&Item", (int)TypeResolutionFailureKind.ByRefElementFailed)]
    [InlineData("*Item", (int)TypeResolutionFailureKind.PointerElementFailed)]
    [InlineData("Item?", (int)TypeResolutionFailureKind.NullableUnderlyingFailed)]
    public void ElementFailureRetainsAmbiguityAndAppendsContext(string source, int kind)
    {
        var services = Make<Services>(SymbolKind.Assembly, "Unused");
        var syntax = Parse<TypeSyntax>(source);
        var name = syntax switch
        {
            ArrayTypeSyntax array => array.ElementType,
            ByRefTypeSyntax reference => reference.ElementType,
            PointerTypeSyntax pointer => pointer.ElementType,
            NullableTypeSyntax nullable => nullable.ElementType,
            _ => throw new InvalidOperationException()
        };
        var candidate = Named("Library", "Item");
        var error = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        var original = new ResolveTypeResult
        {
            ResolvedType = error,
            Failed = true,
            IsAmbiguous = true,
            AmbiguousCandidates = [candidate],
            FailureKinds = [TypeResolutionFailureKind.Ambiguous],
            Issues = [ResolveTypeResult.ResolutionIssue.Ambiguous(name, [candidate])]
        };

        var result = syntax switch
        {
            ArrayTypeSyntax array => BindArray(services, array, original),
            ByRefTypeSyntax reference => BindByRef(reference, original),
            PointerTypeSyntax pointer => BindPointer(services, pointer, original),
            NullableTypeSyntax nullable => BindNullable(nullable, original),
            _ => throw new InvalidOperationException()
        };

        Assert.True(result.Failed);
        Assert.True(result.IsAmbiguous);
        Assert.Same(error, result.ResolvedType);
        Assert.Same(candidate, Assert.Single(result.AmbiguousCandidates));
        Assert.Equal(new[] { TypeResolutionFailureKind.Ambiguous, (TypeResolutionFailureKind)kind }, result.FailureKinds);
        Assert.Same(Assert.Single(original.Issues), result.Issues[0]);
        Assert.Equal(2, result.Issues.Length);
        Assert.Equal((TypeResolutionFailureKind)kind, result.Issues[1].Kind);
        Assert.Same(name, result.Issues[1].Syntax);
    }

    private static T Parse<T>(string text) where T : TypeSyntax
    {
        var parser = new NameSyntaxParser(new BaseParseContext(new Lexer(new StringReader(text))));
        var syntax = parser.ParseTypeName().CreateRed();
        Assert.Empty(parser.Diagnostics);
        return Assert.IsAssignableFrom<T>(syntax);
    }
}
