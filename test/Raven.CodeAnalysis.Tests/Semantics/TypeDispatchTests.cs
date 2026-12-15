using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Context = Raven.CodeAnalysis.TypeDispatchServices;
using Services = Raven.CodeAnalysis.TypeBindingServices;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class TypeDispatchTests
{
    [Theory]
    [InlineData("int", SpecialType.System_Int32, true)]
    [InlineData("()", SpecialType.System_Unit, false)]
    [InlineData("char", SpecialType.System_Char, true)]
    public void BuiltInsUseTargetSpecialTypes(string source, SpecialType expected, bool hasDefinition)
    {
        var context = CreateContext();
        var type = Named("Runtime", "BuiltIn");
        Set(context.Services, "get_SupportsCharKeyword", true);
        Set(context.Services, "GetSpecialType", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal(expected, args![0]);
            return type;
        }));

        var result = context.Resolve(Parse(source));
        Assert.Same(type, result.ResolvedType);
        Assert.Same(hasDefinition ? type : null, result.ResolvedNamedDefinition);
    }

    [Theory]
    [InlineData("((A))", "ResolveIdentifier")]
    [InlineData("Box<A>", "ResolveGeneric")]
    [InlineData("N.A", "ResolveQualified")]
    public void NamesRetainTheOriginalResultAndNormalizeOnce(string source, string operation)
    {
        var context = CreateContext();
        var original = new ResolveTypeResult { ResolvedType = Named("Library", "A") };
        Set(context, operation, original);
        ((IdentityProxy)context.Services).ReadOnce.Add("NormalizeResolvedTypeForTarget");
        Assert.Same(original, context.Resolve(Parse(source)));
    }

    [Fact]
    public void ProjectionReplacesBothSymbolsWithoutLosingGenericArguments()
    {
        var context = CreateContext();
        var argument = Named("Library", "Item");
        var original = new ResolveTypeResult
        {
            ResolvedType = Named("Library", "Box"),
            ResolvedTypeArguments = [argument]
        };
        var projected = Named("Runtime", "Constructed");
        var definition = Named("Runtime", "Definition");
        Set(context, "ResolveGeneric", original);
        Set(context.Services, "NormalizeResolvedTypeForTarget", ((TypeSymbol)projected, definition));

        var result = context.Resolve(Parse("Box<Item>"));
        Assert.Same(projected, result.ResolvedType);
        Assert.Same(definition, result.ResolvedNamedDefinition);
        Assert.Same(argument, Assert.Single(result.ResolvedTypeArguments));
        Assert.NotSame(projected, original.ResolvedType);
        Assert.Null(original.ResolvedNamedDefinition);
    }

    [Fact]
    public void NullablePolicyChecksProjectedDefinitionBeforeWrappingAnArray()
    {
        var context = CreateContext();
        var projected = Named("Runtime", "Projected");
        var definition = Named("Runtime", "Nullable");
        Set(definition, "get_SpecialType", SpecialType.System_Nullable_T);
        Set(projected, "get_OriginalDefinition", definition);
        Set(context, "ResolveIdentifier", new ResolveTypeResult { ResolvedType = Named("Library", "Item") });
        Set(context.Services, "get_AllowNullableValueTypes", false);
        Set(context.Services, "NormalizeResolvedTypeForTarget", ((TypeSymbol)projected, definition));
        ((IdentityProxy)context.Services).ReadOnce.Add("NormalizeResolvedTypeForTarget");

        var result = context.Resolve(Parse("Item[]"));
        Assert.True(result.Failed);
        Assert.Contains(TypeResolutionFailureKind.NullableValueTypesNotAllowed, result.FailureKinds);
        Assert.Contains(TypeResolutionFailureKind.ArrayElementFailed, result.FailureKinds);
    }

    [Theory]
    [InlineData("*Missing", (int)TypeResolutionFailureKind.PointerTypeRequiresUnsafe)]
    [InlineData("char", (int)TypeResolutionFailureKind.UnknownPredefinedKeyword)]
    public void UnsupportedSyntaxStopsBeforeLookupOrNormalization(string source, int expected)
    {
        var context = CreateContext();
        Set(context, "get_IsUnsafeEnabled", false);
        Set(context.Services, "get_SupportsCharKeyword", false);
        ((IdentityProxy)context.Services).Values.Remove("NormalizeResolvedTypeForTarget");
        var syntax = Parse(source);
        var result = context.Resolve(syntax);
        Assert.Same(context.ErrorTypeSymbol, result.ResolvedType);
        Assert.Equal((TypeResolutionFailureKind)expected, Assert.Single(result.FailureKinds));
        Assert.Same(syntax, Assert.Single(result.Issues).Syntax);
    }

    [Fact]
    public void NestedUnionAndFunctionReuseTheSameContext()
    {
        var context = CreateContext();
        var item = Named("Library", "Item");
        var carrier = Named("Runtime", "Union");
        var function = Named("Runtime", "Function");
        Set(context, "ResolveIdentifier", new ResolveTypeResult { ResolvedType = item });
        Set(context, "get_UsesStructuralCompositions", false);
        Set(context, "CreateCarrierUnion", carrier);
        Set(context, "CreateFunction", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(carrier, Assert.Single((TypeSymbol[])args![0]!));
            Assert.Same(item, args[1]);
            return function;
        }));
        Assert.Same(function, context.Resolve(Parse("(A | B) -> C")).ResolvedType);
    }

    private static Context CreateContext()
    {
        var context = Make<Context>(SymbolKind.Assembly, "Binder");
        var services = Make<Services>(SymbolKind.Assembly, "Compilation");
        var error = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        Set(context, "get_Services", services);
        Set(context, "get_ErrorTypeSymbol", error);
        Set(services, "get_ErrorTypeSymbol", error);
        Set(services, "get_AllowNullableValueTypes", true);
        Set(services, "NormalizeResolvedTypeForTarget", new Func<object?[]?, object?>(args =>
            ((TypeSymbol)args![0]!, (NamedTypeSymbol?)args[1])));
        Set(context, "Resolve", new Func<object?[]?, object?>(args => BindTypeCore((TypeSyntax)args![0]!, context)));
        return context;
    }

    private static TypeSyntax Parse(string text)
    {
        var parser = new NameSyntaxParser(new BaseParseContext(new Lexer(new StringReader(text))));
        var syntax = parser.ParseTypeName().CreateRed();
        Assert.Empty(parser.Diagnostics);
        return Assert.IsAssignableFrom<TypeSyntax>(syntax);
    }
}
