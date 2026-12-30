using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Construction = Raven.CodeAnalysis.GenericTypeConstructionServices;
using Context = Raven.CodeAnalysis.GenericNameBindingServices;
using Lookup = Raven.CodeAnalysis.NamedTypeLookupResult;

namespace Raven.CodeAnalysis.Tests;

public sealed class GenericNameBindingTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("Box<>", "Box", 1)]
    [InlineData("`Map type`<,>", "Map type", 2)]
    public void OpenDefinitionUsesLogicalNameAndArityWithoutBindingArguments(string source, string name, int arity)
    {
        var context = Services();
        var definition = Named("Library", name);
        Set(context, "LookupAccessibleType", null);
        Set(context, "LookupImportedType", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal(name, args![0]);
            Assert.Equal(arity, args[1]);
            return new Lookup([definition]);
        }));

        var result = BindGenericName(Parse(source), context);
        Assert.Same(definition, result.ResolvedType);
        Assert.Same(definition, result.ResolvedNamedDefinition);
        Assert.Empty(result.ResolvedTypeArguments);
    }

    [Fact, Trait("Target", "DotNet")]
    public void ReturnTypeBindsAnOrdinaryAccessibleDefinitionByDefault()
    {
        var context = Services();
        var definition = Named("Library", "ReturnType");
        var argument = Named("Library", "Argument");
        var constructed = Named("Library", "Closed");
        Set(definition, "get_Arity", 1);
        Set(definition, "get_ConstructedFrom", null);
        Set(definition, "Construct", constructed);
        Set(context, "LookupAccessibleType", definition);
        Set(context, "Resolve", Success(argument));
        var construction = Make<Construction>(SymbolKind.Assembly, "Compilation");
        Set(construction, "IsRuntimeArrayShape", false);
        Set(context, "get_Construction", construction);

        var result = BindGenericName(Parse("ReturnType<Argument>"), context);
        Assert.Same(constructed, result.ResolvedType);
        Assert.Same(definition, result.ResolvedNamedDefinition);
        Assert.Same(argument, Assert.Single(result.ResolvedTypeArguments));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void FailedLookupSkipsArgumentResolution(bool ambiguous)
    {
        var context = Services();
        var syntax = Parse("Pair<A, B>");
        var left = Named("Left", "Pair");
        var right = Named("Right", "Pair");
        Set(context, "LookupAccessibleType", null);
        Set(context, "LookupImportedType", ambiguous ? new Lookup([left, right]) : new Lookup([]));
        var result = BindGenericName(syntax, context);
        Assert.Equal(ambiguous, result.IsAmbiguous);
        Assert.Equal(ambiguous ? TypeResolutionFailureKind.Ambiguous : TypeResolutionFailureKind.GenericTypeNotFound,
            Assert.Single(result.FailureKinds));
        Assert.Same(syntax, Assert.Single(result.Issues).Syntax);
        if (ambiguous)
            Assert.Equal(new[] { left, right }, result.AmbiguousCandidates);
    }

    [Fact, Trait("Target", "Shared")]
    public void NestedFailuresPreserveOrderAndPreventConstruction()
    {
        var context = Services();
        Set(context, "LookupAccessibleType", Named("Library", "Pair"));
        var visited = new List<string>();
        Set(context, "Resolve", new Func<object?[]?, object?>(args =>
        {
            var syntax = Assert.IsAssignableFrom<TypeSyntax>(args![0]);
            visited.Add(syntax.ToString());
            return Failure(context, syntax);
        }));

        var result = BindGenericName(Parse("Pair<Missing, Box<Other>>"), context);
        Assert.Equal(new[] { "Missing", "Box<Other>" }, visited);
        Assert.Equal(new[] { "Missing", "Missing", "Box<Other>", "Box<Other>" },
            result.Issues.Select(i => i.Syntax.ToString()));
        Assert.Empty(result.ResolvedTypeArguments);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(true)]
    [InlineData(false)]
    public void ProjectionMapsOnlyVoidToUnit(bool returnsVoid)
    {
        var context = Services(projection: true);
        var returned = Named("Library", "Result");
        var unit = Named("Runtime", "Unit");
        if (returnsVoid)
        {
            Set(returned, "get_SpecialType", SpecialType.System_Void);
            Set(context, "get_UnitType", unit);
        }

        var function = new StructuralFunctionTypeSymbol([], [], returned, Named("Runtime", "Object"));
        Set(context, "Resolve", Success(function));
        ((IdentityProxy)context).ReadOnce.Add("Resolve");
        var result = BindGenericName(Parse("ReturnType<F>"), context);
        Assert.Same(returnsVoid ? unit : returned, result.ResolvedType);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyFunctionConstrainedParametersProduceDeferredProjections(bool constrained)
    {
        var context = Services(projection: true);
        var parameter = Parameter("F", 0);
        Set(parameter, "get_ConstraintKind", constrained ? TypeParameterConstraintKind.FunctionType : TypeParameterConstraintKind.None);
        Set(context, "Resolve", Success(parameter));
        Set(context, "get_UnitType", Named("Runtime", "Unit"));
        var result = BindGenericName(Parse("ReturnType<F>"), context);
        if (constrained)
            Assert.Same(parameter, Assert.IsAssignableFrom<FunctionReturnTypeSymbol>(result.ResolvedType).FunctionType);
        else
            Assert.Equal(TypeResolutionFailureKind.GenericTypeNotFound, Assert.Single(result.FailureKinds));
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("ReturnType<Missing>")]
    [InlineData("ReturnType<Missing, Valid>")]
    public void ProjectionRetainsOperandFailuresBeforeCheckingArity(string source)
    {
        var context = Services(projection: true);
        Set(context, "Resolve", new Func<object?[]?, object?>(args =>
        {
            var syntax = Assert.IsAssignableFrom<TypeSyntax>(args![0]);
            return syntax.ToString() == "Missing" ? Failure(context, syntax) : Success(Named("Library", "Valid"));
        }));

        var result = BindGenericName(Parse(source), context);
        Assert.Equal(new[] { TypeResolutionFailureKind.TypeArgumentFailed, TypeResolutionFailureKind.TypeNotFound },
            result.FailureKinds);
        Assert.All(result.Issues, issue => Assert.Equal("Missing", issue.Syntax.ToString()));
    }

    private static Context Services(bool projection = false)
    {
        var context = Make<Context>(SymbolKind.Assembly, "Binder");
        Set(context, "get_ErrorTypeSymbol", Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error));
        Set(context, "get_SupportsFunctionReturnTypeProjection", projection);
        return context;
    }

    private static ResolveTypeResult Success(TypeSymbol type) => new() { ResolvedType = type };

    private static ResolveTypeResult Failure(Context context, TypeSyntax syntax) => new()
    {
        ResolvedType = context.ErrorTypeSymbol,
        Failed = true,
        FailureKinds = [TypeResolutionFailureKind.TypeNotFound],
        Issues = [ResolveTypeResult.ResolutionIssue.Failure(syntax, TypeResolutionFailureKind.TypeNotFound)]
    };

    private static GenericNameSyntax Parse(string source)
    {
        var parser = new NameSyntaxParser(new BaseParseContext(new Lexer(new StringReader(source))), true);
        var syntax = Assert.IsType<GenericNameSyntax>(parser.ParseTypeName().CreateRed());
        Assert.Empty(parser.Diagnostics);
        return syntax;
    }
}
