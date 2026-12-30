using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Context = Raven.CodeAnalysis.IdentifierBindingServices;
using Lookup = Raven.CodeAnalysis.NamedTypeLookupResult;

namespace Raven.CodeAnalysis.Tests;

public sealed class IdentifierBindingTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("Value")]
    [InlineData("Self")]
    public void SubstitutionsWinWithoutProbingOtherScopes(string name)
    {
        var context = CreateContext();
        var value = Parameter(name, 0);
        Set(context, "LookupSubstitution", value);
        var result = BindIdentifier(SyntaxFactory.IdentifierName(name), context);
        Assert.Same(value, result.ResolvedType);
        Assert.Null(result.ResolvedNamedDefinition);
    }

    [Fact, Trait("Target", "Shared")]
    public void LocalAliasKeepsItsOwnIdentity()
    {
        var alias = Named("Local", "Value");
        Set(alias, "get_IsAlias", true);
        var context = CreateContext();
        Set(context, "LookupLocalType", alias);
        var result = BindIdentifier(SyntaxFactory.IdentifierName("Value"), context);
        Assert.Same(alias, result.ResolvedType);
        Assert.Same(alias, result.ResolvedNamedDefinition);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void WrongArityDoesNotRequestAnErrorWhenAnotherScopeMatches(bool accessible)
    {
        var context = CreateContext();
        var plain = Definition(0);
        Set(context, "LookupLocalType", Definition(1));
        Set(context, "LookupAccessibleType", accessible ? plain : null);
        if (!accessible)
        {
            Set(context, "LookupImportedType", new Func<object?[]?, object?>(args =>
            {
                Assert.Equal("Value", args![0]);
                Assert.Equal(0, args[1]);
                return new Lookup([plain]);
            }));
        }

        var result = BindIdentifier(SyntaxFactory.IdentifierName("Value"), context);
        Assert.Same(plain, result.ResolvedNamedDefinition);
        Assert.True(result.Success);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void UnsatisfiedGenericRetainsDefinitionAndSyntax(bool local)
    {
        var context = CreateContext();
        var generic = Definition(1);
        Set(context, "LookupLocalType", local ? generic : null);
        Set(context, "LookupAccessibleType", null);
        Set(context, "LookupImportedType", local ? new Lookup([]) : new Lookup([generic]));
        Set(context, "get_ErrorTypeSymbol", Error());
        var syntax = SyntaxFactory.IdentifierName("Value");
        var result = BindIdentifier(syntax, context);
        Assert.Same(generic, result.ResolvedNamedDefinition);
        Assert.Equal(TypeResolutionFailureKind.ArityMismatch, Assert.Single(result.FailureKinds));
        Assert.Same(syntax, Assert.Single(result.Issues).Syntax);
    }

    [Fact, Trait("Target", "Shared")]
    public void ImplicitArgumentsAreReadOnceAndComparedInOrder()
    {
        var context = CreateContext();
        var generic = Definition(2);
        var first = Parameter("T", 0);
        var second = Parameter("U", 1);
        Set(generic, "get_TypeParameters", ImmutableArray.Create(first, second));
        Set(generic, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(first, second));
        ((IdentityProxy)generic).ReadOnce.UnionWith(["get_TypeParameters", "get_TypeArguments"]);
        Set(context, "LookupLocalType", null);
        Set(context, "LookupImportedType", new Lookup([generic]));
        Set(context, "get_ErrorTypeSymbol", Error());
        var result = BindIdentifier(SyntaxFactory.IdentifierName("Value"), context);
        Assert.Equal(TypeResolutionFailureKind.ArityMismatch, Assert.Single(result.FailureKinds));
    }

    [Fact, Trait("Target", "Shared")]
    public void MatchingImportsSupersedeLocalArityMismatchWithAmbiguity()
    {
        var context = CreateContext();
        var left = Definition(0);
        var right = Definition(0);
        Set(context, "LookupLocalType", Definition(1));
        Set(context, "LookupAccessibleType", null);
        Set(context, "LookupImportedType", new Lookup([left, right]));
        Set(context, "get_ErrorTypeSymbol", Error());
        var result = BindIdentifier(SyntaxFactory.IdentifierName("Value"), context);
        Assert.True(result.IsAmbiguous);
        Assert.Equal(TypeResolutionFailureKind.Ambiguous, Assert.Single(result.FailureKinds));
        Assert.Equal(new[] { left, right }, result.AmbiguousCandidates);
        Assert.Equal(result.AmbiguousCandidates, Assert.Single(result.Issues).Candidates);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NativeSelfOnInterfaceUsesRuntimeContractBeforeSubstitutions()
    {
        var context = CreateContext(nativeSelf: true);
        var runtime = Named("Runtime", "Self");
        Set(context, "FindSelfOwner", Make<NamedTypeSymbol>(SymbolKind.Type, "Contract", TypeKind.Interface));
        Set(context, "ResolveRuntimeSelfType", runtime);
        Set(context, "LookupSubstitution", Definition(0));
        Assert.Same(runtime, BindIdentifier(SyntaxFactory.IdentifierName("Self"), context).ResolvedType);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NativeSelfConstructsTheGenericOwnerWithItsOwnParameters()
    {
        var context = CreateContext(nativeSelf: true);
        var owner = Definition(1);
        var parameter = Parameter("T", 0);
        var constructed = Named("Library", "Constructed");
        Set(context, "FindSelfOwner", owner);
        Set(owner, "get_IsGenericType", true);
        Set(owner, "get_TypeParameters", ImmutableArray.Create(parameter));
        Set(owner, "Construct", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(parameter, Assert.Single((TypeSymbol[])args![0]!));
            return constructed;
        }));
        Assert.Same(constructed, BindIdentifier(SyntaxFactory.IdentifierName("Self"), context).ResolvedType);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NativeSelfWithoutOwnerFailsAtTheIdentifier()
    {
        var context = CreateContext(nativeSelf: true);
        Set(context, "FindSelfOwner", null);
        Set(context, "get_ErrorTypeSymbol", Error());
        var syntax = SyntaxFactory.IdentifierName("Self");
        var result = BindIdentifier(syntax, context);
        Assert.Equal(TypeResolutionFailureKind.TypeNotFound, Assert.Single(result.FailureKinds));
        Assert.Same(syntax, Assert.Single(result.Issues).Syntax);
    }

    private static Context CreateContext(bool nativeSelf = false)
    {
        var context = Make<Context>(SymbolKind.Assembly, "Binder");
        Set(context, "get_HasNativeSelfContract", nativeSelf);
        Set(context, "LookupSubstitution", null);
        return context;
    }

    private static NamedTypeSymbol Definition(int arity)
    {
        var type = Named("Library", "Value");
        Set(type, "get_Arity", arity);
        Set(type, "get_ConstructedFrom", null);
        return type;
    }

    private static TypeSymbol Error() => Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
}
