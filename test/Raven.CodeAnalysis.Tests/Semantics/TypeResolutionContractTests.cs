using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class TypeResolutionContractTests
{
    [Fact]
    public void DefaultOptionsPreferExplicitSubstitutionsAndUseBinderImports()
    {
        var options = new TypeResolutionOptions();
        Assert.Equal(SubstitutionPrecedence.OptionsWin, options.SubstitutionPrecedence);
        Assert.Null(options.TypeParameterSubstitutions);
        Assert.Null(options.ImportedScopesOverride);
    }

    [Fact]
    public void ResolutionRejectsErrorsAmbiguityAndExplicitFailures()
    {
        var type = Named("A", "Example.Item");
        var result = new ResolveTypeResult { ResolvedType = type };
        Assert.True(result.Success);
        Assert.False(result.Issues.IsDefault);
        Assert.False(result.FailureKinds.IsDefault);
        Assert.False(result.ResolvedTypeArguments.IsDefault);
        Assert.False(result.AmbiguousCandidates.IsDefault);
        Assert.False((result with { Failed = true }).Success);
        Assert.False((result with { IsAmbiguous = true }).Success);
        Assert.False((result with { ResolvedType = Error() }).Success);
        Assert.True(result.Success);
    }

    [Fact]
    public void SuccessPreservesOrderWithoutRequestingAnyFrameworkType()
    {
        var services = Make<TypeConstructionServices>(SymbolKind.Assembly, "Unused");
        var first = Named("A", "Example.Left");
        var second = Named("B", "Example.Right");
        var builder = new TypeArgumentBuilder(2);
        builder.Add(SyntaxFactory.IdentifierName("Left"), new ResolveTypeResult { ResolvedType = first });
        builder.Add(SyntaxFactory.IdentifierName("Right"), new ResolveTypeResult { ResolvedType = second });
        var result = builder.Finish(services);
        Assert.Null(result.Failure);
        Assert.Collection(result.Arguments, arg => Assert.Same(first, arg), arg => Assert.Same(second, arg));
    }

    [Fact]
    public void FailureReportsNestedAndAmbiguousArgumentsInSourceOrderWithoutPartialArguments()
    {
        var services = Make<TypeConstructionServices>(SymbolKind.Assembly, "Compilation");
        var error = Error();
        Set(services, "get_ErrorTypeSymbol", error);
        var first = SyntaxFactory.IdentifierName("Missing");
        var second = SyntaxFactory.IdentifierName("Conflict");
        var nested = ResolveTypeResult.ResolutionIssue.Failure(first, TypeResolutionFailureKind.TypeNotFound);
        var left = Named("A", "Example.Item");
        var right = Named("B", "Example.Item");
        var builder = new TypeArgumentBuilder(3);
        builder.Add(first, new ResolveTypeResult
        {
            ResolvedType = error,
            Failed = true,
            FailureKinds = [TypeResolutionFailureKind.TypeNotFound],
            Issues = [nested]
        });
        builder.Add(SyntaxFactory.IdentifierName("Valid"), new ResolveTypeResult { ResolvedType = left });
        builder.Add(second, new ResolveTypeResult
        {
            ResolvedType = error,
            IsAmbiguous = true,
            Failed = true,
            AmbiguousCandidates = [left, right]
        });

        var result = builder.Finish(services);
        Assert.Empty(result.Arguments);
        var failure = Assert.IsType<ResolveTypeResult>(result.Failure);
        Assert.Same(error, failure.ResolvedType);
        Assert.True(failure.Failed);
        Assert.False(failure.IsAmbiguous);
        Assert.Equal(new[]
        {
            TypeResolutionFailureKind.TypeArgumentFailed,
            TypeResolutionFailureKind.TypeNotFound,
            TypeResolutionFailureKind.TypeArgumentAmbiguous
        }, failure.FailureKinds);
        Assert.Collection(failure.Issues,
            issue =>
            {
                Assert.Same(first, issue.Syntax);
                Assert.Equal(TypeResolutionFailureKind.TypeArgumentFailed, issue.Kind);
                Assert.Empty(issue.Candidates);
            },
            issue => Assert.Same(nested, issue),
            issue =>
            {
                Assert.Same(second, issue.Syntax);
                Assert.Equal(TypeResolutionFailureKind.Ambiguous, issue.Kind);
                Assert.Collection(issue.Candidates, item => Assert.Same(left, item), item => Assert.Same(right, item));
            });
    }

    private static TypeSymbol Error() => Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
}
