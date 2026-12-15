using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Host = Raven.CodeAnalysis.TypeBindingHost;
using BindingRuntime = Raven.CodeAnalysis.TypeBindingRuntime;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class TypeResolutionDiagnosticTests
{
    [Theory]
    [InlineData("Box | Box")]
    [InlineData("(Box, Box)")]
    [InlineData("Box -> Box")]
    public void NestedFailuresPreserveFirstGenericNameAndArity(string source)
    {
        var host = Make<Host>(SymbolKind.Assembly, "Binder");
        var runtime = Make<BindingRuntime>(SymbolKind.Assembly, "Compilation");
        var box = Named("Library", "Box");
        Set(box, "get_Arity", 2);
        Set(box, "get_ConstructedFrom", null);
        Set(host, "get_Runtime", runtime);
        Set(runtime, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", false);
        Set(runtime, "get_AllowNullableValueTypes", true);
        Set(runtime, "get_ErrorTypeSymbol", Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error));
        Set(runtime, "GetTypeByMetadataName", box);

        var syntax = Parse(source);
        var result = ResolveTypeSyntax(host, syntax, new TypeResolutionOptions { ImportedScopesOverride = [] });
        var diagnostic = CreateTypeResolutionFailureDiagnostic(result, syntax);
        Assert.Equal("RAV0305", diagnostic.Id);
        Assert.Equal(new object?[] { "Box", 2 }, diagnostic.GetMessageArgs());
        Assert.Equal(syntax.DescendantNodes().OfType<IdentifierNameSyntax>().First().Span, diagnostic.Location.SourceSpan);
    }

    [Fact]
    public void MissingIssueArityFallsBackToDefinition()
    {
        var box = Named("Library", "Box");
        Set(box, "get_Arity", 3);
        var syntax = Parse("Box");
        var result = Failure(ResolveTypeResult.ResolutionIssue.Failure(syntax, TypeResolutionFailureKind.ArityMismatch))
            with
        { ResolvedNamedDefinition = box };

        var diagnostic = CreateTypeResolutionFailureDiagnostic(result);
        Assert.Equal("RAV0305", diagnostic.Id);
        Assert.Equal(new object?[] { "Box", 3 }, diagnostic.GetMessageArgs());
    }

    [Fact]
    public void PointerWrapperPreservesNestedAmbiguityLocation()
    {
        var pointer = Parse("*Box");
        var name = Assert.IsType<PointerTypeSyntax>(pointer).ElementType;
        var result = Failure(
            ResolveTypeResult.ResolutionIssue.Failure(pointer, TypeResolutionFailureKind.PointerElementFailed),
            ResolveTypeResult.ResolutionIssue.Ambiguous(name, []));

        var diagnostic = CreateTypeResolutionFailureDiagnostic(result, pointer);
        Assert.Equal(CompilerDiagnostics.CallIsAmbiguous.Id, diagnostic.Id);
        Assert.Equal(new object?[] { "Box", "Box" }, diagnostic.GetMessageArgs());
        Assert.Equal(name.Span, diagnostic.Location.SourceSpan);
    }

    [Fact]
    public void MissingIssuesUseRootOrLocationlessFallback()
    {
        var syntax = Parse("Missing");
        var failure = Failure();
        var diagnostic = CreateTypeResolutionFailureDiagnostic(failure, syntax);
        Assert.Equal("RAV0103", diagnostic.Id);
        Assert.Equal(syntax.Span, diagnostic.Location.SourceSpan);
        Assert.Same(Location.None, CreateTypeResolutionFailureDiagnostic(failure).Location);
    }

    private static ResolveTypeResult Failure(params ImmutableArray<ResolveTypeResult.ResolutionIssue> issues) =>
        new() { Failed = true, ResolvedType = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error), Issues = issues };

    private static TypeSyntax Parse(string source) =>
        SyntaxTree.ParseText($"let value: {source} = null").GetRoot().DescendantNodes().OfType<TypeSyntax>().First();
}
