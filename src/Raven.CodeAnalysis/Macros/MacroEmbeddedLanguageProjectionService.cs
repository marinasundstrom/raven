using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroEmbeddedLanguageProjectionService
{
    public static bool TryFindInvocationAtPosition(
        MacroProjectionServices services,
        int position,
        CancellationToken cancellationToken,
        out SyntaxNode? syntax,
        out SyntaxNode? resolutionContext)
    {
        syntax = null;
        resolutionContext = null;
        cancellationToken.ThrowIfCancellationRequested();

        var root = services.SyntaxTree.GetRoot(cancellationToken);
        var searchPosition = Math.Clamp(position - 1, 0, root.FullSpan.End);
        var token = root.FindToken(searchPosition);
        var invocation = token.Parent?.AncestorsAndSelf()
            .FirstOrDefault(static node =>
                node is FreestandingMacroExpressionSyntax { TokenTree: not null } or
                    FreestandingMacroDeclarationSyntax { TokenTree: not null } or
                    FreestandingMacroMemberDeclarationSyntax { TokenTree: not null });
        if (invocation is null)
            return false;

        resolutionContext = invocation;
        for (var nestingDepth = 0; nestingDepth < 16; nestingDepth++)
        {
            var regions = ReferenceEquals(invocation.SyntaxTree, services.SyntaxTree)
                ? services.GetInputFragmentRegions(invocation, cancellationToken)
                : MacroFragmentRegionService.GetFragmentRegions(
                    services,
                    invocation,
                    resolutionContext,
                    cancellationToken);
            var region = regions
                .Where(candidate => candidate.Span.Length == 0
                    ? position == candidate.Span.Start
                    : position >= candidate.Span.Start && position <= candidate.Span.End)
                .OrderBy(static candidate => candidate.Span.Length)
                .FirstOrDefault();
            if (region is null)
            {
                if (CanProvideProjectionAtPosition(services, invocation, resolutionContext, position, cancellationToken))
                {
                    syntax = invocation;
                    return true;
                }

                return false;
            }

            var context = services.CreateFragmentContext(invocation, cancellationToken);
            var fragment = ParseFragment(context, region);
            var nestedSearchPosition = Math.Clamp(position - 1, fragment.FullSpan.Start, fragment.FullSpan.End);
            var nestedToken = fragment.FindToken(nestedSearchPosition);
            var nestedInvocation = nestedToken.Parent?.AncestorsAndSelf()
                .OfType<FreestandingMacroExpressionSyntax>()
                .FirstOrDefault(candidate => candidate.TokenTree?.Span.Contains(nestedSearchPosition) == true);
            if (nestedInvocation is null)
                return false;

            invocation = nestedInvocation;
        }

        return false;
    }

    public static MacroEmbeddedLanguageProjection? GetProjection(
        MacroProjectionServices services,
        SyntaxNode syntax,
        SyntaxNode resolutionContext,
        CancellationToken cancellationToken)
    {
        cancellationToken.ThrowIfCancellationRequested();

        if (!FreestandingMacroInvocation.TryCreate(syntax, out var invocation) ||
            invocation.TokenTree is null ||
            !invocation.TryGetMacroName(out var name) ||
            !services.TryResolveFreestandingMacro(
                resolutionContext,
                name,
                out var loaded,
                out _) ||
            !loaded.Descriptor.HasTokenBody ||
            loaded.Macro is not IMacroEmbeddedLanguageProvider provider)
        {
            return null;
        }

        try
        {
            var context = services.CreateTokenTreeContext(
                invocation,
                loaded.Macro,
                cancellationToken);
            var projection = provider.GetEmbeddedLanguageProjection(context);
            cancellationToken.ThrowIfCancellationRequested();

            if (projection is null ||
                string.IsNullOrWhiteSpace(projection.LanguageId) ||
                projection.Span != context.BodySpan ||
                projection.Text.Length != context.BodySpan.Length)
            {
                return null;
            }

            return projection;
        }
        catch (OperationCanceledException) when (cancellationToken.IsCancellationRequested)
        {
            throw;
        }
        catch
        {
            // Optional macro tooling must not break ordinary editor requests.
            return null;
        }
    }

    private static bool CanProvideProjectionAtPosition(
        MacroProjectionServices services,
        SyntaxNode syntax,
        SyntaxNode resolutionContext,
        int position,
        CancellationToken cancellationToken)
    {
        cancellationToken.ThrowIfCancellationRequested();
        if (!FreestandingMacroInvocation.TryCreate(syntax, out var invocation) ||
            invocation.TokenTree is null ||
            !invocation.TryGetMacroName(out var name) ||
            !services.TryResolveFreestandingMacro(
                resolutionContext,
                name,
                out var loaded,
                out _) ||
            !loaded.Descriptor.HasTokenBody ||
            loaded.Macro is not IMacroEmbeddedLanguageProvider)
        {
            return false;
        }

        var context = services.CreateTokenTreeContext(
            invocation,
            loaded.Macro,
            cancellationToken);
        return context.BodySpan.Contains(position) || context.BodySpan.End == position;
    }

    private static SyntaxNode ParseFragment(
        TokenTreeMacroContext context,
        MacroFragmentRegion region)
        => region.Kind switch
        {
            MacroFragmentKind.Expression => context.ParseExpression(region.BodyRelativeSpan),
            MacroFragmentKind.Statement => context.ParseStatement(region.BodyRelativeSpan),
            MacroFragmentKind.Type => context.ParseType(region.BodyRelativeSpan),
            MacroFragmentKind.Pattern => context.ParsePattern(region.BodyRelativeSpan),
            MacroFragmentKind.MemberDeclaration => context.ParseMemberDeclaration(region.BodyRelativeSpan),
            MacroFragmentKind.Block => context.ParseBlock(region.BodyRelativeSpan),
            _ => throw new InvalidOperationException($"Unsupported macro fragment kind '{region.Kind}'.")
        };
}
