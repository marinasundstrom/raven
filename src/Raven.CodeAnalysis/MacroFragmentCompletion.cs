using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class MacroFragmentCompletion
{
    private const int MaxNestingDepth = 16;

    internal static bool TryGetToken(
        SyntaxToken token,
        SemanticModel semanticModel,
        int position,
        CancellationToken cancellationToken,
        out SyntaxToken fragmentToken,
        out SyntaxNode? invocation,
        out SyntaxNode? resolutionContext,
        out ImmutableArray<MacroFragmentLocal> fragmentLocals)
    {
        fragmentToken = default;
        fragmentLocals = ImmutableArray<MacroFragmentLocal>.Empty;
        resolutionContext = null;
        invocation = FindInvocation(token);
        if (invocation is null)
            return false;
        resolutionContext = invocation;

        var region = semanticModel.GetMacroInputSnapshotCore(invocation, cancellationToken).FindFragmentRegion(position);
        if (region is null)
            return false;
        fragmentLocals = region.Locals;

        var context = invocation switch
        {
            FreestandingMacroExpressionSyntax expression => new TokenTreeMacroContext(
                semanticModel.Compilation,
                semanticModel,
                expression,
                cancellationToken),
            FreestandingMacroDeclarationSyntax declaration => new TokenTreeMacroContext(
                semanticModel.Compilation,
                semanticModel,
                declaration,
                cancellationToken),
            FreestandingMacroMemberDeclarationSyntax member => new TokenTreeMacroContext(
                semanticModel.Compilation,
                semanticModel,
                member,
                cancellationToken),
            _ => throw new InvalidOperationException("Unsupported macro fragment carrier.")
        };
        SyntaxNode fragment = ParseMacroFragment(context, region);

        for (var nestingDepth = 0; ; nestingDepth++)
        {
            cancellationToken.ThrowIfCancellationRequested();
            var span = fragment.FullSpan;
            var nestedSearchPosition = Math.Clamp(position - 1, span.Start, span.End);
            fragmentToken = fragment.FindToken(nestedSearchPosition);
            if (nestingDepth == MaxNestingDepth)
                break;

            var nestedInvocation = FindNestedInvocation(fragmentToken, nestedSearchPosition);
            if (nestedInvocation is null)
                break;

            var nestedRegion = MacroInputSnapshot.FindFragmentRegion(
                MacroFragmentRegionService.GetFragmentRegions(semanticModel, nestedInvocation, invocation, cancellationToken),
                position);
            if (nestedRegion is null)
            {
                fragmentToken = default;
                invocation = nestedInvocation;
                return false;
            }

            if (fragmentLocals.IsEmpty)
                fragmentLocals = nestedRegion.Locals;
            else if (!nestedRegion.Locals.IsEmpty)
                fragmentLocals = fragmentLocals
                    .Concat(nestedRegion.Locals)
                    .GroupBy(static local => local.Name, StringComparer.Ordinal)
                    .Select(static group => group.Last())
                    .ToImmutableArray();

            var nestedContext = new TokenTreeMacroContext(
                semanticModel.Compilation,
                semanticModel,
                nestedInvocation,
                cancellationToken);
            fragment = ParseMacroFragment(nestedContext, nestedRegion);
        }

        if (fragmentToken.Kind == SyntaxKind.None)
            fragmentToken = fragment.GetFirstToken(includeZeroWidth: true);

        return true;
    }

    private static SyntaxNode? FindInvocation(SyntaxToken token)
    {
        for (var node = token.Parent; node is not null; node = node.Parent)
        {
            if (node is FreestandingMacroExpressionSyntax { TokenTree: not null } or
                FreestandingMacroDeclarationSyntax { TokenTree: not null } or
                FreestandingMacroMemberDeclarationSyntax { TokenTree: not null })
                return node;
        }

        return null;
    }

    private static FreestandingMacroExpressionSyntax? FindNestedInvocation(SyntaxToken token, int position)
    {
        for (var node = token.Parent; node is not null; node = node.Parent)
        {
            if (node is FreestandingMacroExpressionSyntax candidate && candidate.TokenTree?.Span.Contains(position) == true)
                return candidate;
        }

        return null;
    }

    private static SyntaxNode ParseMacroFragment(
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
