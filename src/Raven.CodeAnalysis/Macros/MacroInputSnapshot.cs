using System.Collections.Immutable;

using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Macros;

/// <summary>
/// Provides the compiler-owned token-and-fragment view of one token-tree macro body.
/// </summary>
public sealed record class MacroInputSnapshot
{
    internal MacroInputSnapshot(
        TextSpan bodySpan,
        ImmutableArray<MacroTokenInfo> tokens,
        ImmutableArray<MacroFragmentRegion> fragmentRegions)
    {
        BodySpan = bodySpan;
        Tokens = tokens;
        FragmentRegions = fragmentRegions;
    }

    public TextSpan BodySpan { get; }

    public ImmutableArray<MacroTokenInfo> Tokens { get; }

    public ImmutableArray<MacroFragmentRegion> FragmentRegions { get; }

    /// <summary>
    /// Finds token metadata at an authored source position.
    /// </summary>
    public MacroTokenInfo? FindToken(int position)
    {
        if (position < BodySpan.Start || position > BodySpan.End)
            return null;

        foreach (var token in Tokens)
        {
            var containsPosition = token.Span.Length == 0
                ? position == token.Span.Start
                : position >= token.Span.Start && position < token.Span.End;
            if (containsPosition)
                return token;
        }

        return null;
    }

    /// <summary>
    /// Finds the most specific Raven fragment region at an authored source position.
    /// </summary>
    public MacroFragmentRegion? FindFragmentRegion(int position)
    {
        if (position < BodySpan.Start || position > BodySpan.End)
            return null;

        return FindFragmentRegion(FragmentRegions, position);
    }

    internal static MacroFragmentRegion? FindFragmentRegion(ImmutableArray<MacroFragmentRegion> regions, int position)
    {
        MacroFragmentRegion? best = null;
        foreach (var region in regions)
        {
            var containsPosition = region.Span.Length == 0
                ? position == region.Span.Start
                : position >= region.Span.Start && position <= region.Span.End;
            if (!containsPosition)
                continue;

            if (best is { } previous && region.Span.Length >= previous.Span.Length)
                continue;

            best = region;
        }

        return best;
    }
}
