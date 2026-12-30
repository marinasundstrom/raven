using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroFragmentRegionService
{
    public static ImmutableArray<MacroFragmentRegion> GetFragmentRegions(
        MacroToolingServices services,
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
            !loaded.Descriptor.HasTokenBody)
        {
            return ImmutableArray<MacroFragmentRegion>.Empty;
        }

        try
        {
            var context = services.CreateTokenTreeContext(
                invocation,
                loaded.Macro,
                cancellationToken);
            var regions = ImmutableArray<MacroFragmentRegion>.Empty;
            if (loaded.Macro is IMacroFragmentProvider fragmentProvider)
            {
                regions = fragmentProvider.GetFragmentRegions(context);
            }
            else if (loaded.Macro is IMacroExpansionMetadataProvider)
            {
                regions = services.GetFreestandingMacroExpansion(syntax, cancellationToken)?.FragmentRegions ??
                    ImmutableArray<MacroFragmentRegion>.Empty;
            }
            cancellationToken.ThrowIfCancellationRequested();
            return regions.IsDefaultOrEmpty
                ? ImmutableArray<MacroFragmentRegion>.Empty
                : regions
                    .Where(static region => region is not null)
                    .OrderBy(static region => region.Span.Start)
                    .ThenBy(static region => region.Span.Length)
                    .ToImmutableArray();
        }
        catch (OperationCanceledException) when (cancellationToken.IsCancellationRequested)
        {
            throw;
        }
        catch
        {
            // Tooling queries must remain available when an optional macro capability fails.
            return ImmutableArray<MacroFragmentRegion>.Empty;
        }
    }
}
