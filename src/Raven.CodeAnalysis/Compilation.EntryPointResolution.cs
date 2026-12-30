using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal static bool IsEntryPointCandidate(EntryPointServices services, MethodSymbol method)
        => method is not SynthesizedMainMethodSymbol { ContainsExecutableCode: false } &&
            EntryPointSignature.Matches(method, services);

    internal static MethodSymbol? ResolveEntryPoint(
        EntryPointServices services,
        IEnumerable<Symbol> members,
        out ImmutableArray<Diagnostic> diagnostics)
        => ResolveEntryPointCore(services, members, out diagnostics, CancellationToken.None);

    private static MethodSymbol? ResolveEntryPointCore(
        EntryPointServices services,
        IEnumerable<Symbol> members,
        out ImmutableArray<Diagnostic> diagnostics,
        CancellationToken cancellationToken)
    {
        // An explicit top-level Main can occur after the synthesized program.
        var mains = new List<MethodSymbol>();
        var hasTopLevelMain = false;
        foreach (var member in members)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (member is not MethodSymbol method || method.Name != EntryPointSignature.EntryPointName)
                continue;

            mains.Add(method);
            if (!hasTopLevelMain && method is not SynthesizedMainMethodSymbol)
                hasTopLevelMain = IsTopLevelMain(method);
        }

        cancellationToken.ThrowIfCancellationRequested();
        if (mains.Count == 0)
        {
            diagnostics = [];
            return null;
        }

        var candidates = new Dictionary<string, MethodSymbol>(StringComparer.Ordinal);
        var errors = ImmutableArray.CreateBuilder<Diagnostic>();
        foreach (var method in mains)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (method is SynthesizedMainMethodSymbol main && (hasTopLevelMain || !main.ContainsExecutableCode))
                continue;

            if (!EntryPointSignature.Matches(method, services))
            {
                errors.Add(Diagnostic.Create(CompilerDiagnostics.EntryPointHasInvalidSignature, GetEntryPointDiagnosticLocation(method)));
                continue;
            }

            candidates.TryAdd(method.GetShallowLookupIdentityKey(), method);
        }

        MethodSymbol? entryPoint = null;
        foreach (var candidate in candidates.Values)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (candidates.Count == 1)
                entryPoint = TrySynthesizeEntryPointBridge(services, candidate);
            else
                errors.Add(Diagnostic.Create(CompilerDiagnostics.EntryPointIsAmbiguous, GetEntryPointDiagnosticLocation(candidate)));
        }

        diagnostics = errors.DrainToImmutable();
        return entryPoint;
    }

    private static bool IsTopLevelMain(MethodSymbol method)
    {
        foreach (var reference in method.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is FunctionStatementSyntax { Parent: GlobalStatementSyntax global } &&
                IsTopLevelFunctionMember(global))
                return true;
        }

        return false;
    }

    private static MethodSymbol TrySynthesizeEntryPointBridge(EntryPointServices services, MethodSymbol candidate)
    {
        if (!EntryPointSignature.RequiresEntryPointBridge(candidate.ReturnType, services) ||
            candidate is SynthesizedMainMethodSymbol { AsyncImplementation: not null } ||
            candidate.ContainingSymbol is not SourceNamedTypeSymbol containingType)
            return candidate;

        foreach (var member in containingType.GetMembers("<Main>_EntryPoint"))
        {
            if (member is SynthesizedEntryPointBridgeMethodSymbol existing &&
                SymbolEqualityComparer.Default.Equals(existing.AsyncImplementation, candidate))
                return existing;
        }

        var bridge = new SynthesizedEntryPointBridgeMethodSymbol(
            containingType, candidate.Locations.ToArray(), candidate.DeclaringSyntaxReferences.ToArray(),
            EntryPointSignature.ResolveBridgeReturnType(services, candidate.ReturnType), candidate);
        containingType.AddMember(bridge);
        return bridge;
    }

    private static Location GetEntryPointDiagnosticLocation(MethodSymbol method)
        => method.DeclaringSyntaxReferences.FirstOrDefault()?.GetSyntax() switch
        {
            MethodDeclarationSyntax declaration => declaration.Identifier.GetLocation(),
            FunctionStatementSyntax function => function.Identifier.GetLocation(),
            _ => method.Locations.FirstOrDefault() ?? Location.None
        };
}
