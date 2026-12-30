using System.Collections.Generic;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private const int BindingInitializers = 1;
    private const int InitializersBound = 2;
    private int _constructorBindingState;
    private Dictionary<SourceMethodSymbol, SelfConstructorInitializerSyntax>? _pendingDelegations;

    internal void EnsureConstructorInitializersBound()
    {
        BindConstructorInitializers();
        if (_pendingDelegations is not { } delegations)
            return;

        _pendingDelegations = null;
        ConstructorInitializerBinding.ReportCycles(Compilation, SyntaxTree, delegations, _declarationDiagnostics);
    }

    // A chain may cross partial declarations. Bind the other part without
    // recursively starting a second cycle analysis or collecting body diagnostics.
    internal void BindConstructorInitializersForCycle()
    {
        // Two models may be following edges back to each other while holding
        // their own gates. Published edges can be read without taking both.
        if (Volatile.Read(ref _constructorBindingState) == InitializersBound)
            return;

        using var access = EnterSemanticAccess(CancellationToken.None);
        EnsureDeclarations();
        BindConstructorInitializers();
    }

    private void BindConstructorInitializers()
    {
        if (_constructorBindingState != 0)
            return;

        _constructorBindingState = BindingInitializers;
        _pendingDelegations = ConstructorInitializerBinding.Bind(this, _declarationDiagnostics);
        Interlocked.Exchange(ref _constructorBindingState, InitializersBound);
    }

    internal Binder GetConstructorInitializerParent(TypeDeclarationSyntax declaration)
        => GetBinderForIncrementalSemanticQuery(declaration);
}

internal static class ConstructorInitializerBinding
{
    internal static Dictionary<SourceMethodSymbol, SelfConstructorInitializerSyntax>? Bind(SemanticModel model, DiagnosticBag diagnostics)
    {
        Dictionary<SourceMethodSymbol, SelfConstructorInitializerSyntax>? delegations = null;
        foreach (var node in model.SyntaxTree.GetRoot().DescendantNodes())
        {
            if (node is not ConstructorDeclarationSyntax { Initializer: { } syntax, Parent: TypeDeclarationSyntax declaration } source ||
                !model.Compilation.TryGetMethodSymbol(source, out var method) ||
                method is not SourceMethodSymbol { IsStatic: false, MethodKind: MethodKind.Constructor } constructor)
                continue;

            var parent = model.GetConstructorInitializerParent(declaration);
            var binder = new ConstructorInitializerBinder(constructor, new MethodBinder(constructor, parent));
            model.CacheBinderForNode(syntax, binder);
            constructor.SetConstructorInitializer(binder.Bind(syntax));
            foreach (var diagnostic in binder.Diagnostics.AsEnumerable())
                diagnostics.Report(diagnostic);

            if (syntax is SelfConstructorInitializerSyntax self && constructor.DelegatesToSameTypeConstructor)
                (delegations ??= new(SymbolEqualityComparer.Default))[constructor] = self;
        }
        return delegations;
    }

    internal static void ReportCycles(Compilation compilation, SyntaxTree tree,
        Dictionary<SourceMethodSymbol, SelfConstructorInitializerSyntax> delegations, DiagnosticBag diagnostics)
    {
        // Each constructor has at most one outgoing edge. A nonnegative index
        // belongs to the current path. A negative one marks a finished path.
        var positions = new Dictionary<SourceMethodSymbol, int>(SymbolEqualityComparer.Default);
        var path = new List<SourceMethodSymbol>();
        foreach (var start in delegations.Keys)
        {
            var current = start;
            while (true)
            {
                if (positions.TryGetValue(current, out var index))
                {
                    if (index >= 0)
                    {
                        for (var i = index; i < path.Count; i++)
                        {
                            if (delegations.TryGetValue(path[i], out var syntax))
                                diagnostics.ReportConstructorDelegationCycle(syntax.GetLocation());
                        }
                    }
                    break;
                }

                positions.Add(current, path.Count);
                path.Add(current);
                if (current.ConstructorInitializer?.Constructor.OriginalDefinition is not SourceMethodSymbol next)
                    break;

                if (!delegations.ContainsKey(next) && next.DeclaringSyntaxReferences.FirstOrDefault()?.SyntaxTree is { } other && other != tree)
                    compilation.GetSemanticModel(other).BindConstructorInitializersForCycle();

                if (!next.DelegatesToSameTypeConstructor)
                    break;
                current = next;
            }

            foreach (var constructor in path)
                positions[constructor] = -1;
            path.Clear();
        }
    }
}
