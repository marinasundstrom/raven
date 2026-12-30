using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class MemberCanBePrivateAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9016";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Member can be private",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "'{0}' can be made private.",
        category: "Design",
        defaultSeverity: DiagnosticSeverity.Info);

    public override void Initialize(AnalysisContext context)
    {
        context.RegisterCompilationAction(AnalyzeCompilation);
    }

    private static void AnalyzeCompilation(CompilationAnalysisContext context)
    {
        var isConsoleApplication = context.Compilation.Options.OutputKind == OutputKind.ConsoleApplication;
        var candidates = CollectCandidates(
            context.Compilation,
            isConsoleApplication,
            context.SyntaxTree,
            context.CancellationToken);
        if (candidates.Count == 0)
            return;

        var referenced = new HashSet<Symbol>(SymbolEqualityComparer.Default);
        MarkReferences(context.Compilation, candidates, referenced, context.CancellationToken);

        foreach (var (symbol, candidate) in candidates)
        {
            if (referenced.Contains(symbol))
                context.ReportDiagnostic(Diagnostic.Create(Descriptor, candidate.Location, symbol.Name));
        }
    }

    private static Dictionary<Symbol, Candidate> CollectCandidates(
        Compilation compilation,
        bool isConsoleApplication,
        SyntaxTree? targetTree,
        CancellationToken cancellationToken)
    {
        var candidates = new Dictionary<Symbol, Candidate>(SymbolEqualityComparer.Default);
        var syntaxTrees = targetTree is null ? compilation.SyntaxTrees : [targetTree];
        foreach (var tree in syntaxTrees)
        {
            var semanticModel = compilation.GetSemanticModel(tree);
            var root = tree.GetRoot(cancellationToken);

            foreach (var typeDecl in root.DescendantNodesAndSelf().OfType<TypeDeclarationSyntax>())
            {
                cancellationToken.ThrowIfCancellationRequested();

                if (typeDecl.Kind is not (SyntaxKind.ClassDeclaration or SyntaxKind.StructDeclaration))
                    continue;

                if (semanticModel.GetDeclaredSymbol(typeDecl) is not NamedTypeSymbol containingType)
                    continue;

                foreach (var member in typeDecl.Members)
                {
                    var declaration = member switch
                    {
                        MethodDeclarationSyntax method => (SyntaxNode)method,
                        EventDeclarationSyntax eventDecl => eventDecl,
                        FieldDeclarationSyntax field when field.Declaration.Declarators.Count == 1 => field.Declaration.Declarators[0],
                        _ => null
                    };
                    if (declaration is null || semanticModel.GetDeclaredSymbol(declaration) is not { } symbol ||
                        !CanBePrivate(symbol, isConsoleApplication))
                        continue;

                    var location = declaration switch
                    {
                        MethodDeclarationSyntax method => method.Identifier.GetLocation(),
                        EventDeclarationSyntax eventDecl => eventDecl.Identifier.GetLocation(),
                        VariableDeclaratorSyntax variable => variable.Identifier.GetLocation(),
                        _ => declaration.GetLocation()
                    };
                    candidates[AnalyzerContractFacts.GetDeclaration(symbol)] = new Candidate(containingType, location);
                }
            }
        }

        return candidates;
    }

    private static bool CanBePrivate(Symbol symbol, bool isConsoleApplication)
    {
        symbol = symbol.UnderlyingSymbol;

        if (symbol.IsImplicitlyDeclared ||
            symbol.DeclaredAccessibility is Accessibility.Private or Accessibility.NotApplicable ||
            symbol.ContainingType is null ||
            symbol.ContainingType.TypeKind is not (TypeKind.Class or TypeKind.Struct))
        {
            return false;
        }

        if (!isConsoleApplication && symbol.DeclaredAccessibility is not Accessibility.Internal)
            return false;

        return symbol switch
        {
            MethodSymbol method => method.MethodKind == MethodKind.Ordinary && !method.IsAbstract &&
                !AnalyzerContractFacts.IsContractMethod(method),
            EventSymbol evt => evt.ExplicitInterfaceImplementations.IsDefaultOrEmpty && !ImplementsInterfaceEvent(evt),
            FieldSymbol => true,
            _ => false
        };
    }

    private static bool ImplementsInterfaceEvent(EventSymbol symbol)
    {
        if (symbol.ContainingType is not { } owner)
            return false;

        foreach (var contract in owner.AllInterfaces)
        {
            foreach (var member in contract.GetMembers(symbol.Name))
            {
                if (member is EventSymbol evt && SymbolEqualityComparer.Default.Equals(evt.Type, symbol.Type))
                    return true;
            }
        }
        return false;
    }

    private static void MarkReferences(
        Compilation compilation,
        Dictionary<Symbol, Candidate> candidatesBySymbol,
        HashSet<Symbol> referencedInside,
        CancellationToken cancellationToken)
    {
        var candidateNames = candidatesBySymbol.Keys
            .Select(static symbol => symbol.Name)
            .ToHashSet(StringComparer.Ordinal);

        foreach (var tree in compilation.SyntaxTrees)
        {
            var model = compilation.GetSemanticModel(tree);
            var root = tree.GetRoot(cancellationToken);

            foreach (var node in root.DescendantNodesAndSelf())
            {
                if (node is not SimpleNameSyntax name || !candidateNames.Contains(name.Identifier.ValueText))
                    continue;

                cancellationToken.ThrowIfCancellationRequested();
                SyntaxNode reference = name.Parent is MemberAccessExpressionSyntax access && access.Name.Span == name.Span
                    ? access : name;

                // Resolve the callee. Invoking a delegate field binds the call itself to Invoke.
                Symbol? symbol;
                try
                {
                    symbol = model.GetSymbolInfo(reference, cancellationToken).Symbol;
                }
                catch (Exception ex) when (ex is not OperationCanceledException)
                {
                    continue;
                }

                if (symbol is null)
                    continue;
                var key = AnalyzerContractFacts.GetDeclaration(symbol);
                if (!candidatesBySymbol.TryGetValue(key, out var candidate))
                    continue;

                if (IsInsideContainingType(node, model, candidate.ContainingType))
                    referencedInside.Add(key);
                else
                    candidatesBySymbol.Remove(key);

                if (candidatesBySymbol.Count == 0)
                    return;
            }
        }
    }

    private static bool IsInsideContainingType(SyntaxNode node, SemanticModel model, NamedTypeSymbol containingType)
    {
        var ownerTypeSyntax = node.FirstAncestorOrSelf<TypeDeclarationSyntax>();
        if (ownerTypeSyntax is null)
            return false;

        var ownerType = model.GetDeclaredSymbol(ownerTypeSyntax);
        return ownerType is not null && SymbolEqualityComparer.Default.Equals(ownerType, containingType);
    }

    private readonly record struct Candidate(NamedTypeSymbol ContainingType, Location Location);
}
