using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class UnusedPropertyAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9018";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Property is never used",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Property '{0}' is never used.",
        category: "Usage",
        defaultSeverity: DiagnosticSeverity.Warning);

    public override void Initialize(AnalysisContext context)
    {
        context.EnableConcurrentExecution();

        context.RegisterCompilationAction(AnalyzeCompilation);
    }

    private static void AnalyzeCompilation(CompilationAnalysisContext context)
    {
        var includePublic = context.Compilation.Options.OutputKind == OutputKind.ConsoleApplication;
        var candidates = CollectCandidates(context.Compilation, includePublic, context.SyntaxTree, context.CancellationToken);
        if (candidates.Count == 0)
            return;

        var remaining = new HashSet<Symbol>(SymbolEqualityComparer.Default);
        var names = new HashSet<string>(StringComparer.Ordinal);
        foreach (var candidate in candidates)
        {
            remaining.Add(candidate.Symbol);
            names.Add(candidate.Symbol.Name);
        }

        RemoveReferences(context.Compilation, remaining, names, context.CancellationToken);
        foreach (var candidate in candidates)
        {
            if (remaining.Contains(candidate.Symbol))
                context.ReportDiagnostic(Diagnostic.Create(Descriptor, candidate.Location, candidate.Symbol.Name));
        }
    }

    private static List<Candidate> CollectCandidates(
        Compilation compilation,
        bool includePublic,
        SyntaxTree? targetTree,
        CancellationToken cancellationToken)
    {
        var candidates = new List<Candidate>();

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

                foreach (var member in typeDecl.Members)
                {
                    if (member is not PropertyDeclarationSyntax propertyDecl)
                        continue;

                    if (semanticModel.GetDeclaredSymbol(propertyDecl) is not PropertySymbol propertySymbol)
                        continue;

                    if (propertySymbol.IsImplicitlyDeclared ||
                        propertySymbol.IsIndexer ||
                        (!includePublic && propertySymbol.DeclaredAccessibility == Accessibility.Public) ||
                        AnalyzerContractFacts.IsContractProperty(propertySymbol))
                    {
                        continue;
                    }

                    candidates.Add(new Candidate(AnalyzerContractFacts.GetDeclaration(propertySymbol), propertyDecl.Identifier.GetLocation()));
                }
            }
        }

        return candidates;
    }

    private static void RemoveReferences(
        Compilation compilation,
        HashSet<Symbol> remaining,
        HashSet<string> names,
        CancellationToken cancellationToken)
    {
        // References may come from any tree, even when reporting for just one.
        foreach (var tree in compilation.SyntaxTrees)
        {
            var model = compilation.GetSemanticModel(tree);
            foreach (var node in tree.GetRoot(cancellationToken).DescendantNodesAndSelf())
            {
                var target = node is InvocationExpressionSyntax invocation ? invocation.Expression : node;
                if (!CanReferenceCandidate(target, names))
                    continue;

                cancellationToken.ThrowIfCancellationRequested();
                try
                {
                    if (model.GetSymbolInfo(target).Symbol is { } symbol &&
                        remaining.Remove(AnalyzerContractFacts.GetDeclaration(symbol)) && remaining.Count == 0)
                        return;
                }
                catch (Exception ex) when (ex is not OperationCanceledException)
                {
                    continue;
                }
            }
        }
    }

    private static bool CanReferenceCandidate(SyntaxNode node, HashSet<string> names)
        => node switch
        {
            IdentifierNameSyntax identifier => names.Contains(identifier.Identifier.ValueText),
            MemberAccessExpressionSyntax { Name: IdentifierNameSyntax name } => names.Contains(name.Identifier.ValueText),
            _ => false
        };

    private readonly record struct Candidate(Symbol Symbol, Location Location);
}
