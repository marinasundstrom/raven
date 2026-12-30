using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

/// <summary>
/// Reports 'var' locals that are never reassigned and suggests using 'let' instead.
/// </summary>
public sealed class VarCanBeLetAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9004";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Variable can be immutable",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "'{0}' is never reassigned. Use let {0}.",
        category: "Typing",
        defaultSeverity: DiagnosticSeverity.Warning);

    public override void Initialize(AnalysisContext context)
    {
        context.EnableConcurrentExecution();
        context.RegisterSyntaxNodeAction(AnalyzeBodyOwner,
            SyntaxKind.MethodDeclaration,
            SyntaxKind.ConstructorDeclaration,
            SyntaxKind.OperatorDeclaration,
            SyntaxKind.ConversionOperatorDeclaration,
            SyntaxKind.FunctionStatement,
            SyntaxKind.SimpleFunctionExpression,
            SyntaxKind.ParenthesizedFunctionExpression);
        context.RegisterSyntaxNodeAction(AnalyzeCompilationUnit, SyntaxKind.CompilationUnit);
    }

    private static void AnalyzeBodyOwner(SyntaxNodeAnalysisContext context)
    {
        var body = context.Node switch
        {
            BaseMethodDeclarationSyntax method => (SyntaxNode?)method.Body ?? method.ExpressionBody,
            FunctionStatementSyntax function => (SyntaxNode?)function.Body ?? function.ExpressionBody,
            FunctionExpressionSyntax lambda => (SyntaxNode?)lambda.Body ?? lambda.ExpressionBody,
            _ => null
        };
        if (body is null || !ContainsVarDeclaration(body))
            return;

        var collector = new VarRebindingCollector(context.SemanticModel);
        collector.Visit(body);
        collector.Report(context);
    }

    private static void AnalyzeCompilationUnit(SyntaxNodeAnalysisContext context)
    {
        if (context.Node is not CompilationUnitSyntax unit)
            return;

        VarRebindingCollector? collector = null;
        foreach (var member in unit.Members)
        {
            if (member is not GlobalStatementSyntax global)
                continue;
            if (collector is null && ContainsVarDeclaration(global.Statement))
                collector = new VarRebindingCollector(context.SemanticModel);
            collector?.Visit(global.Statement);
        }
        collector?.Report(context);
    }

    private static bool ContainsVarDeclaration(SyntaxNode node)
    {
        foreach (var child in node.DescendantNodesAndSelf())
        {
            if (child is LocalDeclarationStatementSyntax local && local.Declaration.BindingKeyword.Kind == SyntaxKind.VarKeyword)
                return true;
        }

        return false;
    }

    private sealed class VarRebindingCollector(SemanticModel model) : SyntaxWalker
    {
        private readonly Dictionary<LocalSymbol, SyntaxToken> _candidates = new(SymbolEqualityComparer.Default);
        private readonly HashSet<string> _names = new(StringComparer.Ordinal);
        // The fix replaces one keyword for the entire declaration.
        private readonly HashSet<int> _excludedBindings = [];
        private int _closureDepth;

        public void Report(SyntaxNodeAnalysisContext context)
        {
            foreach (var (local, keyword) in _candidates)
            {
                if (!_excludedBindings.Contains(keyword.Span.Start))
                    context.ReportDiagnostic(Diagnostic.Create(Descriptor, keyword.GetLocation(), local.Name));
            }
        }

        public override void DefaultVisit(SyntaxNode node)
        {
            foreach (var child in node.ChildNodes())
                Visit(child);
        }

        public override void VisitFunctionStatement(FunctionStatementSyntax node) => VisitClosure(node);
        public override void VisitSimpleFunctionExpression(SimpleFunctionExpressionSyntax node) => VisitClosure(node);
        public override void VisitParenthesizedFunctionExpression(ParenthesizedFunctionExpressionSyntax node) => VisitClosure(node);

        private void VisitClosure(SyntaxNode node)
        {
            // Nested owners analyze their own declarations. Only look for captures here.
            if (_candidates.Count == 0)
                return;

            _closureDepth++;
            DefaultVisit(node);
            _closureDepth--;
        }

        public override void VisitLocalDeclarationStatement(LocalDeclarationStatementSyntax node)
        {
            var keyword = node.Declaration.BindingKeyword;
            if (_closureDepth == 0 && keyword.Kind == SyntaxKind.VarKeyword)
            {
                foreach (var declarator in node.Declaration.Declarators)
                {
                    if (model.GetDeclaredSymbol(declarator) is not LocalSymbol local)
                    {
                        _excludedBindings.Add(keyword.Span.Start);
                        break;
                    }
                    _candidates[local] = keyword;
                    _names.Add(local.Name);
                }
            }

            base.VisitLocalDeclarationStatement(node);
        }

        public override void VisitIdentifierName(IdentifierNameSyntax node)
        {
            if (_closureDepth == 0 || !_names.Contains(node.Identifier.ValueText) ||
                node.Parent is MemberBindingExpressionSyntax ||
                node.Parent is MemberAccessExpressionSyntax access && access.Name.Span == node.Span)
                return;

            ExcludeReference(node);
        }

        public override void VisitAssignmentStatement(AssignmentStatementSyntax node)
        {
            MarkWritten(node.Left);
            base.VisitAssignmentStatement(node);
        }

        public override void VisitAssignmentExpression(AssignmentExpressionSyntax node)
        {
            MarkWritten(node.Left);
            base.VisitAssignmentExpression(node);
        }

        public override void VisitPrefixOperatorExpression(PrefixOperatorExpressionSyntax node)
        {
            if (node.OperatorToken.Kind is SyntaxKind.PlusPlusToken or SyntaxKind.MinusMinusToken)
                MarkWritten(node.Expression);
            base.VisitPrefixOperatorExpression(node);
        }

        public override void VisitPostfixOperatorExpression(PostfixOperatorExpressionSyntax node)
        {
            if (node.OperatorToken.Kind is SyntaxKind.PlusPlusToken or SyntaxKind.MinusMinusToken)
                MarkWritten(node.Expression);
            base.VisitPostfixOperatorExpression(node);
        }

        public override void VisitArgument(ArgumentSyntax node)
        {
            if (node.RefKindKeyword.Kind is SyntaxKind.RefKeyword or SyntaxKind.OutKeyword)
                MarkWritten(node.Expression);
            base.VisitArgument(node);
        }

        private void MarkWritten(ExpressionOrPatternSyntax target)
        {
            if (_names.Count == 0)
                return;

            if (target is IdentifierNameSyntax identifier)
            {
                if (_names.Contains(identifier.Identifier.ValueText))
                    ExcludeReference(identifier);
                return;
            }

            foreach (var node in target.DescendantNodesAndSelf())
            {
                if (node is IdentifierNameSyntax name && _names.Contains(name.Identifier.ValueText) ||
                    node is SingleVariableDesignationSyntax variable && _names.Contains(variable.Identifier.ValueText))
                {
                    foreach (var local in DataFlowAnalysisHelpers.GetAssignedLocals(model, target))
                        Exclude(local);
                    return;
                }
            }
        }

        private void ExcludeReference(IdentifierNameSyntax node)
        {
            var symbol = model.TryLookupVisibleValueSymbol(node) ?? model.GetSymbolInfo(node).Symbol;
            if (symbol?.UnderlyingSymbol is LocalSymbol local)
                Exclude(local);
        }

        private void Exclude(LocalSymbol local)
        {
            if (_candidates.TryGetValue(local, out var keyword))
                _excludedBindings.Add(keyword.Span.Start);
        }
    }
}
