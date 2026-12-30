using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class UnusedLocalAnalyzer : UnusedVariableAnalyzerBase
{
    public const string DiagnosticId = UnusedVariableAnalyzer.DiagnosticId;

    public UnusedLocalAnalyzer()
        : base(reportLocals: true, reportParameters: false)
    {
    }
}

public sealed class UnusedParameterAnalyzer : UnusedVariableAnalyzerBase
{
    public const string DiagnosticId = UnusedVariableAnalyzer.UnusedParameterDiagnosticId;

    public UnusedParameterAnalyzer()
        : base(reportLocals: false, reportParameters: true)
    {
    }
}

public sealed class UnusedVariableAnalyzer : UnusedVariableAnalyzerBase
{
    public const string DiagnosticId = "RAV9027";
    public const string UnusedParameterDiagnosticId = "RAV9030";

    public UnusedVariableAnalyzer()
        : base(reportLocals: true, reportParameters: true)
    {
    }
}

public abstract class UnusedVariableAnalyzerBase : DiagnosticAnalyzer
{
    protected static readonly DiagnosticDescriptor LocalDescriptor = DiagnosticDescriptor.Create(
        id: UnusedVariableAnalyzer.DiagnosticId,
        title: "Value is never used",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Value '{0}' is never used.",
        category: "Usage",
        defaultSeverity: DiagnosticSeverity.Warning);

    protected static readonly DiagnosticDescriptor ParameterDescriptor = DiagnosticDescriptor.Create(
        id: UnusedVariableAnalyzer.UnusedParameterDiagnosticId,
        title: "Parameter is never used",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Parameter '{0}' is never used.",
        category: "Usage",
        defaultSeverity: DiagnosticSeverity.Warning);

    private readonly bool _reportLocals;
    private readonly bool _reportParameters;

    protected UnusedVariableAnalyzerBase(bool reportLocals, bool reportParameters)
    {
        _reportLocals = reportLocals;
        _reportParameters = reportParameters;
    }

    public override void Initialize(AnalysisContext context)
    {
        context.EnableConcurrentExecution();

        if (_reportLocals)
        {
            context.RegisterSyntaxNodeAction(
                AnalyzeCompilationUnit,
                SyntaxKind.CompilationUnit);

            context.RegisterSyntaxNodeAction(
                AnalyzeLocalOwner,
                SyntaxKind.MethodDeclaration,
                SyntaxKind.MacroDeclaration,
                SyntaxKind.FunctionStatement,
                SyntaxKind.ConstructorDeclaration,
                SyntaxKind.OperatorDeclaration,
                SyntaxKind.ConversionOperatorDeclaration,
                SyntaxKind.SimpleFunctionExpression,
                SyntaxKind.ParenthesizedFunctionExpression);
        }

        if (_reportParameters)
            context.RegisterSymbolAction(AnalyzeCallableSymbol, SymbolKind.Method, SymbolKind.Macro);
    }

    private static void AnalyzeLocalOwner(SyntaxNodeAnalysisContext context)
    {
        if (context.Node.SyntaxTree is { } tree && HasBlockingSyntaxDiagnostics(tree, context.CancellationToken))
            return;

        AnalyzeOwner(context.Node, context.SemanticModel, true, context.CancellationToken, context.ReportDiagnostic);
    }

    private static void AnalyzeCallableSymbol(SymbolAnalysisContext context)
    {
        if (context.Symbol is not (MethodSymbol or MacroDeclarationSymbol) ||
            context.Symbol is MethodSymbol method && AnalyzerContractFacts.IsContractMethod(method))
            return;

        var token = context.CancellationToken;
        foreach (var reference in context.Symbol.DeclaringSyntaxReferences)
        {
            token.ThrowIfCancellationRequested();
            var tree = reference.SyntaxTree;
            if (tree is null || HasBlockingSyntaxDiagnostics(tree, token))
                continue;

            AnalyzeOwner(reference.GetSyntax(token), context.Compilation.GetSemanticModel(tree), false, token, context.ReportDiagnostic);
        }
    }

    private static void AnalyzeOwner(SyntaxNode owner, SemanticModel model, bool locals, CancellationToken token, Action<Diagnostic> report)
    {
        var body = GetBody(owner);
        var initializer = (owner as ConstructorDeclarationSyntax)?.Initializer;
        if (body is null && initializer is null)
            return;

        var collector = new OwnerUsageCollector(model, locals, token);
        if (!locals)
        {
            collector.CollectParameters(owner);
            collector.Visit(initializer);
        }

        collector.Visit(body);
        collector.ReportDiagnostics(report);
    }

    private static SyntaxNode? GetBody(SyntaxNode node) => node switch
    {
        BaseMethodDeclarationSyntax method => (SyntaxNode?)method.Body ?? method.ExpressionBody?.Expression,
        MacroDeclarationSyntax macro => (SyntaxNode?)macro.Body ?? macro.ExpressionBody?.Expression,
        FunctionStatementSyntax function => (SyntaxNode?)function.Body ?? function.ExpressionBody?.Expression,
        FunctionExpressionSyntax lambda => (SyntaxNode?)lambda.Body ?? lambda.ExpressionBody?.Expression,
        _ => null
    };

    private static void AnalyzeCompilationUnit(SyntaxNodeAnalysisContext context)
    {
        if (context.Node is not CompilationUnitSyntax unit ||
            unit.SyntaxTree is { } tree && HasBlockingSyntaxDiagnostics(tree, context.CancellationToken))
            return;

        OwnerUsageCollector? collector = null;
        foreach (var member in unit.Members)
        {
            if (member is GlobalStatementSyntax global)
            {
                collector ??= new OwnerUsageCollector(context.SemanticModel, true, context.CancellationToken);
                collector.Visit(global.Statement);
            }
        }
        collector?.ReportDiagnostics(context.ReportDiagnostic);
    }

    private static bool HasBlockingSyntaxDiagnostics(SyntaxTree syntaxTree, CancellationToken cancellationToken)
    {
        return syntaxTree.GetDiagnostics(cancellationToken)
            .Any(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }

    private readonly record struct Candidate(Symbol Symbol, string Name, Location Location, DiagnosticDescriptor Descriptor);

    private sealed class OwnerUsageCollector(SemanticModel model, bool collectLocals, CancellationToken token) : SyntaxWalker
    {
        private readonly Dictionary<Symbol, Candidate> _candidates = new(SymbolEqualityComparer.Default);
        private readonly HashSet<string> _candidateNames = new(StringComparer.Ordinal);
        private readonly HashSet<Symbol> _usedSymbols = new(SymbolEqualityComparer.Default);
        private int _nestedOwnerDepth;
        private bool _isSemanticallyComplete = true;

        public void ReportDiagnostics(Action<Diagnostic> report)
        {
            if (!_isSemanticallyComplete)
                return;

            foreach (var candidate in _candidates.Values)
            {
                token.ThrowIfCancellationRequested();
                if (!_usedSymbols.Contains(candidate.Symbol) && !model.IsCapturedVariable(candidate.Symbol))
                    report(Diagnostic.Create(candidate.Descriptor, candidate.Location, candidate.Name));
            }
        }

        public void CollectParameters(SyntaxNode node)
        {
            IEnumerable<ParameterSyntax> parameters = node switch
            {
                BaseMethodDeclarationSyntax method => method.ParameterList.Parameters,
                MacroDeclarationSyntax macro => macro.ParameterList.Parameters,
                FunctionStatementSyntax function => function.ParameterList.Parameters,
                SimpleFunctionExpressionSyntax function => [function.Parameter],
                ParenthesizedFunctionExpressionSyntax function => function.ParameterList.Parameters,
                _ => []
            };

            foreach (var parameter in parameters)
                CollectParameter(parameter);
        }

        public override void DefaultVisit(SyntaxNode node)
        {
            foreach (var child in node.ChildNodes())
                Visit(child);
        }

        public override void VisitFunctionStatement(FunctionStatementSyntax node) => VisitNestedOwner(node);

        public override void VisitSimpleFunctionExpression(SimpleFunctionExpressionSyntax node) => VisitNestedOwner(node);

        public override void VisitParenthesizedFunctionExpression(ParenthesizedFunctionExpressionSyntax node) => VisitNestedOwner(node);

        private void VisitNestedOwner(SyntaxNode node)
        {
            _nestedOwnerDepth++;
            Visit(GetBody(node));
            _nestedOwnerDepth--;
        }

        public override void VisitLocalDeclarationStatement(LocalDeclarationStatementSyntax node)
        {
            if (collectLocals && _nestedOwnerDepth == 0)
                AddLocalDeclarationCandidates(node.Declaration);

            base.VisitLocalDeclarationStatement(node);
        }

        public override void VisitSingleVariableDesignation(SingleVariableDesignationSyntax node)
        {
            if (collectLocals &&
                _nestedOwnerDepth == 0 &&
                model.GetDeclaredSymbol(node) is LocalSymbol local &&
                !string.IsNullOrEmpty(local.Name) &&
                local.Name != "_")
            {
                AddCandidate(local, local.Name, node.Identifier.GetLocation(), LocalDescriptor);
            }

            base.VisitSingleVariableDesignation(node);
        }

        public override void VisitIdentifierName(IdentifierNameSyntax node)
        {
            if (!CanReferenceLocal(node))
                return;

            TryMarkUsedLocal(node);
        }

        public override void VisitAssignmentStatement(AssignmentStatementSyntax node)
        {
            VisitAssignmentTarget(node.Left, node.OperatorToken.Kind);
            Visit(node.Right);
        }

        public override void VisitAssignmentExpression(AssignmentExpressionSyntax node)
        {
            VisitAssignmentTarget(node.Left, node.OperatorToken.Kind);
            Visit(node.Right);
        }

        public override void VisitForStatement(ForStatementSyntax node)
        {
            Visit(node.Target);
            Visit(node.Expression);
            Visit(node.StepExpression);
            Visit(node.Body);
        }

        public override void VisitDeclarationPattern(DeclarationPatternSyntax node)
        {
            TryMarkUsedLocal(node);
            base.VisitDeclarationPattern(node);
        }

        public override void VisitVariablePattern(VariablePatternSyntax node)
        {
            TryMarkUsedLocal(node);
            base.VisitVariablePattern(node);
        }

        public override void VisitInterpolatedStringExpression(InterpolatedStringExpressionSyntax node)
        {
            foreach (var content in node.Contents)
                Visit(content);
        }

        public override void VisitInterpolation(InterpolationSyntax node)
        {
            TryMarkUsedLocal(node.Expression);
            base.VisitInterpolation(node);
        }

        public override void VisitFreestandingMacroExpression(FreestandingMacroExpressionSyntax node)
        {
            MarkMacroFragmentUses(node);
            base.VisitFreestandingMacroExpression(node);
        }

        public override void VisitFreestandingMacroDeclaration(FreestandingMacroDeclarationSyntax node)
        {
            MarkMacroFragmentUses(node);
            base.VisitFreestandingMacroDeclaration(node);
        }

        private void MarkMacroFragmentUses(SyntaxNode invocation)
        {
            if (_candidateNames.Count == 0)
                return;

            var regions = model.GetMacroFragmentRegionsCore(invocation, token);
            if (regions.IsDefaultOrEmpty)
                return;

            var source = model.SyntaxTree.GetText();
            foreach (var region in regions)
            {
                var end = region.Span.End;
                for (var position = region.Span.Start; position < end; position++)
                {
                    token.ThrowIfCancellationRequested();
                    if (!SyntaxFacts.IsIdentifierStartCharacter(source[position]))
                        continue;

                    var identifierStart = position;
                    position++;
                    while (position < end && SyntaxFacts.IsIdentifierPartCharacter(source[position]))
                        position++;

                    var identifier = source.ToString(new Raven.CodeAnalysis.Text.TextSpan(identifierStart, position - identifierStart));
                    position--;
                    if (!_candidateNames.Contains(identifier))
                        continue;

                    var semanticPosition = identifierStart + Math.Min(1, identifier.Length - 1);
                    var semanticInfo = invocation switch
                    {
                        FreestandingMacroExpressionSyntax expression =>
                            model.GetMacroFragmentSemanticInfo(expression, semanticPosition, token),
                        FreestandingMacroDeclarationSyntax declaration =>
                            model.GetMacroFragmentSemanticInfo(declaration, semanticPosition, token),
                        _ => null
                    };
                    if (semanticInfo?.SymbolInfo.Symbol?.UnderlyingSymbol is { } symbol &&
                        IsLocalOrParameter(symbol))
                    {
                        AddUsedSymbol(symbol);
                        TryMarkEquivalentCandidateByName(identifier, symbol);
                    }
                }
            }
        }

        private void CollectParameter(ParameterSyntax parameter)
        {
            if (model.GetDeclaredSymbol(parameter) is not ParameterSymbol parameterSymbol)
                return;

            if (string.IsNullOrEmpty(parameterSymbol.Name) || parameterSymbol.Name == "_")
                return;

            AddCandidate(parameterSymbol, parameterSymbol.Name, parameter.Identifier.GetLocation(), ParameterDescriptor);
        }

        private void AddLocalDeclarationCandidates(VariableDeclarationSyntax declaration)
        {
            foreach (var declarator in declaration.Declarators)
            {
                if (declarator.Initializer?.Value is FunctionExpressionSyntax)
                    continue;

                if (model.GetDeclaredSymbol(declarator) is not LocalSymbol local)
                    continue;

                if (string.IsNullOrEmpty(local.Name) || local.Name == "_")
                    continue;

                AddCandidate(local, local.Name, declarator.Identifier.GetLocation(), LocalDescriptor);
            }
        }

        private void TryMarkUsedLocal(SyntaxNode node)
        {
            if (node is IdentifierNameSyntax identifier &&
                !_candidateNames.Contains(identifier.Identifier.ValueText))
            {
                return;
            }

            var symbolInfo = model.GetSymbolInfo(node, token);
            if (symbolInfo.Symbol?.UnderlyingSymbol is { } symbol)
            {
                if (symbol is ErrorSymbol)
                {
                    MarkIncompleteIfCandidateReference(node);
                    return;
                }

                if (IsLocalOrParameter(symbol))
                {
                    AddUsedSymbol(symbol);
                    if (!_candidates.ContainsKey(symbol) && node is IdentifierNameSyntax reference)
                        TryMarkEquivalentCandidateByName(reference.Identifier.ValueText, symbol);
                }
                else
                {
                    TryMarkCandidateByName(node);
                }

                return;
            }

            if (symbolInfo.CandidateReason != CandidateReason.None ||
                symbolInfo.CandidateSymbols.IsDefaultOrEmpty)
            {
                MarkIncompleteIfCandidateReference(node);
            }
        }

        private void MarkIncompleteIfCandidateReference(SyntaxNode node)
        {
            if (node is IdentifierNameSyntax identifier &&
                _candidateNames.Contains(identifier.Identifier.ValueText))
            {
                _isSemanticallyComplete = false;
            }
        }

        private void TryMarkCandidateByName(SyntaxNode node)
        {
            if (node is not IdentifierNameSyntax identifier)
                return;

            foreach (var candidate in _candidates.Values)
            {
                if (string.Equals(candidate.Name, identifier.Identifier.ValueText, StringComparison.Ordinal))
                    AddUsedSymbol(candidate.Symbol);
            }
        }

        private void TryMarkEquivalentCandidateByName(string name, Symbol usedSymbol)
        {
            foreach (var candidate in _candidates.Values)
            {
                if (candidate.Symbol.Kind == usedSymbol.Kind &&
                    candidate.Name == name && SameDeclaration(candidate.Symbol, usedSymbol))
                {
                    AddUsedSymbol(candidate.Symbol);
                }
            }
        }

        private static bool SameDeclaration(Symbol candidate, Symbol used)
        {
            var left = candidate.Locations.FirstOrDefault();
            var right = used.Locations.FirstOrDefault();
            return left?.SourceTree is null || right?.SourceTree is null ||
                left.SourceTree != right.SourceTree || left.SourceSpan == right.SourceSpan;
        }

        private void AddCandidate(Symbol symbol, string name, Location location, DiagnosticDescriptor descriptor)
        {
            var key = symbol.UnderlyingSymbol;
            _candidates[key] = new Candidate(key, name, location, descriptor);
            _candidateNames.Add(name);
        }

        private void AddUsedSymbol(Symbol symbol) => _usedSymbols.Add(symbol);

        private static bool IsLocalOrParameter(Symbol symbol) =>
            symbol is (LocalSymbol or ParameterSymbol) && !string.IsNullOrEmpty(symbol.Name);

        private void VisitAssignmentTarget(ExpressionOrPatternSyntax target, SyntaxKind op)
        {
            // A plain write reads only the receiver and indices. Compound updates read the old value too.
            if (op != SyntaxKind.EqualsToken || target is ElementAccessExpressionSyntax)
                Visit(target);
            else if (target is MemberAccessExpressionSyntax member)
                Visit(member.Expression);
        }

        private static bool CanReferenceLocal(IdentifierNameSyntax node)
        {
            return node.Parent switch
            {
                MemberAccessExpressionSyntax memberAccess when ReferenceEquals(memberAccess.Name, node) => false,
                QualifiedNameSyntax => false,
                TypeAnnotationClauseSyntax => false,
                TypeArgumentSyntax => false,
                ImportDirectiveSyntax => false,
                AttributeSyntax => false,
                NameColonSyntax => false,
                _ => true,
            };
        }
    }
}
