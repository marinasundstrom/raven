using System;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private Symbol? TryResolveInterestLocalSymbol(ExpressionSyntax expression, bool allowBinding = false)
    {
        if (expression is not IdentifierNameSyntax identifier ||
            string.IsNullOrWhiteSpace(identifier.Identifier.ValueText))
        {
            return null;
        }

        var name = identifier.Identifier.ValueText;

        foreach (var ancestor in expression.Ancestors())
        {
            switch (ancestor)
            {
                case ForStatementSyntax forStatement
                    when forStatement.Body.Span.Contains(expression.Span):
                    {
                        if (forStatement.Target is IdentifierNameSyntax target &&
                            target.Identifier.ValueText == name)
                        {
                            if (TryGetCachedBoundNode(forStatement) is BoundForStatement { Local: { } cachedLocal })
                                return cachedLocal;

                            var iterationType = TryGetForIterationElementType(forStatement.Expression);
                            if (iterationType is not null && iterationType.TypeKind != TypeKind.Error)
                                return CreateSyntheticInterestLocalSymbol(name, iterationType, expression);

                            // Custom enumerators need the actual loop binder. Only authoritative queries may bind here.
                            return allowBinding && GetBoundNode(forStatement) is BoundForStatement bound ? bound.Local : null;
                        }

                        if (forStatement.Target is PatternSyntax pattern)
                        {
                            if (TryResolveContextualPatternSymbol(pattern, expression, name, out var patternSymbol))
                                return patternSymbol;

                            var iterationType = TryGetForIterationElementType(forStatement.Expression);
                            if (iterationType is not null &&
                                TryInferPatternDesignationType(pattern, name, iterationType) is { } patternType)
                            {
                                return CreateSyntheticInterestLocalSymbol(name, patternType, expression);
                            }
                        }

                        break;
                    }

                case IfStatementSyntax or IfExpressionSyntax or IfPatternStatementSyntax or IfPatternExpressionSyntax or WhilePatternStatementSyntax:
                    if (GetVisibleConditionPattern(ancestor, expression) is { } condition &&
                        TryResolvePatternDesignationSymbol(condition, expression, name) is { } conditionalSymbol)
                    {
                        return conditionalSymbol;
                    }

                    break;

                case MatchArmSyntax matchArm:
                    {
                        if (TryResolveContextualPatternSymbol(matchArm.Pattern, expression, name, out var patternSymbol))
                            return patternSymbol;

                        if (GetMatchExpressionScrutinee(matchArm.Parent) is { } matchExpressionScrutinee &&
                            TryGetExpressionType(matchExpressionScrutinee) is { } inputType &&
                            TryInferPatternDesignationType(matchArm.Pattern, name, inputType) is { } patternType)
                        {
                            return CreateSyntheticInterestLocalSymbol(name, patternType, expression);
                        }

                        break;
                    }
            }
        }

        return null;
    }

    private static SyntaxNode? GetVisibleConditionPattern(SyntaxNode ancestor, ExpressionSyntax expression)
        => ancestor switch
        {
            IfStatementSyntax statement when statement.ThenStatement.Span.Contains(expression.Span) => statement.Condition,
            IfExpressionSyntax conditional when conditional.Expression.Span.Contains(expression.Span) => conditional.Condition,
            IfPatternStatementSyntax statement when statement.ThenStatement.Span.Contains(expression.Span) => statement.Pattern,
            IfPatternExpressionSyntax conditional when conditional.Expression.Span.Contains(expression.Span) => conditional.Pattern,
            WhilePatternStatementSyntax loop when loop.Statement.Span.Contains(expression.Span) => loop.Pattern,
            _ => null
        };

    private static ExpressionSyntax? GetMatchExpressionScrutinee(SyntaxNode? matchSyntax)
    {
        return matchSyntax switch
        {
            MatchExpressionSyntax matchExpression => matchExpression.Expression,
            PostfixMatchExpressionSyntax matchExpression => matchExpression.Expression,
            _ => null,
        };
    }

    private bool TryResolveContextualPatternSymbol(
        SyntaxNode patternRoot,
        ExpressionSyntax expression,
        string name,
        out Symbol? symbol)
    {
        symbol = TryResolvePatternDesignationSymbol(patternRoot, expression, name);
        if (symbol is null)
            return false;

        if (GetTypeFromSymbol(symbol) is { TypeKind: not TypeKind.Error } type &&
            type.SpecialType != SpecialType.System_Object)
        {
            return true;
        }

        symbol = null;
        return false;
    }

    private Symbol? TryResolvePatternDesignationSymbol(SyntaxNode patternRoot, ExpressionSyntax expression, string name)
    {
        SingleVariableDesignationSyntax? designation = null;
        var position = expression.Span.Start;
        foreach (var node in patternRoot.DescendantNodesAndSelf())
        {
            if (node is SingleVariableDesignationSyntax single &&
                single.Span.Start <= position && single.Identifier.ValueText == name &&
                (designation is null || single.Span.Start > designation.Span.Start))
            {
                designation = single;
            }
        }

        return designation is not null && TryResolveAvailablePatternDesignationSymbol(designation, out var symbol, allowErrorType: true)
            ? symbol
            : null;
    }

    private bool TryResolveAvailablePatternDesignationSymbol(
        SingleVariableDesignationSyntax designation,
        out LocalSymbol? localSymbol,
        bool allowErrorType = false)
    {
        if (IsExistingAssignmentTargetDesignation(designation))
        {
            localSymbol = null;
            return false;
        }

        return TryGetCachedDesignationLocal(designation, out localSymbol, allowErrorType) ||
            TryBindPatternDesignationForAvailableSymbol(designation, out localSymbol, allowErrorType);
    }

    private bool TryGetCachedDesignationLocal(SingleVariableDesignationSyntax designation,
        out LocalSymbol? localSymbol, bool allowErrorType)
    {
        if (TryGetCachedBoundNode(designation) is BoundSingleVariableDesignator cachedDesignator &&
            (allowErrorType || !cachedDesignator.Local.Type.ContainsErrorType()))
        {
            localSymbol = cachedDesignator.Local;
            return true;
        }

        localSymbol = null;
        return false;
    }

    private static bool IsExistingAssignmentTargetDesignation(SingleVariableDesignationSyntax designation)
    {
        if (HasInlinePatternBindingKeyword(designation))
            return false;

        for (SyntaxNode? current = designation; current is not null; current = current.Parent)
        {
            if (current.Parent is PatternDeclarationAssignmentStatementSyntax patternDeclaration &&
                ContainsNode(patternDeclaration.Left, designation))
            {
                return false;
            }

            if (current.Parent is AssignmentStatementSyntax assignmentStatement &&
                ContainsNode(assignmentStatement.Left, designation))
            {
                return true;
            }

            if (current.Parent is AssignmentExpressionSyntax assignmentExpression &&
                ContainsNode(assignmentExpression.Left, designation))
            {
                return true;
            }
        }

        return false;
    }

    private static bool HasInlinePatternBindingKeyword(SingleVariableDesignationSyntax designation)
    {
        if (IsPatternBindingKeyword(designation.BindingKeyword.Kind))
            return true;

        return designation
            .Ancestors()
            .OfType<VariablePatternSyntax>()
            .Any(pattern =>
                IsPatternBindingKeyword(pattern.BindingKeyword.Kind) &&
                ContainsNode(pattern.Designation, designation));
    }

    private static bool IsPatternBindingKeyword(SyntaxKind kind)
        => kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword;

    private static bool ContainsNode(SyntaxNode root, SyntaxNode node)
        => ReferenceEquals(root.SyntaxTree, node.SyntaxTree) &&
           node.Span.Start >= root.Span.Start &&
           node.Span.End <= root.Span.End;

    private bool TryBindPatternDesignationForAvailableSymbol(
        SingleVariableDesignationSyntax designation,
        out LocalSymbol? localSymbol,
        bool allowErrorType = false)
    {
        Compilation.EnsureSourceDeclarationsDeclared();
        EnsureDeclarations();

        var parameter = designation.FirstAncestorOrSelf<ParameterSyntax>();
        var parameterBody = parameter?.Parent?.Parent switch
        {
            MethodDeclarationSyntax method => (SyntaxNode?)method.Body ?? method.ExpressionBody,
            FunctionStatementSyntax function => (SyntaxNode?)function.Body ?? function.ExpressionBody,
            _ => null
        };
        if (parameter?.Pattern is not null && parameterBody is not null)
        {
            _ = GetBoundNode(parameterBody);
            if (TryGetCachedDesignationLocal(designation, out localSymbol, allowErrorType))
                return true;
        }

        var bindingOwner = GetPatternDesignationBindingOwner(designation) ?? designation;
        if (bindingOwner is not PatternDeclarationAssignmentStatementSyntax &&
            designation.Ancestors().OfType<BlockStatementSyntax>().LastOrDefault() is { } executableRoot)
        {
            _ = GetBoundNode(executableRoot);
            if (TryGetCachedDesignationLocal(designation, out localSymbol, allowErrorType))
                return true;
        }

        var binder = GetBinderForIncrementalSemanticQuery(bindingOwner);
        while (binder is not BlockBinder && binder.ParentBinder is not null)
            binder = binder.ParentBinder;

        var declaredSymbol = binder.BindDeclaredSymbol(designation);
        if (declaredSymbol is LocalSymbol declaredLocal &&
            (allowErrorType || !declaredLocal.Type.ContainsErrorType()))
        {
            localSymbol = declaredLocal;
            return true;
        }

        return TryGetCachedDesignationLocal(designation, out localSymbol, allowErrorType);
    }

    private static SyntaxNode? GetPatternDesignationBindingOwner(SingleVariableDesignationSyntax designation)
        => designation.Ancestors().FirstOrDefault(static ancestor => ancestor is
            MatchExpressionSyntax or
            PostfixMatchExpressionSyntax or
            MatchStatementSyntax or
            IsPatternExpressionSyntax or
            IfPatternStatementSyntax or
            IfPatternExpressionSyntax or
            WhilePatternStatementSyntax or
            ForStatementSyntax or
            PatternDeclarationAssignmentStatementSyntax);

    private TypeSymbol? TryInferPatternDesignationType(PatternSyntax pattern, string name, TypeSymbol expectedType)
    {
        while (pattern is ParenthesizedPatternSyntax parenthesized)
            pattern = parenthesized.Pattern;

        if (pattern is VariablePatternSyntax { Designation: SingleVariableDesignationSyntax designation } &&
            designation.Identifier.ValueText == name)
        {
            return expectedType;
        }

        if (pattern is DeclarationPatternSyntax { Designation: SingleVariableDesignationSyntax declarationDesignation } declarationPattern &&
            declarationDesignation.Identifier.ValueText == name)
        {
            return TryGetTypeSyntaxType(declarationPattern.Type) ?? expectedType;
        }

        if (pattern is PositionalPatternSyntax positional)
        {
            if (positional.Designation is SingleVariableDesignationSyntax positionalDesignation &&
                positionalDesignation.Identifier.ValueText == name)
            {
                return expectedType;
            }

            var tupleElements = expectedType is NamedTypeSymbol namedExpectedType
                ? namedExpectedType.TupleElements
                : [];
            if (!tupleElements.IsDefaultOrEmpty)
            {
                for (var i = 0; i < positional.Elements.Count && i < tupleElements.Length; i++)
                {
                    if (TryInferPatternDesignationType(positional.Elements[i].Pattern, name, tupleElements[i].Type) is { } elementType)
                        return elementType;
                }
            }
        }

        if (pattern is SequencePatternSyntax sequence)
        {
            if (sequence.Designation is SingleVariableDesignationSyntax sequenceDesignation &&
                sequenceDesignation.Identifier.ValueText == name)
            {
                return expectedType;
            }

            var elementType = SequenceTypeUtilities.TryGetElementType(Compilation, expectedType);
            foreach (var element in sequence.Elements)
            {
                var targetType = element.Prefix.OperatorToken.Kind is SyntaxKind.DotDotToken or SyntaxKind.DotDotDotToken
                    ? expectedType
                    : elementType;
                if (targetType is not null &&
                    TryInferPatternDesignationType(element.Pattern, name, targetType) is { } nestedType)
                {
                    return nestedType;
                }
            }
        }

        if (pattern.DescendantNodesAndSelf()
                .OfType<SingleVariableDesignationSyntax>()
                .Any(designation => designation.Identifier.ValueText == name))
        {
            return expectedType;
        }

        return null;
    }

    private LocalSymbol CreateSyntheticInterestLocalSymbol(string name, TypeSymbol type, ExpressionSyntax expression)
    {
        var containingSymbol = GetBinder(expression).ContainingSymbol ?? Compilation.GlobalNamespace;
        return new SourceLocalSymbol(
            name,
            type,
            isMutable: false,
            containingSymbol,
            containingSymbol.ContainingType,
            containingSymbol as NamespaceSymbol ?? containingSymbol.ContainingNamespace,
            locations: [],
            declaringSyntaxReferences: []);
    }

    private TypeSymbol? TryGetForIterationElementType(ExpressionSyntax expression)
    {
        var collectionType = TryGetExpressionType(expression);
        if (collectionType is null || collectionType.TypeKind == TypeKind.Error)
            return null;

        return SequenceTypeUtilities.TryGetElementType(Compilation, collectionType);
    }

    private TypeSymbol? TryGetExpressionType(ExpressionSyntax expression)
    {
        if (TryGetAvailableTypeInfo(expression, out var availableTypeInfo) &&
            (availableTypeInfo.Type ?? availableTypeInfo.ConvertedType) is { } availableType &&
            availableType.TypeKind != TypeKind.Error)
        {
            return availableType;
        }

        if (TryGetCachedSymbolInfo(expression, out var symbolInfo) &&
            GetTypeFromSymbol(symbolInfo.Symbol?.UnderlyingSymbol) is { } symbolType)
        {
            return symbolType;
        }

        return GetTypeInfo(expression).Type;
    }

    private TypeSymbol? TryGetTypeSyntaxType(TypeSyntax typeSyntax)
    {
        if (TryGetCachedSymbolInfo(typeSyntax, out var symbolInfo) &&
            symbolInfo.Symbol?.UnderlyingSymbol is TypeSymbol cachedType)
        {
            return cachedType;
        }

        return GetTypeInfo(typeSyntax).Type;
    }
}
