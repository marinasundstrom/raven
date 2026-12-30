using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface IfExpressionServices : CommonTypeServices
{
    Dictionary<string, (LocalSymbol Symbol, int Depth)> BranchLocals { get; }
    TypeSymbol ErrorType { get; }
    TypeSymbol ObjectType { get; }
    BoundExpression BindCondition(ExpressionSyntax syntax);
    TypeSymbol? ConditionalTarget(ExpressionSyntax syntax);
    void RegisterCondition(BoundPattern pattern);
    BoundExpression BindBranch(SyntaxNode scope, ExpressionSyntax expression, TypeSymbol? target);
    BoundExpression ConvertBranch(TypeSymbol target, BoundExpression expression, ExpressionSyntax syntax);
}

internal static class IfExpressionBinding
{
    private readonly record struct Shadow(string Name, LocalSymbol? Symbol, int Depth);

    internal static BoundExpression Bind(IfExpressionServices services, DiagnosticBag diagnostics, IfExpressionSyntax syntax)
        => Bind(services, diagnostics, syntax, (syntax.Condition as IsPatternExpressionSyntax)?.Pattern, syntax.Expression, syntax.ElseClause);

    internal static BoundExpression Bind(IfExpressionServices services, DiagnosticBag diagnostics, IfPatternExpressionSyntax syntax)
        => Bind(services, diagnostics, syntax, syntax.Pattern, syntax.Expression, syntax.ElseClause);

    private static BoundExpression Bind(IfExpressionServices services, DiagnosticBag diagnostics,
        ExpressionSyntax syntax, PatternSyntax? pattern, ExpressionSyntax body, ElseExpressionClauseSyntax? alternative)
    {
        var shadows = pattern is null ? null : Capture(services, pattern);
        BoundExpression condition;
        TypeSymbol? target;
        BoundExpression first;
        BoundExpression? second = null;
        try
        {
            condition = services.BindCondition(syntax);
            target = services.ConditionalTarget(syntax);
            if (target is null && alternative is not null && NeedsTarget(body) && !NeedsTarget(alternative.Expression))
            {
                // Bind the independent branch outside the condition's temporary scope.
                var active = Suspend(services, shadows);
                second = services.BindBranch(alternative, alternative.Expression, null);
                Restore(services, active);
            }

            // Cached conditions retain their symbols but not their temporary scope.
            if (condition is BoundIsPatternExpression test)
                services.RegisterCondition(test.Pattern);
            first = services.BindBranch(syntax, body, Usable(target ?? (BoundNodeFacts.IsAbruptExpression(second) ? null : second?.Type)));
        }
        finally
        {
            Restore(services, shadows);
        }

        if (alternative is null)
        {
            diagnostics.ReportIfExpressionRequiresElse(syntax.GetLocation());
            return new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.OtherError);
        }

        var exitsThen = BoundNodeFacts.IsAbruptExpression(first);
        second ??= services.BindBranch(alternative, alternative.Expression,
            Usable(target ?? (!exitsThen && NeedsTarget(alternative.Expression) ? first.Type : null)));
        var exitsElse = BoundNodeFacts.IsAbruptExpression(second);
        // A transfer exits the surrounding control flow without supplying a value.
        var left = (exitsThen && !exitsElse ? second : first).Type ?? services.ErrorType;
        var right = (exitsElse && !exitsThen ? first : second).Type ?? services.ErrorType;

        if (ResultType(services, left, right, target) is not { } result)
        {
            diagnostics.ReportCannotConvertFromTypeToType(
                left.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
                right.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
            return new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.TypeMismatch);
        }

        return new BoundIfExpression(condition,
            exitsThen ? first : services.ConvertBranch(result, first, body),
            exitsElse ? second : services.ConvertBranch(result, second, alternative.Expression));
    }

    private static TypeSymbol? Usable(TypeSymbol? type) => type?.TypeKind == TypeKind.Error ? null : type;

    private static bool NeedsTarget(ExpressionSyntax expression)
    {
        while (true)
        {
            switch (expression)
            {
                case ParenthesizedExpressionSyntax wrapper:
                    expression = wrapper.Expression;
                    break;
                case BlockSyntax block when block.Statements.Count > 0 && block.Statements[^1] is ExpressionStatementSyntax last:
                    expression = last.Expression;
                    break;
                default:
                    return expression is CollectionExpressionSyntax { Elements.Count: 0 };
            }
        }
    }

    private static List<Shadow>? Capture(IfExpressionServices services, PatternSyntax pattern)
    {
        List<Shadow>? shadows = null;
        foreach (var node in pattern.DescendantNodesAndSelf())
        {
            if (node is not SingleVariableDesignationSyntax designation)
                continue;
            var identifier = designation.Identifier;
            var name = identifier.ValueText;
            if (string.IsNullOrEmpty(name) || identifier.Text == "_")
                continue;
            shadows ??= new List<Shadow>();
            shadows.Add(Read(services, name));
        }
        return shadows;
    }

    private static Shadow Read(IfExpressionServices services, string name)
        => services.BranchLocals.TryGetValue(name, out var slot)
            ? new Shadow(name, slot.Symbol, slot.Depth) : new Shadow(name, null, 0);

    private static List<Shadow>? Suspend(IfExpressionServices services, List<Shadow>? shadows)
    {
        if (shadows is null)
            return null;
        var active = new List<Shadow>(shadows.Count);
        foreach (var shadow in shadows)
            active.Add(Read(services, shadow.Name));
        Restore(services, shadows);
        return active;
    }

    private static void Restore(IfExpressionServices services, List<Shadow>? shadows)
    {
        if (shadows is null)
            return;
        var locals = services.BranchLocals;
        foreach (var shadow in shadows)
        {
            if (shadow.Symbol is { } symbol)
                locals[shadow.Name] = (symbol, shadow.Depth);
            else
                locals.Remove(shadow.Name);
        }
    }

    internal static TypeSymbol? ResultType(IfExpressionServices services, TypeSymbol left, TypeSymbol right, TypeSymbol? target)
    {
        var inferred = CommonTypeBinding.Infer(services, left, right);
        if (target is not null)
        {
            if (target.TypeKind != TypeKind.Error && Accepts(services, target, left, right) &&
                (inferred is null || !PreferInferred(inferred, target)))
                return target;
            return inferred ?? services.ErrorType;
        }

        if (SymbolEqualityComparer.Default.Equals(left, right))
            return inferred;

        // Infer returns the interface operand itself when the other branch can convert to it.
        if (inferred?.TypeKind == TypeKind.Interface &&
            ((right.IsValueType && ReferenceEquals(inferred, left)) ||
             (left.IsValueType && ReferenceEquals(inferred, right))))
            return inferred;

        if (ReferenceLike(left) && ReferenceLike(right))
        {
            if (inferred is null || inferred.SpecialType == SpecialType.System_Object)
            {
                var nominal = TypeSymbolNormalization.GetBestCommonType([left, right]);
                if (Accepts(services, nominal, left, right))
                    return nominal;
            }
            if (inferred is not null && inferred.TypeKind != TypeKind.Error)
            {
                if (Accepts(services, inferred, left, right))
                    return inferred.SpecialType == SpecialType.System_ValueType ? null : inferred;
                var root = services.ObjectType;
                if (root.TypeKind != TypeKind.Error && Accepts(services, root, left, right))
                    return root;
            }
        }

        return inferred?.SpecialType == SpecialType.System_ValueType ||
            inferred is NamedTypeSymbol { TypeKind: TypeKind.Interface or TypeKind.TypeParameter } ? null : inferred;
    }

    private static bool ReferenceLike(TypeSymbol type)
        => !type.IsValueType && type.TypeKind is not (TypeKind.Error or TypeKind.TypeParameter);

    private static bool Accepts(IfExpressionServices services, TypeSymbol target, TypeSymbol left, TypeSymbol right)
        => services.CanAssign(target, left) && services.CanAssign(target, right);

    private static bool PreferInferred(TypeSymbol inferred, TypeSymbol target)
    {
        if (target is TypeParameterSymbol)
            return inferred is not TypeParameterSymbol;
        if (target is not NamedTypeSymbol expected || inferred is not NamedTypeSymbol actual)
            return false;

        var placeholders = expected.TypeArguments;
        if (placeholders.IsDefaultOrEmpty)
            return false;
        var arguments = actual.TypeArguments;
        if (arguments.IsDefaultOrEmpty || placeholders.Length != arguments.Length ||
            !SymbolEqualityComparer.Default.Equals(expected.OriginalDefinition as NamedTypeSymbol ?? expected,
                actual.OriginalDefinition as NamedTypeSymbol ?? actual))
            return false;

        for (var i = 0; i < arguments.Length; i++)
            if (placeholders[i] is TypeParameterSymbol && arguments[i] is not TypeParameterSymbol)
                return true;
        return false;
    }
}
