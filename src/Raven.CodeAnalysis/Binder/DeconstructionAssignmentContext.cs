using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface DeconstructionAssignmentServices : MutationBindingServices
{
    TypeSymbol ErrorType { get; }
    LocalSymbol CreateTemporary(string name, TypeSymbol type, ExpressionSyntax syntax);
    BoundExpression BindStore(ExpressionSyntax syntax, BoundExpression value);
}

internal sealed class DeconstructionAssignmentContext(DeconstructionAssignmentServices services)
{
    private readonly List<BoundStatement> _captures = [];
    private readonly List<BoundStatement> _conversions = [];
    private readonly List<BoundStatement> _stores = [];

    internal BoundPattern BindTarget(ExpressionSyntax syntax, TypeSymbol valueType)
    {
        var value = services.CreateTemporary("deconstructionValue", valueType, syntax);
        if (services.BindStore(syntax, new BoundLocalAccess(value)) is not BoundAssignmentExpression assignment)
            return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.UnsupportedOperation);

        var stable = MutationBinding.CaptureAssignment(services, assignment, syntax, _captures);
        var converted = services.CreateTemporary("deconstructionConverted", stable.Right.Type!, syntax);
        _conversions.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(converted, stable.Right)]));
        var store = MutationBinding.ReplaceValue(stable, new BoundLocalAccess(converted));
        _stores.Add(new BoundAssignmentStatement(store));
        return new BoundDeclarationPattern(valueType, new BoundSingleVariableDesignator(value));
    }

    internal BoundExpression Complete(BoundPatternAssignmentExpression assignment)
    {
        if (_stores.Count == 0)
            return assignment;

        // Capture every destination before the RHS, then finish all conversions before any write.
        _captures.EnsureCapacity(_captures.Count + 1 + _conversions.Count + _stores.Count);
        _captures.Add(new BoundExpressionStatement(assignment));
        _captures.AddRange(_conversions);
        _captures.AddRange(_stores);
        return new BoundBlockExpression(_captures, assignment.UnitType);
    }
}
