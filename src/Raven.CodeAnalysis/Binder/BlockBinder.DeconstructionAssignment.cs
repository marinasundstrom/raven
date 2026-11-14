using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    // Scoped to binding one existing-target assignment, restored across recursive binding.
    private DeconstructionAssignmentContext? _deconstructionAssignment;

    private sealed class DeconstructionAssignmentContext
    {
        public List<BoundStatement> Captures { get; } = [];
        public List<BoundStatement> Conversions { get; } = [];
        public List<BoundStatement> Stores { get; } = [];
    }

    private BoundPattern BindExistingDeconstructionTarget(ExpressionSyntax syntax, TypeSymbol valueType)
    {
        var context = _deconstructionAssignment!;
        var value = CreateTempLocal("deconstructionValue", valueType, syntax);
        var result = BindAssignment(syntax, syntax, syntax, SyntaxKind.EqualsToken, new BoundLocalAccess(value));
        if (result is not BoundAssignmentExpression assignment)
            return new BoundDiscardPattern(Compilation.ErrorTypeSymbol, BoundExpressionReason.UnsupportedOperation);

        var target = assignment switch
        {
            BoundFieldAssignmentExpression field => new BoundFieldAccess(field.Receiver, field.Field),
            BoundPropertyAssignmentExpression property => new BoundMemberAccessExpression(property.Receiver, property.Property),
            _ => assignment.Left
        };
        if (target is not null)
        {
            var stable = StabilizeMutation(assignment, target, syntax);
            if (stable is BoundBlockExpression block)
            {
                var statements = block.Statements.ToArray();
                context.Captures.AddRange(statements.Take(statements.Length - 1));
                assignment = (BoundAssignmentExpression)((BoundExpressionStatement)statements[^1]).Expression;
            }
        }

        // Finish every conversion before the first observable target write.
        var converted = CreateTempLocal("deconstructionConverted", assignment.Right.Type!, syntax);
        context.Conversions.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(converted, assignment.Right)]));
        var replacements = new Dictionary<BoundNode, BoundExpression>(ReferenceEqualityComparer.Instance)
        {
            [assignment.Right] = new BoundLocalAccess(converted)
        };
        var store = (BoundAssignmentExpression)new MutationLocationRewriter(replacements).Visit(assignment)!;
        context.Stores.Add(new BoundAssignmentStatement(store));
        return new BoundDeclarationPattern(valueType, new BoundSingleVariableDesignator(value));
    }
}
