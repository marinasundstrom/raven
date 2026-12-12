using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : PropagationServices
{
    public override BoundNode? VisitPropagateExpression(BoundPropagateExpression node)
    {
        var lowering = RewritePropagateExpression(node);
        if (lowering is null)
            return node;

        lowering.Statements.Add(new BoundExpressionStatement(lowering.SuccessExpression));
        return new BoundBlockExpression(lowering.Statements, GetCompilation().UnitTypeSymbol);
    }

    public override BoundNode? VisitAssignmentStatement(BoundAssignmentStatement node)
    {
        if (node.Expression is BoundIndexerAssignmentExpression { Left: { } access } indexer && access.Captures.Any())
        {
            var target = new BoundIndexerAccessExpression(access.Receiver, access.Arguments, access.Indexer);
            var indexerAssignment = new BoundIndexerAssignmentExpression(target, indexer.Right, indexer.UnitType);
            return VisitStatement(new BoundBlockStatement(access.Captures.Append(new BoundAssignmentStatement(indexerAssignment))));
        }

        // A local target has no receiver or index evaluation to preserve before
        // the right-hand side. Keep residual returns outside its assignment.
        if (node.Expression is BoundLocalAssignmentExpression assignment
            && RewritePropagatingInitializer(assignment.Right) is { } lowering)
        {
            lowering.Statements.Add(new BoundAssignmentStatement(
                new BoundLocalAssignmentExpression(assignment.Local, assignment.Left,
                    lowering.SuccessExpression, assignment.UnitType)));
            return new BoundBlockStatement(lowering.Statements);
        }

        return base.VisitAssignmentStatement(node);
    }

    private bool TryRewritePropagateLocalDeclaration(BoundLocalDeclarationStatement node, out List<BoundStatement> statements)
    {
        statements = new List<BoundStatement>();
        var changed = false;
        var declarators = ImmutableArray.CreateBuilder<BoundVariableDeclarator>();

        foreach (var declarator in node.Declarators)
        {
            if (RewritePropagatingInitializer(declarator.Initializer) is { } lowering)
            {
                if (declarators.Count > 0)
                {
                    statements.Add(new BoundLocalDeclarationStatement(declarators.ToImmutable(), node.IsUsing));
                    declarators.Clear();
                }

                statements.AddRange(lowering.Statements);
                statements.Add(new BoundLocalDeclarationStatement(
                    ImmutableArray.Create(new BoundVariableDeclarator(declarator.Local, lowering.SuccessExpression)),
                    node.IsUsing));
                changed = true;
                continue;
            }

            var initializer = VisitExpression(declarator.Initializer) ?? declarator.Initializer;
            if (!ReferenceEquals(initializer, declarator.Initializer))
                changed = true;

            declarators.Add(ReferenceEquals(initializer, declarator.Initializer)
                ? declarator
                : new BoundVariableDeclarator(declarator.Local, initializer));
        }

        if (!changed)
            return false;

        if (declarators.Count > 0)
            statements.Add(new BoundLocalDeclarationStatement(declarators.ToImmutable(), node.IsUsing));

        return true;
    }

    // Keep early returns at statement boundaries, rather than inside an expression
    // evaluated with preceding operands on the evaluation stack.
    private PropagateLowering? RewritePropagatingInitializer(BoundExpression? expression)
    {
        if (expression is BoundPropagateExpression propagate)
            return RewritePropagateExpression(propagate);

        if (expression is BoundConversionExpression conversion && RewritePropagatingInitializer(conversion.Expression) is { } converted)
            return new PropagateLowering(converted.Statements, new BoundConversionExpression(
                converted.SuccessExpression, conversion.Type, conversion.Conversion, conversion.IsNullableSuppression));

        if (expression is BoundIsPatternExpression pattern && RewritePropagatingInitializer(pattern.Expression) is { } matched)
            return new PropagateLowering(matched.Statements, pattern.Update(
                matched.SuccessExpression, pattern.Pattern, pattern.BooleanType, pattern.Reason));

        // Spill value arguments in source order before a residual can return.
        // Address-taking receivers and ref arguments need location-preserving lowering.
        if (expression is BoundInvocationExpression call && !call.IsConditionallyOmitted && !call.RequiresReceiverAddress &&
            call.ExtensionReceiver is null && (call.Receiver is null || call.Receiver.Type.IsReferenceType) &&
            call.Method.Parameters.All(parameter => parameter.RefKind == RefKind.None))
        {
            var arguments = call.Arguments.ToArray();
            var receiver = RewritePropagatingInitializer(call.Receiver);
            var lowered = arguments.Select(RewritePropagatingInitializer).ToArray();
            if (receiver is not null || lowered.Any(item => item is not null))
            {
                var prefix = new List<BoundStatement>();
                BoundExpression Spill(BoundExpression original, PropagateLowering? item)
                {
                    if (item is not null) prefix.AddRange(item.Statements);
                    var value = item?.SuccessExpression ?? VisitExpression(original)!;
                    var temporary = CreateTempLocal("propagateArgument", value.Type, isMutable: false);
                    prefix.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(temporary, value)]));
                    return new BoundLocalAccess(temporary);
                }
                var spilledReceiver = call.Receiver is null ? null : Spill(call.Receiver, receiver);
                var spilledArguments = arguments.Select((argument, index) => Spill(argument, lowered[index])).ToArray();
                return new PropagateLowering(prefix, call.Update(call.Method, spilledArguments, spilledReceiver, null, false, call.IsConditionallyOmitted));
            }
        }

        if (expression is BoundBlockExpression block && block.LocalsToDispose.IsEmpty)
        {
            var items = block.Statements.ToArray();
            if (items.LastOrDefault() is BoundExpressionStatement last
                && !items.OfType<BoundLocalDeclarationStatement>().Any(declaration => declaration.IsUsing)
                && RewritePropagatingInitializer(last.Expression) is { } tail)
            {
                var prefix = (BoundBlockStatement)VisitBlockStatement(
                    new BoundBlockStatement(items.Take(items.Length - 1)))!;
                var expanded = prefix.Statements.ToList();
                expanded.AddRange(tail.Statements);
                return new PropagateLowering(expanded, tail.SuccessExpression);
            }
            return null;
        }

        if (expression is BoundIfExpression { ElseBranch: not null } conditional)
        {
            var then = RewritePropagatingInitializer(conditional.ThenBranch);
            var otherwise = RewritePropagatingInitializer(conditional.ElseBranch);
            if (then is null && otherwise is null)
                return null;

            var result = CreateTempLocal("propagateConditional", conditional.Type, isMutable: true);
            BoundBlockStatement Branch(BoundExpression original, PropagateLowering? lowering)
            {
                var branch = lowering?.Statements ?? new List<BoundStatement>();
                var value = lowering?.SuccessExpression ?? VisitExpression(original)!;
                branch.Add(new BoundAssignmentStatement(new BoundLocalAssignmentExpression(
                    result, new BoundLocalAccess(result),
                    ApplyConversionIfNeeded(value, conditional.Type, GetCompilation()),
                    GetCompilation().UnitTypeSymbol)));
                return new BoundBlockStatement(branch);
            }

            // Keep each residual return inside its selected branch, with no live
            // surrounding expression operands on the evaluation stack.
            return new PropagateLowering(new List<BoundStatement>
            {
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(result, null)]),
                new BoundIfStatement(VisitExpression(conditional.Condition)!,
                    Branch(conditional.ThenBranch, then), Branch(conditional.ElseBranch, otherwise))
            }, new BoundLocalAccess(result));
        }

        if (expression is not BoundBinaryExpression binary)
            return null;

        var left = RewritePropagatingInitializer(binary.Left);
        var right = RewritePropagatingInitializer(binary.Right);
        if (left is null && right is null)
            return null;

        var statements = left?.Statements ?? new List<BoundStatement>();
        var leftValue = left?.SuccessExpression ?? VisitExpression(binary.Left)!;
        if (binary.Operator.OperatorKind is BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr)
        {
            var result = CreateTempLocal("propagateCondition", binary.Type, isMutable: true);
            statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(result, leftValue)]));
            var rightStatements = right?.Statements ?? new List<BoundStatement>();
            rightStatements.Add(new BoundAssignmentStatement(new BoundLocalAssignmentExpression(
                result, new BoundLocalAccess(result), right?.SuccessExpression ?? VisitExpression(binary.Right)!,
                GetCompilation().UnitTypeSymbol)));
            var selected = new BoundBlockStatement(rightStatements);
            var empty = new BoundBlockStatement([]);
            var isAnd = binary.Operator.OperatorKind == BinaryOperatorKind.LogicalAnd;
            statements.Add(new BoundIfStatement(new BoundLocalAccess(result),
                isAnd ? selected : empty, isAnd ? empty : selected));
            return new PropagateLowering(statements, new BoundLocalAccess(result));
        }

        var leftLocal = CreateTempLocal("propagateLeft", leftValue.Type, isMutable: false);
        // Even a local read must precede the right operand: that operand can mutate it.
        statements.Add(new BoundLocalDeclarationStatement(new[]
        {
            new BoundVariableDeclarator(leftLocal, leftValue)
        }));
        if (right is not null)
            statements.AddRange(right.Statements);

        return new PropagateLowering(statements, binary.Update(
            new BoundLocalAccess(leftLocal), binary.Operator,
            right?.SuccessExpression ?? VisitExpression(binary.Right)!));
    }

    private bool TryRewritePropagateExpressionStatement(BoundExpressionStatement node, out List<BoundStatement> statements)
    {
        statements = new List<BoundStatement>();

        if (node.Expression is not BoundPropagateExpression propagate)
        {
            if (RewritePropagatingInitializer(node.Expression) is { } nested)
            {
                statements.AddRange(nested.Statements);
                statements.Add(new BoundExpressionStatement(nested.SuccessExpression));
                return true;
            }
            var expression = VisitExpression(node.Expression) ?? node.Expression;
            if (ReferenceEquals(expression, node.Expression))
                return false;

            statements.Add(new BoundExpressionStatement(expression));
            return true;
        }

        var lowering = RewritePropagateExpression(propagate);
        if (lowering is null)
            return false;

        statements.AddRange(lowering.Statements);
        // A target Void payload has a logical value, but an unused propagation result
        // must not load storage when codegen treats its expression type as no-result.
        if (GetCompilation().Options.RuntimePropagationContract is null
            || lowering.SuccessExpression.Type?.SpecialType != SpecialType.System_Void)
            statements.Add(new BoundExpressionStatement(lowering.SuccessExpression));
        return true;
    }

    private PropagateLowering? RewritePropagateExpression(BoundPropagateExpression propagate)
    {
        var compilation = GetCompilation();
        return new PropagationRewriter(this, this, compilation.GetSpecialType(SpecialType.System_Unit),
            compilation.GetSpecialType(SpecialType.System_Exception), compilation.Options.RuntimePropagationContract is null)
            .Rewrite(propagate);
    }

    LocalSymbol PropagationServices.CreateLocal(string name, TypeSymbol type, bool isMutable)
        => CreateTempLocal(name, type, isMutable);

    Conversion PropagationServices.Classify(TypeSymbol source, TypeSymbol target, bool includeUserDefined)
        => GetCompilation().ClassifyConversion(source, target, includeUserDefined);

    BoundExpression PropagationServices.ConvertIfNeeded(BoundExpression expression, TypeSymbol target)
        => ApplyConversionIfNeeded(expression, target, GetCompilation());
}
