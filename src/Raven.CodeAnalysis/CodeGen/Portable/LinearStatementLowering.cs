using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearStatementLowering(MethodSymbol source, LinearBodyTypes types,
    LinearBodyBuilder builder, LinearLocalDeclarations declarations, LinearAssignments assignments, LinearPatternAssignments patterns)
{
    internal bool Lower<T>(ref T emitter, BoundStatement body, bool boundary) where T : LinearStatementEmitter
    {
        foreach (var statement in LinearBodyStatements.Flatten(body))
            if (!LowerOne(ref emitter, statement, boundary)) return false;
        return true;
    }

    private bool LowerOne<T>(ref T emitter, BoundStatement statement, bool boundary) where T : LinearStatementEmitter
    {
        switch (statement)
        {
            case BoundFunctionStatement { Method: SourceMethodSymbol { IsStatic: true, IsAsync: false, IsExtern: false } method }
                when types.Capabilities?.Allows(EmissionDeclarationKind.StaticLocalFunction) == true &&
                    BlockLookup.IsStaticLocal(method) && !method.HasCaptures:
                builder.DeclareLocalFunction(method);
                return true;
            case BoundForStatement iteration when types.Capabilities?.AllowsReferenceEnumeration == true:
                if (Lowerer.TryLowerPortableEnumeration(source, iteration, out var enumerated) && enumerated is not null)
                    return Lower(ref emitter, enumerated, boundary);
                break;
            case BoundExpressionStatement { Expression: BoundBlockExpression block }:
                if (!block.LocalsToDispose.IsEmpty)
                    return emitter.RejectStatement("scope disposal", emitter.StatementSyntax(block));
                foreach (var child in block.Statements)
                    if (!Lower(ref emitter, child, boundary)) return false;
                return true;
            case BoundExpressionStatement { Expression: BoundUnitExpression }:
                return true;
            case BoundThrowStatement { CompilerFailure: { } message }:
                builder.Emit(LinearInstructionKind.CompilerFailure, emitter.StatementSyntax(statement), text: message);
                return true;
            case BoundIfStatement conditional:
                return Conditional(ref emitter, conditional, boundary);
            case BoundLabeledStatement label:
                builder.Emit(LinearInstructionKind.Label, emitter.StatementSyntax(statement), builder.Label(label.Label));
                return true;
            case BoundGotoStatement jump:
                builder.Emit(LinearInstructionKind.Branch, emitter.StatementSyntax(statement), builder.Label(jump.Target));
                return true;
            case BoundConditionalGotoStatement branch:
                return emitter.StatementBranch(branch.Condition, builder.Label(branch.Target), branch.JumpIfTrue, emitter.StatementSyntax(statement), boundary);
            case BoundLocalDeclarationStatement declaration:
                return declarations.Lower(ref emitter, declaration, boundary);
            case BoundExpressionStatement { Expression: BoundInvocationExpression call }:
                return Call(ref emitter, call, statement, boundary);
            case BoundReturnStatement returned:
                var returnsValue = types.ReturnsValue(source);
                if (!returnsValue && returned.Expression is null or BoundUnitExpression)
                {
                    builder.Emit(LinearInstructionKind.Return, emitter.StatementSyntax(statement));
                    return true;
                }
                if (returned.Expression is { } value)
                {
                    if (!emitter.StatementValue(value, source.ReturnType, boundary, returnsValue)) return false;
                    builder.Emit(LinearInstructionKind.Return, emitter.StatementSyntax(statement));
                    return true;
                }
                break;
        }

        var assignment = statement switch
        {
            BoundAssignmentStatement assigned => assigned.Expression,
            BoundExpressionStatement { Expression: BoundAssignmentExpression expression } => expression,
            _ => null
        };
        switch (assignment)
        {
            case BoundPatternAssignmentExpression { Pattern: BoundDiscardPattern } discard:
                return patterns.Discard(ref emitter, discard.Right, emitter.StatementSyntax(statement), boundary);
            case BoundPatternAssignmentExpression { Pattern: BoundDeclarationPattern binding } declared
                when declared.Right.Type is { } input && CallableSignature.SameStorageType(input, binding.DeclaredType):
                return patterns.Declare(ref emitter, binding, declared.Right, emitter.StatementSyntax(statement), boundary);
            case BoundPatternAssignmentExpression { Pattern: BoundDeconstructPattern pattern } deconstruction:
                return patterns.Deconstruct(ref emitter, pattern, deconstruction.Right, emitter.StatementSyntax(statement), boundary);
            case BoundIndexerAssignmentExpression indexed:
                return assignments.Indexer(ref emitter, indexed, emitter.StatementSyntax(statement));
            case BoundArrayAssignmentExpression array:
                return emitter.StatementArray(array, emitter.StatementSyntax(statement), boundary);
            case BoundFieldAssignmentExpression tuple when tuple.Receiver?.Type is TupleTypeSymbol &&
                types.Capabilities?.Allows(LinearInstructionKind.NewTuple) == true:
                return emitter.StatementTuple(tuple, boundary);
            case BoundFieldAssignmentExpression member:
                return assignments.Field(ref emitter, member.Receiver, member.Field, member.Right, emitter.StatementSyntax(statement), boundary);
            case BoundPropertyAssignmentExpression property:
                return assignments.Property(ref emitter, property, emitter.StatementSyntax(statement), boundary);
            case BoundByRefAssignmentExpression indirect:
                return assignments.Indirect(ref emitter, indirect, emitter.StatementSyntax(statement), boundary);
            case BoundLocalAssignmentExpression local:
                return assignments.Local(ref emitter, local, statement, boundary);
        }
        if (statement is BoundExpressionStatement discarded && discarded.Expression.Type is { } discardedInput &&
            types.TryType(discardedInput, false, out var storage) && storage.Primitive != EmissionPrimitiveType.NoResult)
        {
            if (!emitter.StatementValue(discarded.Expression, null, boundary, true)) return false;
            builder.Emit(LinearInstructionKind.Pop, emitter.StatementSyntax(statement));
            return true;
        }
        return emitter.RejectStatement(Unsupported(statement), emitter.StatementSyntax(statement));
    }

    private bool Conditional<T>(ref T emitter, BoundIfStatement conditional, bool boundary) where T : LinearStatementEmitter
    {
        var syntax = emitter.StatementSyntax(conditional);
        var otherwise = builder.DefineLabel();
        var end = builder.DefineLabel();
        if (!emitter.StatementBranch(conditional.Condition, otherwise, false, syntax, boundary) ||
            !Lower(ref emitter, conditional.ThenNode, boundary)) return false;
        if (builder.LastKind is not (LinearInstructionKind.Return or LinearInstructionKind.Branch or LinearInstructionKind.CompilerFailure))
            builder.Emit(LinearInstructionKind.Branch, syntax, end);
        builder.Emit(LinearInstructionKind.Label, syntax, otherwise);
        if (conditional.ElseNode is { } alternative && !Lower(ref emitter, alternative, boundary)) return false;
        builder.Emit(LinearInstructionKind.Label, syntax, end);
        return true;
    }

    private bool Call<T>(ref T emitter, BoundInvocationExpression call, BoundStatement statement, bool boundary) where T : LinearStatementEmitter
    {
        if (emitter.PermitsConsoleWrite(call))
        {
            var arguments = LinearOperands.Indexed(call.Arguments);
            if (arguments.Count == 1)
            {
                if (!emitter.StatementValue(arguments[0], null, false, true)) return false;
                builder.Emit(LinearInstructionKind.ConsoleWrite, emitter.StatementSyntax(call), method: call.Method);
                return true;
            }
        }
        if (!emitter.StatementValue(call, null, boundary, false)) return false;
        if (types.ReturnsValue(call.Method))
            builder.Emit(LinearInstructionKind.Pop, emitter.StatementSyntax(statement));
        // Only an empty stack can guard a terminal call that unexpectedly returns.
        if (boundary && BoundNodeFacts.IsTerminalRuntimeFault(call.Method))
            builder.Emit(LinearInstructionKind.CompilerFailure, emitter.StatementSyntax(statement),
                text: "A terminal runtime failure unexpectedly returned.");
        return true;
    }

    private string Unsupported(BoundStatement statement)
    {
        var prefix = "unsupported lowered statement " + statement.GetType().Name;
        if (statement is BoundExpressionStatement discarded)
        {
            var expression = discarded.Expression;
            var detail = expression switch
            {
                BoundRequiredResultExpression required => "/" + required.Operand.GetType().Name,
                BoundConversionExpression converted => "/" + converted.Expression.GetType().Name + " " +
                    (converted.Expression.Type?.ToDisplayString() ?? "?") + " -> " + (converted.Type?.ToDisplayString() ?? "?"),
                _ => ""
            };
            return prefix + " (" + expression.GetType().Name + detail + ") in " + source.Name;
        }
        if (statement is BoundAssignmentStatement assigned)
        {
            var detail = assigned.Expression is BoundPatternAssignmentExpression pattern
                ? "/" + pattern.Pattern.GetType().Name + " " + (pattern.Right.Type?.ToDisplayString() ?? "?") +
                    " -> " + (pattern.Pattern.Type?.ToDisplayString() ?? "?")
                : "";
            return prefix + " (" + assigned.Expression.GetType().Name + detail + ")";
        }
        return prefix;
    }
}
