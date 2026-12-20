using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering : LinearLocalEmitter, LinearAssignmentEmitter
{
    bool LinearAssignmentEmitter.AssignedValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary) =>
        LowerValue(expression, expected, atStatementBoundary);

    bool LinearAssignmentEmitter.AssignmentReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax) =>
        Receiver(receiver, owner, syntax);

    bool LinearAssignmentEmitter.AssignmentPropertyReceiver(BoundExpression? receiver, MethodSymbol setter, SyntaxNode syntax) =>
        PropertyReceiver(receiver, setter, syntax);

    bool LinearAssignmentEmitter.AssignmentIndexer(BoundIndexerAccessExpression access, MethodSymbol setter) =>
        LowerIndexerReceiverAndArguments(access, setter, true);

    bool LinearAssignmentEmitter.AssignmentAddress(BoundExpression reference) =>
        LowerIndirectAddress(reference);

    SyntaxNode LinearAssignmentEmitter.AssignmentSyntax(BoundNode node) =>
        Syntax(node);

    bool LinearAssignmentEmitter.RejectAssignment(string detail, SyntaxNode syntax) =>
        Reject(detail, syntax);

    SyntaxNode LinearLocalEmitter.LocalSyntax(BoundNode node) => Syntax(node);

    bool LinearLocalEmitter.LocalInitializer(BoundExpression expression, TypeSymbol expected, bool atStatementBoundary) =>
        LowerValue(expression, expected, atStatementBoundary);

    bool LinearLocalEmitter.RejectLocal(string detail, SyntaxNode syntax) => Reject(detail, syntax);

    private bool LowerStatements(BoundStatement body, bool atStatementBoundary = true)
    {
        foreach (var statement in LinearBodyStatements.Flatten(body))
        {
            if (statement is BoundForStatement loop && capabilities?.AllowsReferenceEnumeration == true &&
                Lowerer.TryLowerPortableEnumeration(source, loop, out var enumerated))
            {
                if (!LowerStatements(enumerated!, atStatementBoundary)) return false;
                continue;
            }
            if (statement is BoundExpressionStatement { Expression: BoundBlockExpression discardedBlock })
            {
                if (!discardedBlock.LocalsToDispose.IsEmpty) return Reject("scope disposal", Syntax(discardedBlock));
                foreach (var child in discardedBlock.Statements)
                    if (!LowerStatements(child, atStatementBoundary)) return false;
                continue;
            }
            if (statement is BoundExpressionStatement { Expression: BoundUnitExpression }) continue;
            if (statement is BoundThrowStatement { CompilerFailure: { } message })
            {
                Add(LinearInstructionKind.CompilerFailure, Syntax(statement), text: message);
                continue;
            }
            if (statement is BoundIfStatement conditionalIf)
            {
                var otherwise = instructions.DefineLabel();
                var end = instructions.DefineLabel();
                if (!LowerBranch(conditionalIf.Condition, otherwise, false, Syntax(statement), atStatementBoundary)) return false;
                if (!LowerStatements(conditionalIf.ThenNode, atStatementBoundary)) return false;
                if (instructions.LastKind is not (LinearInstructionKind.Return or LinearInstructionKind.Branch or LinearInstructionKind.CompilerFailure))
                    Add(LinearInstructionKind.Branch, Syntax(statement), end);
                Add(LinearInstructionKind.Label, Syntax(statement), otherwise);
                if (conditionalIf.ElseNode is { } alternative && !LowerStatements(alternative, atStatementBoundary)) return false;
                Add(LinearInstructionKind.Label, Syntax(statement), end);
                continue;
            }
            if (statement is BoundLabeledStatement label)
            {
                Add(LinearInstructionKind.Label, Syntax(statement), instructions.Label(label.Label));
                continue;
            }
            if (statement is BoundGotoStatement jump)
            {
                Add(LinearInstructionKind.Branch, Syntax(statement), instructions.Label(jump.Target));
                continue;
            }
            if (statement is BoundConditionalGotoStatement conditional)
            {
                if (!LowerBranch(conditional.Condition, instructions.Label(conditional.Target), conditional.JumpIfTrue, Syntax(statement), atStatementBoundary)) return false;
                continue;
            }
            if (statement is BoundLocalDeclarationStatement declaration)
            {
                if (!declarations.Lower(ref this, declaration, atStatementBoundary)) return false;
                continue;
            }
            var memberAssignment = statement switch
            {
                BoundAssignmentStatement { Expression: var expression } => expression,
                BoundExpressionStatement { Expression: BoundAssignmentExpression expression } => expression,
                _ => null
            };
            if (memberAssignment is BoundPatternAssignmentExpression { Pattern: BoundDiscardPattern } discard)
            {
                if (discard.Right is BoundUnitExpression) continue;
                // A discard consumes no earlier operand. Preserve the enclosing
                // statement boundary so a lowered await may suspend here, while
                // discards nested inside a value expression retain its restrictions.
                if (!LowerValue(discard.Right, atStatementBoundary: atStatementBoundary, materializeUnit: false)) return false;
                if (discard.Right is BoundInvocationExpression discardedCall)
                {
                    if (ReturnsValue(discardedCall.Method)) Add(LinearInstructionKind.Pop, Syntax(statement));
                }
                else if (TryType(discard.Right.Type, false, out _))
                    Add(LinearInstructionKind.Pop, Syntax(statement));
                else return Reject("unsupported discarded result", Syntax(statement));
                continue;
            }
            if (memberAssignment is BoundPatternAssignmentExpression { Pattern: BoundDeclarationPattern assignedDeclaration } patternAssignment &&
                CallableSignature.SameStorageType(patternAssignment.Right.Type, assignedDeclaration.DeclaredType))
            {
                if (!LowerValue(patternAssignment.Right, assignedDeclaration.DeclaredType, atStatementBoundary) ||
                    !PatternDesignator(assignedDeclaration.Designator, assignedDeclaration.DeclaredType, Syntax(statement))) return false;
                continue;
            }
            if (memberAssignment is BoundPatternAssignmentExpression { Pattern: BoundDeconstructPattern deconstruction } deconstructAssignment)
            {
                var method = deconstruction.DeconstructMethod;
                var syntax = Syntax(statement);
                BoundExpression receiver = deconstructAssignment.Right;
                if (!CallableSignature.SameStorageType(receiver.Type, deconstruction.ReceiverType))
                {
                    var conversion = model.Compilation.ClassifyConversion(receiver.Type, deconstruction.ReceiverType, includeUserDefined: false);
                    if (!conversion.IsImplicit || !conversion.IsReference)
                        return Reject("unsupported deconstruction receiver", syntax);
                    receiver = new BoundConversionExpression(receiver, deconstruction.ReceiverType, conversion);
                }
                if (!LowerValue(receiver)) return false;
                if (patterns.Bindings.Deconstruct(deconstruction, memberAccess, syntax, out var firstOutput) is { } error)
                    return Reject(error, syntax);
                for (var index = 0; index < deconstruction.Arguments.Length; index++)
                {
                    if (deconstruction.Arguments[index] is BoundDiscardPattern) continue;
                    if (deconstruction.Arguments[index] is not BoundDeclarationPattern binding ||
                        !CallableSignature.SameStorageType(method.Parameters[index].Type, binding.DeclaredType))
                        return Reject("only simple bindings in deconstruction assignments", syntax);
                    Add(LinearInstructionKind.LoadLocal, syntax, firstOutput + index);
                    if (!PatternDesignator(binding.Designator, binding.DeclaredType, syntax)) return false;
                }
                continue;
            }
            switch (memberAssignment)
            {
                case BoundIndexerAssignmentExpression indexed:
                    if (!assignments.Indexer(ref this, indexed, Syntax(statement))) return false;
                    continue;
                case BoundArrayAssignmentExpression array:
                    if (!arrays.Store(ref this, array, Syntax(array.Left), Syntax(statement), atStatementBoundary)) return false;
                    continue;
                case BoundFieldAssignmentExpression tuple when tuple.Receiver?.Type is TupleTypeSymbol &&
                    capabilities?.Allows(LinearInstructionKind.NewTuple) == true:
                    if (!LowerTupleAssignment(tuple, atStatementBoundary)) return false;
                    continue;
                case BoundFieldAssignmentExpression field:
                    if (!assignments.Field(ref this, field.Receiver, field.Field, field.Right, Syntax(statement), atStatementBoundary)) return false;
                    continue;
                case BoundPropertyAssignmentExpression property:
                    if (!assignments.Property(ref this, property, Syntax(statement), atStatementBoundary)) return false;
                    continue;
                case BoundByRefAssignmentExpression indirect:
                    if (!assignments.Indirect(ref this, indirect, Syntax(statement))) return false;
                    continue;
                case BoundLocalAssignmentExpression local:
                    if (!assignments.Local(ref this, local, statement, atStatementBoundary)) return false;
                    continue;
            }
            if (statement is BoundExpressionStatement { Expression: BoundInvocationExpression call })
            {
                if (permitsConsoleWrite(call) && call.Arguments.ToArray() is [var text])
                {
                    if (!LowerValue(text)) return false;
                    Add(LinearInstructionKind.ConsoleWrite, Syntax(call), method: call.Method);
                    continue;
                }
                if (!LowerValue(call, atStatementBoundary: atStatementBoundary, materializeUnit: false)) return false;
                if (ReturnsValue(call.Method)) Add(LinearInstructionKind.Pop, Syntax(statement));
                // CLI void signatures cannot express a terminal call. Preserve the
                // call and guard its impossible return only at an empty-stack boundary.
                // Inside an expression the explicit runtime failure contract owns
                // termination; a bare fail cannot retain pending caller operands.
                if (atStatementBoundary && BoundNodeFacts.IsTerminalRuntimeFault(call.Method))
                    Add(LinearInstructionKind.CompilerFailure, Syntax(statement),
                        text: "A terminal runtime failure unexpectedly returned.");
                continue;
            }
            if (statement is BoundExpressionStatement { Expression: var discarded } &&
                TryType(discarded.Type, false, out var discardedType) && discardedType.Primitive != EmissionPrimitiveType.NoResult)
            {
                if (!LowerValue(discarded, atStatementBoundary: atStatementBoundary)) return false;
                Add(LinearInstructionKind.Pop, Syntax(statement));
                continue;
            }
            if (statement is BoundReturnStatement { Expression: null or BoundUnitExpression } && !ReturnsValue(source))
            {
                Add(LinearInstructionKind.Return, Syntax(statement));
                continue;
            }
            if (statement is not BoundReturnStatement { Expression: { } value })
                return Reject("unsupported lowered statement " + statement.GetType().Name +
                    (statement is BoundExpressionStatement unsupported ? " (" + unsupported.Expression.GetType().Name +
                        (unsupported.Expression is BoundRequiredResultExpression required ? "/" + required.Operand.GetType().Name : unsupported.Expression is BoundConversionExpression converted ? "/" + converted.Expression.GetType().Name + " " + converted.Expression.Type.ToDisplayString() + " -> " + converted.Type.ToDisplayString() : "") + ") in " + source.Name : statement is BoundAssignmentStatement assigned ? " (" + assigned.Expression.GetType().Name + (assigned.Expression is BoundPatternAssignmentExpression pattern ? "/" + pattern.Pattern.GetType().Name + " " + pattern.Right.Type.ToDisplayString() + " -> " + pattern.Pattern.Type.ToDisplayString() : "") + ")" : ""), Syntax(statement));
            if (!LowerValue(value, source.ReturnType, atStatementBoundary, materializeUnit: ReturnsValue(source))) return false;
            Add(LinearInstructionKind.Return, Syntax(statement));
        }
        return true;
    }
}
