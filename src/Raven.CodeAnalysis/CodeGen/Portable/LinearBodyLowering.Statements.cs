using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering
{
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
                if (declaration.IsUsing) return Reject("using local", Syntax(statement));
                foreach (var variable in declaration.Declarators)
                {
                    if (variable.Initializer is null && capabilities?.AllowsManagedReferences != true || variable.FixedAddressInitializer is not null || variable.FixedPinnedLocal is not null)
                        return Reject("only initialized value locals", Syntax(variable));
                    EmissionType localType;
                    if (locals.TryCompositionLocal(source, variable.Initializer, capabilities, out var compositionLocal) &&
                        CallableSignature.SameStorageType(variable.Local.Type, compositionLocal.Composition!))
                        localType = compositionLocal;
                    else if (EmissionPrimitiveTypes.TryGetValueType(variable.Local.Type, out var primitive))
                    {
                        if (capabilities is not null && !capabilities.Allows(primitive)) return Reject("target does not support local type " + primitive, Syntax(variable));
                        localType = new(Primitive: primitive);
                    }
                    else if (variable.Local.Type is TupleTypeSymbol)
                    {
                        if (!TryType(variable.Local.Type, false, out localType) || capabilities?.Allows(localType) != true)
                            return Reject("target does not support tuple locals", Syntax(variable));
                    }
                    else if (variable.Local.Type is (StructuralUnionTypeSymbol or IntersectionTypeSymbol) &&
                        TryType(variable.Local.Type, false, out var structuralLocal) && capabilities?.Allows(structuralLocal) == true)
                        localType = structuralLocal;
                    else if (variable.Local.Type is UnitTypeSymbol { RuntimeRepresentation: not null } &&
                        TryType(variable.Local.Type, false, out var unitType) && capabilities?.Allows(unitType) == true)
                        localType = unitType;
                    else if (variable.Local.Type is NamedTypeSymbol { TypeKind: TypeKind.Delegate } &&
                        TryType(variable.Local.Type, false, out var callableType) && capabilities?.Allows(callableType) == true)
                        localType = callableType;
                    else if (variable.Local.Type is NamedTypeSymbol externalValue && capabilities?.AllowsExternalValueSignatures == true &&
                        CallableSignature.IsExternalValue(externalValue, capabilities?.AllowsNestedExternalTypes == true, capabilities?.AllowsInternalExternalSymbols == true) && TryType(externalValue, false, out var importedValueType) && capabilities.Allows(importedValueType))
                        localType = importedValueType;
                    else if (variable.Local.Type.GetNonNullableType() is NamedTypeSymbol external && capabilities?.AllowsExternalReferenceSignatures == true &&
                        CallableSignature.IsExternalReference(external, capabilities?.AllowsNestedExternalTypes == true, capabilities?.AllowsInternalExternalSymbols == true) && TryType(external, false, out var externalType) && capabilities.Allows(externalType))
                        localType = externalType;
                    else if (variable.Local.Type.GetNonNullableType() is NamedTypeSymbol nominal && (!variable.Local.Type.IsNullable || nominal.IsReferenceType) && SourceTypePlan.TryCreate(nominal, out var typePlan, capabilities) && !typePlan!.IsStatic && capabilities?.AllowsRootClassLocals == true)
                        localType = new(Nominal: nominal);
                    else if (variable.Local.Type.GetNonNullableType() is NamedTypeSymbol { TypeKind: TypeKind.Interface } &&
                        TryType(variable.Local.Type, false, out var contractType) && capabilities?.Allows(contractType) == true)
                        localType = contractType;
                    else if ((variable.Local.Type.GetNonNullableType() is ArrayTypeSymbol || variable.Local.Type is (TypeParameterSymbol or PointerTypeSymbol or AddressTypeSymbol or FunctionReturnTypeSymbol)) && TryType(variable.Local.Type, false, out var arrayType) && capabilities?.Allows(arrayType) == true)
                        localType = arrayType;
                    else return Reject("target does not support local type " + variable.Local.Type.Name, Syntax(variable));
                    if (variable.Initializer is not null && !LowerValue(variable.Initializer, variable.Local.Type, atStatementBoundary)) return false;
                    var slot = locals.Reserve(localType);
                    locals.Bind(variable.Local, slot);
                    if (variable.Initializer is not null) Add(LinearInstructionKind.StoreLocal, Syntax(variable), slot);
                }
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
            if (memberAssignment is BoundIndexerAssignmentExpression indexerAssignment)
            {
                var access = indexerAssignment.Left;
                if (access.Indexer.SetMethod is not { } setter || !LowerIndexerReceiverAndArguments(access, setter, true) || !LowerValue(indexerAssignment.Right, access.Indexer.Type))
                    return Reject("unsupported indexed property assignment", Syntax(statement));
                Add(setter.IsStatic ? LinearInstructionKind.Call : LinearBodyMembers.InstanceCallKind(setter, access.Receiver), Syntax(statement), method: setter);
                continue;
            }
            if (memberAssignment is BoundArrayAssignmentExpression arrayAssignment)
            {
                if (!ArrayReceiverAndIndex(arrayAssignment.Left, out var arrayStorage)) return false;
                var storeSyntax = Syntax(statement);
                if (atStatementBoundary)
                {
                    // Empty the stack before a possible early exit in the value.
                    if (!TryType(model.Compilation.GetSpecialType(SpecialType.System_Int32), false, out var indexStorage))
                        return Reject("unsupported array assignment storage", storeSyntax);
                    var indexSlot = LinearOperands.Store(instructions, locals, indexStorage, storeSyntax);
                    var arraySlot = LinearOperands.Store(instructions, locals, arrayStorage, storeSyntax);
                    if (!SpillOperand(arrayAssignment.Right, arrayAssignment.Left.ElementType, out var valueSlot)) return false;
                    LinearOperands.ReloadArrayStore(instructions, storeSyntax, arraySlot, indexSlot, valueSlot);
                }
                else if (!LowerValue(arrayAssignment.Right, arrayAssignment.Left.ElementType)) return false;
                instructions.Add(new(LinearInstructionKind.StoreElement, storeSyntax, Type: arrayAssignment.Left.ElementType));
                continue;
            }
            // An owned auto-property has no setter behavior to preserve. Initialize
            // its backing field directly while a value receiver is under construction;
            // calling a method here would escape the uninitialized receiver.
            if (source.MethodKind == MethodKind.Constructor && source.ContainingType?.IsValueType == true &&
                memberAssignment is BoundPropertyAssignmentExpression
                {
                    Property: SourcePropertySymbol { IsAutoProperty: true, BackingField: { } backingField },
                    Receiver: null or BoundSelfExpression
                } initializer &&
                SymbolEqualityComparer.Default.Equals(backingField.ContainingType, source.ContainingType))
                memberAssignment = new BoundFieldAssignmentExpression(initializer.Receiver, backingField,
                    initializer.Right, model.Compilation.GetSpecialType(SpecialType.System_Unit));
            if (memberAssignment is BoundFieldAssignmentExpression fieldAssignment)
            {
                if (fieldAssignment.Receiver?.Type is TupleTypeSymbol && capabilities?.Allows(LinearInstructionKind.NewTuple) == true)
                {
                    if (!LowerTupleAssignment(fieldAssignment, atStatementBoundary)) return false;
                    continue;
                }
                var owner = fieldAssignment.Field.ContainingType!;
                if (!memberAccess.SupportsField(fieldAssignment.Field))
                    return Reject("unsupported instance field assignment", Syntax(statement));
                if (fieldAssignment.Field.IsStatic)
                {
                    if (!LowerValue(fieldAssignment.Right, fieldAssignment.Field.Type, atStatementBoundary)) return false;
                }
                else if (owner.IsReferenceType)
                {
                    // Async dispatch can resume inside the RHS. Reload the generated
                    // self receiver afterwards instead of relying on a pre-await local.
                    // Ordinary receivers must still be evaluated before the value.
                    var reloadSelf = owner.OriginalDefinition is SynthesizedAsyncStateMachineTypeSymbol &&
                        fieldAssignment.Receiver is null or BoundSelfExpression;
                    if (!TryType(owner, false, out var receiverType) ||
                        !TryType(fieldAssignment.Field.Type, false, out var valueType))
                        return Reject("unsupported field assignment storage", Syntax(statement));
                    var receiverSlot = -1;
                    if (!reloadSelf)
                    {
                        if (!Receiver(fieldAssignment.Receiver, owner, Syntax(statement))) return false;
                        receiverSlot = locals.Reserve(receiverType);
                        Add(LinearInstructionKind.StoreLocal, Syntax(statement), receiverSlot);
                    }
                    if (!LowerValue(fieldAssignment.Right, fieldAssignment.Field.Type, atStatementBoundary)) return false;
                    var valueSlot = locals.Reserve(valueType);
                    Add(LinearInstructionKind.StoreLocal, Syntax(statement), valueSlot);
                    if (reloadSelf)
                    {
                        if (!Receiver(fieldAssignment.Receiver, owner, Syntax(statement))) return false;
                    }
                    else Add(LinearInstructionKind.LoadLocal, Syntax(statement), receiverSlot);
                    Add(LinearInstructionKind.LoadLocal, Syntax(statement), valueSlot);
                }
                else if (!Receiver(fieldAssignment.Receiver, owner, Syntax(statement)) ||
                    !LowerValue(fieldAssignment.Right, fieldAssignment.Field.Type)) return false;
                instructions.Add(new(LinearInstructionKind.StoreField, Syntax(statement), Field: fieldAssignment.Field));
                continue;
            }
            if (memberAssignment is BoundPropertyAssignmentExpression propertyAssignment)
            {
                if (propertyAssignment.Property.SetMethod is not { } setter || !memberAccess.SupportsPropertyCall(setter) ||
                    !PropertyReceiver(propertyAssignment.Receiver, setter, Syntax(statement)) || !LowerValue(propertyAssignment.Right, propertyAssignment.Property.Type))
                    return Reject("unsupported property assignment", Syntax(statement));
                Add(setter.IsStatic ? LinearInstructionKind.Call : LinearBodyMembers.InstanceCallKind(setter, propertyAssignment.Receiver), Syntax(statement), method: setter);
                continue;
            }
            var referenceAssignment = statement switch
            {
                BoundAssignmentStatement { Expression: BoundByRefAssignmentExpression write } => write,
                BoundExpressionStatement { Expression: BoundByRefAssignmentExpression write } => write,
                _ => null
            };
            if (referenceAssignment is not null)
            {
                if (!LowerIndirectAddress(referenceAssignment.Reference) || !LowerValue(referenceAssignment.Right)) return false;
                instructions.Add(new(LinearInstructionKind.StoreIndirect, Syntax(statement), Type: referenceAssignment.ElementType));
                continue;
            }
            var assignment = statement switch
            {
                BoundAssignmentStatement { Expression: BoundLocalAssignmentExpression localAssignment } => localAssignment,
                BoundExpressionStatement { Expression: BoundLocalAssignmentExpression localAssignment } => localAssignment,
                _ => null
            };
            if (assignment is not null)
            {
                if (!locals.TryGetSlot(assignment.Local, out var slot)) return Reject("undeclared local", Syntax(statement));
                if (!LowerValue(assignment.Right, assignment.Local.Type, atStatementBoundary)) return false;
                Add(LinearInstructionKind.StoreLocal, Syntax(assignment), slot);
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
