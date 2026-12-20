using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using OperatorKind = Raven.CodeAnalysis.BinaryOperatorKind;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering
{
    private bool LowerValue(BoundExpression expression, TypeSymbol? nullTarget = null, bool atStatementBoundary = false, bool materializeUnit = true)
    {
        if (capabilities?.AllowsDecimalValueContracts == true &&
            DecimalValueContracts.Rewrite(model.Compilation, expression) is { } rewrittenDecimal)
            return LowerValue(rewrittenDecimal, nullTarget, atStatementBoundary, materializeUnit);
        if (nullTarget is not null && LinearConstantPattern.IsNullLiteral(expression)) return LowerTypedNull(nullTarget, Syntax(expression));
        if (capabilities is not null && EmissionPrimitiveTypes.TryGetValueType(expression.Type, out var valueType) && !capabilities.Allows(valueType))
            return Reject("target does not support value type " + valueType, Syntax(expression));
        switch (expression)
        {
            case BoundCarrierConditionalAccessExpression access
                when capabilities?.AllowsCasePatterns == true &&
                    access.CarrierKind is BoundCarrierKind.Result or BoundCarrierKind.Optional &&
                    SymbolEqualityComparer.Default.Equals(access.Receiver.Type, access.ResultType) &&
                    SymbolEqualityComparer.Default.Equals(access.WhenPresent.Type, access.ResultType):
                // A chain that preserves its carrier can return the original failure
                // or absence unchanged. Evaluate the member and its arguments only
                // after the bound case test succeeds.
                var tryPresent = access.ResultTryGetValueForOkCaseMethod ?? access.OptionTryGetValueMethod;
                var getPayload = access.ReceiverResultOkValueGetter ?? access.OptionSomeValueGetter;
                if (tryPresent is not { Parameters: [{ RefKind: RefKind.Out } present] } ||
                    getPayload is null || !memberAccess.SupportsInstanceCall(tryPresent) || !memberAccess.SupportsInstanceCall(getPayload) ||
                    !TryType(access.ResultType, false, out var carrierType) || !capabilities.Allows(carrierType) ||
                    !TryType(present.Type, false, out var presentType) || !capabilities.Allows(presentType) ||
                    !TryType(access.PayloadType, false, out var payloadType) || !capabilities.Allows(payloadType))
                    return Reject("unsupported conditional carrier access", Syntax(access));
                if (!LowerValue(access.Receiver)) return false;
                var carrierSlot = locals.Reserve(carrierType);
                var presentSlot = locals.Reserve(presentType);
                var payloadSlot = locals.Reserve(payloadType);
                var carrierJoin = instructions.DefineLabel();
                Add(LinearInstructionKind.StoreLocal, Syntax(access), carrierSlot);
                Add(access.ResultType.IsValueType ? LinearInstructionKind.LocalAddress : LinearInstructionKind.LoadLocal, Syntax(access), carrierSlot);
                Add(LinearInstructionKind.LocalAddress, Syntax(access), presentSlot);
                Add(LinearBodyMembers.InstanceCallKind(tryPresent), Syntax(access), method: tryPresent);
                Add(LinearInstructionKind.BranchFalse, Syntax(access), carrierJoin);
                Add(present.Type.IsValueType ? LinearInstructionKind.LocalAddress : LinearInstructionKind.LoadLocal, Syntax(access), presentSlot);
                Add(LinearBodyMembers.InstanceCallKind(getPayload), Syntax(access), method: getPayload);
                Add(LinearInstructionKind.StoreLocal, Syntax(access), payloadSlot);
                locals.Bind(access.PayloadLocal, payloadSlot);
                if (!LowerValue(access.WhenPresent)) return false;
                locals.Unbind(access.PayloadLocal);
                Add(LinearInstructionKind.StoreLocal, Syntax(access), carrierSlot);
                Add(LinearInstructionKind.Label, Syntax(access), carrierJoin);
                Add(LinearInstructionKind.LoadLocal, Syntax(access), carrierSlot);
                return true;
            case BoundNullCoalesceExpression coalesce when coalesce.Left.Type.IsReferenceType &&
                capabilities?.Allows(LinearInstructionKind.ReferenceIsNull) == true &&
                TryType(coalesce.Type, false, out var coalesceType) && capabilities.Allows(coalesceType):
                // Keep the original operand on the non-null path; evaluate it once.
                // A return fallback is admitted only with no enclosing operands on the stack.
                if (coalesce.Right is BoundReturnExpression && !atStatementBoundary)
                    return Reject("coalescing return requires a statement boundary", Syntax(expression));
                var coalesceJoin = instructions.DefineLabel();
                if (!LowerValue(coalesce.Left)) return false;
                Add(LinearInstructionKind.Duplicate, Syntax(expression));
                Add(LinearInstructionKind.ReferenceIsNull, Syntax(expression));
                Add(LinearInstructionKind.BranchFalse, Syntax(expression), coalesceJoin);
                Add(LinearInstructionKind.Pop, Syntax(expression));
                if (coalesce.Right is BoundReturnExpression fallbackReturn)
                {
                    if (!LowerStatements(new BoundReturnStatement(fallbackReturn.Expression))) return false;
                }
                else if (!LowerValue(coalesce.Right, coalesce.Type)) return false;
                Add(LinearInstructionKind.Label, Syntax(expression), coalesceJoin);
                return true;
            case BoundUnitExpression { Type: UnitTypeSymbol { RuntimeRepresentation: { } representation } } when TryType(representation, false, out var unitType) &&
                unitType.Nominal is not null && capabilities?.Allows(unitType) == true &&
                capabilities.Allows(LinearInstructionKind.DefaultValue):
                instructions.Add(new(LinearInstructionKind.DefaultValue, Syntax(expression), Type: representation)); return true;
            case BoundDefaultValueExpression value when TryType(value.Type, false, out var defaultType) &&
                (capabilities is null || capabilities.Allows(defaultType)):
                instructions.Add(new(LinearInstructionKind.DefaultValue, Syntax(expression), Type: value.Type)); return true;
            case BoundIndexExpression indexValue when indexValue.Type is NamedTypeSymbol indexOwner:
                var indexFactory = indexOwner.GetMembers(indexValue.IsFromEnd ? "FromEnd" : "FromStart").OfType<MethodSymbol>()
                    .FirstOrDefault(m => m.IsStatic && m.Parameters is [{ Type.SpecialType: SpecialType.System_Int32 }] &&
                        SymbolEqualityComparer.Default.Equals(m.ReturnType, indexOwner));
                if (indexFactory is null) return Reject("missing System.Index factory", Syntax(expression));
                return LowerValue(new BoundInvocationExpression(indexFactory, [indexValue.Value], receiver: null, extensionReceiver: null));
            case BoundRangeExpression range when range.Type is NamedTypeSymbol rangeOwner:
                if (!range.IsUpperExclusive && range.Right is { } inclusiveEnd)
                {
                    if (capabilities?.Allows(LinearInstructionKind.CompilerFailure) != true ||
                        inclusiveEnd.Type is not NamedTypeSymbol indexType ||
                        indexType.GetMembers("Value").OfType<PropertySymbol>().FirstOrDefault(p =>
                            !p.IsStatic && p.Type.SpecialType == SpecialType.System_Int32 && p.GetMethod is not null) is not { } distance)
                        return Reject("inclusive System.Range endpoints require target-supported checked Index conversion", Syntax(expression));
                    // Construct the original Index first: negative distances must
                    // fault before translation. The saved Index also ensures the
                    // source end is evaluated exactly once, after the start.
                    var saved = new SourceLocalSymbol("<inclusiveEnd>", indexType, false, source,
                        source.ContainingType, source.ContainingNamespace, [Location.None], []);
                    var intType = model.Compilation.GetSpecialType(SpecialType.System_Int32);
                    BoundExpression Number(int value) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, intType);
                    BoundExpression ReadDistance() => new BoundMemberAccessExpression(new BoundLocalAccess(saved), distance);
                    if (!BoundBinaryOperator.TryLookup(model.Compilation, SyntaxKind.EqualsEqualsToken, intType, intType, out var equality) ||
                        !BoundBinaryOperator.TryLookup(model.Compilation, inclusiveEnd.IsFromEnd ? SyntaxKind.MinusToken : SyntaxKind.PlusToken,
                            intType, intType, out var arithmetic))
                        return Reject("missing checked Index conversion operators", Syntax(expression));
                    const string failureMessage = "Inclusive range endpoint has no representable exclusive boundary";
                    BoundStatement invalidEnd = new BoundThrowStatement(new BoundDefaultValueExpression(intType), compilerFailure: failureMessage);
                    if (model.Compilation.Options.RuntimeFailureContract is { } failureContract)
                    {
                        NamespaceSymbol? failureNamespace = model.Compilation.GlobalNamespace;
                        foreach (var part in failureContract.NamespaceName.Split('.'))
                            failureNamespace = failureNamespace?.GetMembers(part).OfType<NamespaceSymbol>().SingleOrDefault();
                        var members = failureNamespace?.GetMembers() ?? [];
                        var failMethod = members.OfType<MethodSymbol>().Concat(members.OfType<NamedTypeSymbol>()
                            .SelectMany(t => t.GetMembers().OfType<MethodSymbol>()))
                            .Where(failureContract.Matches).Distinct(SymbolEqualityComparer.Default).OfType<MethodSymbol>().SingleOrDefault();
                        if (failMethod is null) return Reject("inclusive Index conversion requires the configured runtime failure function", Syntax(expression));
                        // A call propagates terminal faults through the normal ABI,
                        // even when an enclosing expression has pending operands.
                        invalidEnd = new BoundExpressionStatement(new BoundInvocationExpression(failMethod,
                            [new BoundLiteralExpression(BoundLiteralExpressionKind.StringLiteral, failureMessage,
                                model.Compilation.GetSpecialType(SpecialType.System_String))], receiver: null, extensionReceiver: null));
                    }
                    var translated = new BoundBlockExpression([
                        new BoundLocalDeclarationStatement([new BoundVariableDeclarator(saved, inclusiveEnd)]),
                        new BoundIfStatement(new BoundBinaryExpression(ReadDistance(), equality, Number(inclusiveEnd.IsFromEnd ? 0 : int.MaxValue)),
                            invalidEnd),
                        new BoundExpressionStatement(new BoundBinaryExpression(ReadDistance(), arithmetic, Number(1)))
                    ], intType, []);
                    return LowerValue(new BoundRangeExpression(range.Left,
                        new BoundIndexExpression(translated, inclusiveEnd.IsFromEnd, indexType), range.Type));
                }
                if (range.Left is null && range.Right is null)
                {
                    var all = rangeOwner.GetMembers("All").OfType<PropertySymbol>().FirstOrDefault(p => p.IsStatic)?.GetMethod;
                    return all is not null && LowerValue(new BoundInvocationExpression(all, [], receiver: null, extensionReceiver: null));
                }
                if (range.Left is null || range.Right is null)
                {
                    var boundary = range.Left ?? range.Right!;
                    var factory = rangeOwner.GetMembers(range.Left is null ? "EndAt" : "StartAt").OfType<MethodSymbol>()
                        .FirstOrDefault(m => m.IsStatic && m.Parameters.Length == 1 && SymbolEqualityComparer.Default.Equals(m.Parameters[0].Type, boundary.Type));
                    return factory is not null && LowerValue(new BoundInvocationExpression(factory, [boundary], receiver: null, extensionReceiver: null));
                }
                var rangeConstructor = rangeOwner.Constructors.FirstOrDefault(c => !c.IsStatic && c.Parameters.Length == 2 &&
                    SymbolEqualityComparer.Default.Equals(c.Parameters[0].Type, range.Left.Type) &&
                    SymbolEqualityComparer.Default.Equals(c.Parameters[1].Type, range.Right.Type));
                return rangeConstructor is not null && LowerValue(new BoundObjectCreationExpression(rangeConstructor, [range.Left, range.Right]));
            case BoundIndexerAccessExpression indexer when indexer.Indexer.GetMethod is { } indexGetter:
                if (!LowerIndexerReceiverAndArguments(indexer, indexGetter, false)) return false;
                Add(indexGetter.IsStatic ? LinearInstructionKind.Call : LinearBodyMembers.InstanceCallKind(indexGetter, indexer.Receiver), Syntax(expression), method: indexGetter); return true;
            case BoundArrayCreationExpression arrayCreation when SupportedArray(arrayCreation.Type):
                if (!LowerValue(arrayCreation.Length)) return false;
                instructions.Add(new(LinearInstructionKind.NewArray, Syntax(expression), Type: arrayCreation.ArrayType.ElementType));
                return true;
            case BoundCollectionExpression collection when SupportedArray(collection.Type):
                return ArrayLiteral((ArrayTypeSymbol)collection.Type, collection.Elements, Syntax(expression));
            case BoundCollectionExpression { Type: NamedTypeSymbol { TypeArguments: [var itemType] } view } literal
                when capabilities?.AllowsSpanLiteral(view) == true:
                // Reuse ordinary array construction and the library's checked array-to-view conversion.
                var backingType = model.Compilation.CreateArrayTypeSymbol(itemType);
                var toView = model.Compilation.ClassifyConversion(backingType, view);
                if (!SupportedArray(backingType) || !toView.IsImplicit || !toView.IsUserDefined)
                    return Reject("span literal requires an implicit array conversion", Syntax(expression));
                var backing = new BoundCollectionExpression(backingType, literal.Elements);
                return LowerValue(new BoundConversionExpression(backing, view, toView));
            case BoundEmptyCollectionExpression { Type: NamedTypeSymbol emptyType } empty
                when capabilities?.AllowsSpanLiteral(emptyType) == true:
                return LowerValue(new BoundDefaultValueExpression(empty.Type));
            case BoundEmptyCollectionExpression empty when SupportedArray(empty.Type):
                return ArrayLiteral((ArrayTypeSymbol)empty.Type, [], Syntax(expression));
            case BoundArrayAccessExpression access:
                if (!ArrayReceiverAndIndex(access, out _)) return false;
                instructions.Add(new(LinearInstructionKind.LoadElement, Syntax(expression), Type: access.ElementType)); return true;
            case BoundMemberAccessExpression { Member: StructuralFunctionPropertySymbol functionProperty } functionAccess:
                var functionBinding = functionProperty.Binding;
                if (!TrySignature(functionBinding.CurrentGetter, out var functionCurrent) ||
                    !TrySignature(functionBinding.Resolver, out var functionResolver) ||
                    capabilities is not null && (!capabilities.Allows(functionCurrent) || !capabilities.Allows(functionResolver)))
                    return Reject("unsupported structural function inspection contract", Syntax(expression));
                Add(LinearInstructionKind.Call, Syntax(expression), method: functionBinding.CurrentGetter);
                if (!LowerValue(functionAccess.Receiver)) return false;
                var functionConversion = functionAccess.Receiver.Type is TypeParameterSymbol
                    ? LinearInstructionKind.BoxToObject : LinearInstructionKind.ReferenceConvert;
                if (capabilities?.Allows(functionConversion) != true)
                    return Reject("unsupported structural function receiver conversion", Syntax(expression));
                instructions.Add(new(functionConversion, Syntax(expression), Type: functionAccess.Receiver.Type is TypeParameterSymbol
                    ? functionAccess.Receiver.Type : functionBinding.Resolver.Parameters[0].Type));
                Add(LinearBodyMembers.InstanceCallKind(functionBinding.Resolver), Syntax(expression), method: functionBinding.Resolver);
                return true;
            case BoundMemberAccessExpression { Member: PropertySymbol { Name: "Length", IsStatic: false, Type.SpecialType: SpecialType.System_Int32, GetMethod.Parameters.Length: 0 } lengthProperty } length
                when SupportedArray(length.Receiver.Type) && (lengthProperty.ContainingType?.SpecialType == SpecialType.System_Array ||
                    lengthProperty.ContainingType is { } arrayShape && model.Compilation.IsRuntimeArrayShape(arrayShape)):
                if (!LowerValue(length.Receiver)) return false;
                Add(LinearInstructionKind.ArrayLength, Syntax(expression)); return true;
            case BoundBlockExpression block:
                if (!block.LocalsToDispose.IsEmpty) return Reject("value block scope disposal", Syntax(block));
                var statements = block.Statements.ToImmutableArray();
                if (statements.IsEmpty || statements[^1] is not BoundExpressionStatement { Expression: var result } ||
                    !TryType(result.Type, false, out var blockType) ||
                    capabilities is not null && !capabilities.Allows(blockType))
                    return Reject("value block requires a supported trailing value expression", Syntax(block));
                // A value block may be evaluated with earlier operands still on the
                // stack. Only an empty-stack statement boundary admits a method return
                // or an async-lowered branch to the enclosing method's completion label.
                if (!atStatementBoundary && LinearBodyStatements.FirstExit(statements) is { } exit)
                    return Reject("value block cannot exit its enclosing expression", Syntax(exit));
                foreach (var prefix in statements.AsSpan()[..^1])
                    if (!LowerStatements(prefix, atStatementBoundary)) return false;
                return LowerValue(result, atStatementBoundary: atStatementBoundary);
            case BoundIfExpression conditional when conditional.ElseBranch is not null &&
                conditional.Condition.Type.SpecialType == SpecialType.System_Boolean &&
                TryType(conditional.Type, false, out var conditionalType) &&
                (capabilities is null || capabilities.Allows(conditionalType)) &&
                SymbolEqualityComparer.Default.Equals(conditional.ThenBranch.Type, conditional.Type) &&
                SymbolEqualityComparer.Default.Equals(conditional.ElseBranch.Type, conditional.Type):
                var alternative = instructions.DefineLabel();
                var joined = instructions.DefineLabel();
                if (!LowerBranch(conditional.Condition, alternative, false, Syntax(expression), atStatementBoundary)) return false;
                if (!LowerValue(conditional.ThenBranch, conditional.Type, atStatementBoundary)) return false;
                Add(LinearInstructionKind.Branch, Syntax(expression), joined);
                Add(LinearInstructionKind.Label, Syntax(expression), alternative);
                if (!LowerValue(conditional.ElseBranch, conditional.Type, atStatementBoundary)) return false;
                Add(LinearInstructionKind.Label, Syntax(expression), joined);
                return true;
            case BoundTupleExpression tuple when capabilities?.Allows(LinearInstructionKind.NewTuple) == true &&
                TryType(tuple.Type, false, out var tupleType) && capabilities.Allows(tupleType):
                foreach (var element in tuple.Elements)
                    if (!LowerValue(element)) return false;
                instructions.Add(new(LinearInstructionKind.NewTuple, Syntax(expression), Type: tuple.Type));
                return true;
            case BoundFieldAccess { Receiver: { Type: TupleTypeSymbol fieldOwner } receiver, Field: var tupleField }
                when capabilities?.Allows(LinearInstructionKind.LoadTupleElement) == true:
                return LowerTupleRead(receiver, fieldOwner, tupleField, Syntax(expression));
            case BoundMemberAccessExpression { Receiver: { Type: TupleTypeSymbol memberOwner } tupleReceiver, Member: FieldSymbol tupleMember }
                when capabilities?.Allows(LinearInstructionKind.LoadTupleElement) == true:
                return LowerTupleRead(tupleReceiver, memberOwner, tupleMember, Syntax(expression));
            case BoundObjectCreationExpression { Initializer: null, Receiver: null } creation when
                creation.Constructor.OriginalDefinition?.UnderlyingSymbol is Symbols.SynthesizedDefaultValueTypeConstructorSymbol &&
                TryType(creation.Type, false, out var defaultCreationType) &&
                (capabilities is null || capabilities.Allows(defaultCreationType) && capabilities.Allows(LinearInstructionKind.DefaultValue)):
                instructions.Add(new(LinearInstructionKind.DefaultValue, Syntax(expression), Type: creation.Type)); return true;
            case BoundObjectCreationExpression creation when creation.Initializer is null && creation.Receiver is null &&
                creation.Constructor.OriginalDefinition?.UnderlyingSymbol is not Symbols.SynthesizedDefaultValueTypeConstructorSymbol &&
                (SourceTypePlan.TryCreate(creation.Constructor.ContainingType!, out var createdType, capabilities) && !createdType!.IsStatic ||
                 capabilities?.AllowsExternalConstructors == true && (creation.Constructor.DeclaredAccessibility == Accessibility.Public || capabilities.AllowsInternalExternalSymbols && creation.Constructor.DeclaredAccessibility == Accessibility.Internal) &&
                 creation.Constructor.ContainingType is { } externalOwner && (CallableSignature.IsExternalValue(externalOwner, capabilities?.AllowsNestedExternalTypes == true, capabilities?.AllowsInternalExternalSymbols == true) || CallableSignature.IsExternalReference(externalOwner, capabilities?.AllowsNestedExternalTypes == true, capabilities?.AllowsInternalExternalSymbols == true))) &&
                TrySignature(creation.Constructor, out var constructorSignature) && memberAccess.SupportsTypeArguments(creation.Constructor) &&
                (capabilities is null || capabilities.Allows(constructorSignature)):
                var constructorArguments = LinearOperands.Indexed(creation.Arguments);
                if (constructorArguments.Count != creation.Constructor.Parameters.Length) return Reject("optional/expanded constructor arguments", Syntax(expression));
                for (var i = 0; i < constructorArguments.Count; i++)
                    if (!LowerValue(constructorArguments[i], creation.Constructor.Parameters[i].Type)) return false;
                Add(LinearInstructionKind.NewObject, Syntax(expression), method: creation.Constructor); return true;
            case BoundObjectCreationExpression unsupportedCreation:
                var nestedParameter = unsupportedCreation.Constructor.Parameters.Select(p => p.Type).OfType<NamedTypeSymbol>().FirstOrDefault(t => t.ContainingType is not null);
                return Reject("constructor " + unsupportedCreation.Constructor.ContainingType?.ToDisplayString() + "." + unsupportedCreation.Constructor.ToDisplayString() +
                    (nestedParameter is null ? "" : " with nested parameter type " + nestedParameter.ContainingType!.ToDisplayString() + "." + nestedParameter.MetadataName), Syntax(expression));
            case BoundSelfExpression capturedSelf when frame.ReceiverIndex(capturedSelf.Type) is var selfIndex && selfIndex >= 0:
                Add(LinearInstructionKind.LoadCapture, Syntax(expression), selfIndex);
                return true;
            case BoundBaseExpression { Receiver: { } receiver } when capabilities?.AllowsClassVirtualSlots == true:
                return LowerValue(receiver);
            case BoundBaseExpression capturedBase when capabilities?.AllowsClassVirtualSlots == true &&
                frame.BaseReceiverIndex(capturedBase.Type) is var baseCapture && baseCapture >= 0:
                Add(LinearInstructionKind.LoadCapture, Syntax(expression), baseCapture);
                return true;
            case BoundBaseExpression baseReceiver when !frame.IsStatic && capabilities?.AllowsClassVirtualSlots == true &&
                SymbolEqualityComparer.Default.Equals(baseReceiver.Type, source.ContainingType?.BaseType):
                Add(LinearInstructionKind.Receiver, Syntax(expression)); return true;
            case BoundSelfExpression self when !frame.IsStatic &&
                (SymbolEqualityComparer.Default.Equals(self.Type, source.ContainingType) ||
                 self.Type is NamedTypeSymbol selfType && source.ContainingType is SynthesizedAsyncStateMachineTypeSymbol owner &&
                 SymbolEqualityComparer.Default.Equals(selfType.OriginalDefinition, owner)):
                Add(LinearInstructionKind.Receiver, Syntax(expression));
                if (self.Type.IsValueType) instructions.Add(new(LinearInstructionKind.LoadIndirect, Syntax(expression), Type: self.Type));
                return true;
            case BoundFieldAccess { Field: { IsConst: true, Type.TypeKind: TypeKind.Enum } enumField } when
                capabilities?.Allows(EmissionDeclarationKind.Enum) == true && enumField.GetConstantValue() is int enumValue:
                Add(LinearInstructionKind.Constant, Syntax(expression), enumValue);
                instructions.Add(new(LinearInstructionKind.EnumFromInt32, Syntax(expression), Type: enumField.Type)); return true;
            case BoundMemberAccessExpression { Member: FieldSymbol { IsConst: true, Type.TypeKind: TypeKind.Enum } enumMember } when
                capabilities?.Allows(EmissionDeclarationKind.Enum) == true && enumMember.GetConstantValue() is int enumMemberValue:
                Add(LinearInstructionKind.Constant, Syntax(expression), enumMemberValue);
                instructions.Add(new(LinearInstructionKind.EnumFromInt32, Syntax(expression), Type: enumMember.Type)); return true;
            case BoundFieldAccess { Field: { IsConst: true, Type.SpecialType: SpecialType.System_Int32 } intConstant } when intConstant.GetConstantValue() is int intValue:
                Add(LinearInstructionKind.Constant, Syntax(expression), intValue); return true;
            case BoundMemberAccessExpression { Member: FieldSymbol { IsConst: true, Type.SpecialType: SpecialType.System_Int32 } intMember } when intMember.GetConstantValue() is int intMemberValue:
                Add(LinearInstructionKind.Constant, Syntax(expression), intMemberValue); return true;
            case BoundFieldAccess { Field: { IsConst: true, Type.SpecialType: SpecialType.System_Single } singleField } when singleField.GetConstantValue() is float singleValue:
                instructions.Add(new(LinearInstructionKind.ConstantSingle, Syntax(expression), Integer: BitConverter.SingleToInt32Bits(singleValue))); return true;
            case BoundMemberAccessExpression { Member: FieldSymbol { IsConst: true, Type.SpecialType: SpecialType.System_Single } singleMember } when singleMember.GetConstantValue() is float singleMemberValue:
                instructions.Add(new(LinearInstructionKind.ConstantSingle, Syntax(expression), Integer: BitConverter.SingleToInt32Bits(singleMemberValue))); return true;
            case BoundFieldAccess { Field: { IsConst: true, Type.SpecialType: SpecialType.System_Double } constantField } when constantField.GetConstantValue() is double constantValue:
                instructions.Add(new(LinearInstructionKind.ConstantDouble, Syntax(expression), Long: BitConverter.DoubleToInt64Bits(constantValue))); return true;
            case BoundMemberAccessExpression { Member: FieldSymbol { IsConst: true, Type.SpecialType: SpecialType.System_Double } constantMember } when constantMember.GetConstantValue() is double memberValue:
                instructions.Add(new(LinearInstructionKind.ConstantDouble, Syntax(expression), Long: BitConverter.DoubleToInt64Bits(memberValue))); return true;
            case BoundFieldAccess field when memberAccess.SupportsField(field.Field):
                if (!field.Field.IsStatic && !Receiver(field.Receiver, field.Field.ContainingType!, Syntax(expression))) return false;
                instructions.Add(new(LinearInstructionKind.LoadField, Syntax(expression), Field: field.Field)); return true;
            case BoundMemberAccessExpression { Member: FieldSymbol memberField } fieldAccess when memberAccess.SupportsField(memberField):
                if (!memberField.IsStatic && !Receiver(fieldAccess.Receiver, memberField.ContainingType!, Syntax(expression))) return false;
                instructions.Add(new(LinearInstructionKind.LoadField, Syntax(expression), Field: memberField)); return true;
            case BoundPropertyAccess property when property.Property.GetMethod is { } getter && memberAccess.SupportsPropertyCall(getter):
                if (!PropertyReceiver(null, getter, Syntax(expression))) return false;
                Add(getter.IsStatic ? LinearInstructionKind.Call : LinearBodyMembers.InstanceCallKind(getter), Syntax(expression), method: getter); return true;
            case BoundMemberAccessExpression { Member: PropertySymbol memberProperty } access when memberProperty.GetMethod is { } memberGetter && memberAccess.SupportsPropertyCall(memberGetter):
                if (!PropertyReceiver(access.Receiver, memberGetter, Syntax(expression))) return false;
                Add(memberGetter.IsStatic ? LinearInstructionKind.Call : LinearBodyMembers.InstanceCallKind(memberGetter, access.Receiver), Syntax(expression), method: memberGetter); return true;
            case BoundAsExpression safeCast when
                capabilities?.Allows(LinearInstructionKind.TypeTest) == true &&
                capabilities.Allows(LinearInstructionKind.ReferenceConvert) &&
                patterns.Receiver.UsesReferenceStorage(safeCast.Expression.Type) &&
                TryType(safeCast.Type, false, out var safeCastType) && capabilities.Allows(safeCastType):
                // Retain the single evaluated operand across the test. A failed
                // test (including null) produces the nullable default, not a throw.
                if (!LowerValue(safeCast.Expression, atStatementBoundary: atStatementBoundary)) return false;
                var castAccepted = instructions.DefineLabel();
                var castComplete = instructions.DefineLabel();
                Add(LinearInstructionKind.Duplicate, Syntax(expression));
                instructions.Add(new(LinearInstructionKind.TypeTest, Syntax(expression), Type: safeCast.Type.GetNonNullableType()));
                Add(LinearInstructionKind.BranchTrue, Syntax(expression), castAccepted);
                Add(LinearInstructionKind.Pop, Syntax(expression));
                instructions.Add(new(LinearInstructionKind.DefaultValue, Syntax(expression), Type: safeCast.Type));
                Add(LinearInstructionKind.Branch, Syntax(expression), castComplete);
                Add(LinearInstructionKind.Label, Syntax(expression), castAccepted);
                instructions.Add(new(LinearInstructionKind.ReferenceConvert, Syntax(expression), Type: safeCast.Type));
                Add(LinearInstructionKind.Label, Syntax(expression), castComplete);
                return true;
            case BoundIsPatternExpression { Pattern: BoundDeclarationPattern { Designator: BoundDiscardDesignator } tested } typeTest when
                patterns.Receiver.CanTest(typeTest.Expression.Type, tested.DeclaredType):
                if (!LowerValue(typeTest.Expression, atStatementBoundary: atStatementBoundary)) return false;
                instructions.Add(new(LinearInstructionKind.TypeTest, Syntax(expression), Type: tested.DeclaredType));
                return true;
            case BoundIsPatternExpression caseTest when capabilities?.AllowsCasePatterns == true:
                var failedPattern = instructions.DefineLabel();
                var completedPattern = instructions.DefineLabel();
                if (!LowerPattern(caseTest.Expression, caseTest.Pattern, failedPattern, Syntax(expression), atStatementBoundary)) return false;
                Add(LinearInstructionKind.Boolean, Syntax(expression), 1);
                Add(LinearInstructionKind.Branch, Syntax(expression), completedPattern);
                Add(LinearInstructionKind.Label, Syntax(expression), failedPattern);
                Add(LinearInstructionKind.Boolean, Syntax(expression), 0);
                Add(LinearInstructionKind.Label, Syntax(expression), completedPattern);
                return true;
            case BoundTypeOfExpression typeOf when typeOf.SystemType.SpecialType != SpecialType.System_Int32 &&
                capabilities?.Allows(LinearInstructionKind.LoadTypeToken) == true &&
                model.Compilation.ResolveRuntimeTypeOfContract() is { } typeOfBinding:
                if (typeOfBinding.Resolver.IsVirtual || typeOfBinding.Resolver.IsOverride ||
                    typeOf.OperandType is NamedTypeSymbol { IsUnboundGenericType: true } ||
                    !TryType(typeOf.OperandType, false, out var tokenType) || !capabilities.Allows(tokenType) ||
                    !TrySignature(typeOfBinding.CurrentGetter, out var currentSignature) || !capabilities.Allows(currentSignature) ||
                    !TrySignature(typeOfBinding.Resolver, out var resolverSignature) || !capabilities.Allows(resolverSignature))
                    return Reject("unsupported runtime typeof contract or operand", Syntax(expression));
                Add(LinearInstructionKind.Call, Syntax(expression), method: typeOfBinding.CurrentGetter);
                instructions.Add(new(LinearInstructionKind.LoadTypeToken, Syntax(expression), Type: typeOf.OperandType));
                Add(LinearBodyMembers.InstanceCallKind(typeOfBinding.Resolver), Syntax(expression), method: typeOfBinding.Resolver);
                return true;
            case BoundLiteralExpression { Value: (char or System.Text.Rune or GraphemeLiteralValue) and var characterValue } when
                (model.Compilation.Options.UseGraphemeChar || characterValue is GraphemeLiteralValue) &&
                LinearGrapheme.Text(characterValue) is { } characterText:
                return LowerGrapheme(characterText, Syntax(expression));
            case BoundLiteralExpression { Value: string text }:
                Add(LinearInstructionKind.String, Syntax(expression), text: text); return true;
            case BoundLiteralExpression { Value: bool boolean }:
                Add(LinearInstructionKind.Boolean, Syntax(expression), boolean ? 1 : 0); return true;
            case BoundLiteralExpression { Value: float single }:
                instructions.Add(new(LinearInstructionKind.ConstantSingle, Syntax(expression), Integer: BitConverter.SingleToInt32Bits(single))); return true;
            case BoundLiteralExpression { Value: double floating }:
                instructions.Add(new(LinearInstructionKind.ConstantDouble, Syntax(expression), Long: BitConverter.DoubleToInt64Bits(floating))); return true;
            case BoundLiteralExpression { Value: nint native }:
                instructions.Add(new(LinearInstructionKind.Constant64, Syntax(expression), Long: (long)native));
                Add(LinearInstructionKind.ConvertNativeInt, Syntax(expression)); return true;
            case BoundLiteralExpression { Value: nuint native }:
                instructions.Add(new(LinearInstructionKind.Constant64, Syntax(expression), Long: unchecked((long)(ulong)native)));
                Add(LinearInstructionKind.ConvertNativeUInt, Syntax(expression)); return true;
            case BoundLiteralExpression { Value: long value64 }:
                instructions.Add(new(LinearInstructionKind.Constant64, Syntax(expression), Long: value64)); return true;
            case BoundLiteralExpression { Value: ulong unsigned64 }:
                instructions.Add(new(LinearInstructionKind.Constant64, Syntax(expression), Long: unchecked((long)unsigned64))); return true;
            case BoundLiteralExpression { Value: uint unsigned32 }:
                Add(LinearInstructionKind.Constant, Syntax(expression), unchecked((int)unsigned32)); return true;
            case BoundLiteralExpression { Value: sbyte signed8 }:
                Add(LinearInstructionKind.Constant, Syntax(expression), signed8); return true;
            case BoundLiteralExpression { Value: short signed16 }:
                Add(LinearInstructionKind.Constant, Syntax(expression), signed16); return true;
            case BoundLiteralExpression { Value: ushort unsigned16 }:
                Add(LinearInstructionKind.Constant, Syntax(expression), unsigned16); return true;
            case BoundLiteralExpression { Value: byte valueByte }:
                Add(LinearInstructionKind.Constant, Syntax(expression), valueByte); return true;
            case BoundLiteralExpression { Value: int enumLiteral, Type.TypeKind: TypeKind.Enum } when capabilities?.Allows(EmissionDeclarationKind.Enum) == true:
                Add(LinearInstructionKind.Constant, Syntax(expression), enumLiteral);
                instructions.Add(new(LinearInstructionKind.EnumFromInt32, Syntax(expression), Type: expression.Type)); return true;
            case BoundLiteralExpression { Value: int value }:
                Add(LinearInstructionKind.Constant, Syntax(expression), value); return true;
            case BoundLocalAccess local:
                var captureIndex = frame.CaptureIndex(local.Local);
                if (captureIndex >= 0)
                {
                    Add(LinearInstructionKind.LoadCapture, Syntax(expression), captureIndex);
                    return true;
                }
                if (!locals.TryGetSlot(local.Local, out var slot)) return Reject("undeclared local", Syntax(expression));
                Add(LinearInstructionKind.LoadLocal, Syntax(expression), slot); return true;
            case BoundAddressOfExpression address:
                return LowerReference(address);
            case BoundDereferenceExpression dereference:
                if (!LowerIndirectAddress(dereference.Reference)) return false;
                instructions.Add(new(LinearInstructionKind.LoadIndirect, Syntax(expression), Type: dereference.ElementType));
                return true;
            case BoundParameterAccess parameter:
                var parameterCaptureIndex = frame.CaptureIndex(parameter.Parameter);
                if (parameterCaptureIndex >= 0)
                {
                    Add(LinearInstructionKind.LoadCapture, Syntax(expression), parameterCaptureIndex);
                    return true;
                }
                var index = frame.ArgumentIndex(parameter.Parameter);
                if (index < 0) return Reject("captured parameter", Syntax(expression));
                Add(LinearInstructionKind.Argument, Syntax(expression), index);
                if (parameter.Parameter.RefKind is RefKind.Ref or RefKind.Out)
                    instructions.Add(new(LinearInstructionKind.LoadIndirect, Syntax(expression), Type: parameter.Parameter.Type));
                return true;
            case BoundUnaryExpression { Operator.OperatorKind: BoundUnaryOperatorKind.LogicalNot } unary:
                if (!LowerValue(unary.Operand)) return false;
                Add(LinearInstructionKind.Not, Syntax(expression)); return true;
            case BoundUnaryExpression { Operator.OperatorKind: BoundUnaryOperatorKind.CheckedUnaryMinus } unary
                when unary.Operator.ResultType.SpecialType is SpecialType.System_Int32 or SpecialType.System_Int64:
                if (unary.Operator.ResultType.SpecialType == SpecialType.System_Int64)
                    instructions.Add(new(LinearInstructionKind.Constant64, Syntax(expression), Long: 0));
                else
                    Add(LinearInstructionKind.Constant, Syntax(expression), 0);
                if (!LowerBinaryOperand(unary.Operand, unary.Operator.ResultType)) return false;
                Add(LinearInstructionKind.CheckedSubtract, Syntax(expression));
                return true;
            case BoundUnaryExpression unary when unary.Operator.OperandType.SpecialType is SpecialType.System_Int32 or SpecialType.System_Int64 or SpecialType.System_Single or SpecialType.System_Double &&
                unary.Operator.OperatorKind is BoundUnaryOperatorKind.UnaryPlus or BoundUnaryOperatorKind.UnaryMinus or BoundUnaryOperatorKind.BitwiseNot:
                if (!LowerValue(unary.Operand)) return false;
                if (unary.Operator.OperatorKind != BoundUnaryOperatorKind.UnaryPlus)
                    Add(unary.Operator.OperatorKind == BoundUnaryOperatorKind.UnaryMinus ? LinearInstructionKind.Negate : LinearInstructionKind.Complement, Syntax(expression));
                return true;
            case BoundRequiredResultExpression required:
                return LowerValue(required.Operand, atStatementBoundary: atStatementBoundary);
            case BoundParenthesizedExpression parenthesized:
                return LowerValue(parenthesized.Expression, atStatementBoundary: atStatementBoundary);
            case BoundConversionExpression { IsUserDefined: true, MethodSymbol: { IsStatic: true, Parameters: [{ RefKind: RefKind.None } parameter] } conversionMethod } conversion when
                CallableSignature.SameStorageType(parameter.Type, conversion.Expression.Type) &&
                CallableSignature.SameStorageType(conversionMethod.ReturnType, conversion.Type) &&
                TrySignature(conversionMethod, out var conversionSignature) && memberAccess.SupportsTypeArguments(conversionMethod) &&
                (capabilities is null || capabilities.Allows(conversionSignature)):
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                Add(LinearInstructionKind.Call, Syntax(expression), method: conversionMethod);
                return true;
            case BoundConversionExpression conversion when !conversion.IsUserDefined && conversion.Conversion.IsUnboxing &&
                conversion.Expression.Type.ToFullyQualifiedMetadataName() == "System.Runtime.Value" &&
                capabilities?.Allows(LinearInstructionKind.ValueUnpack) == true &&
                TryType(conversion.Type, false, out var erasedTarget) && capabilities.Allows(erasedTarget):
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                instructions.Add(new(LinearInstructionKind.ValueUnpack, Syntax(expression), Type: conversion.Type));
                return true;
            case BoundConversionExpression conversion when !conversion.IsUserDefined && conversion.Conversion.Exists && LinearConstantPattern.IsNullLiteral(conversion.Expression):
                return LowerTypedNull(conversion.Type, Syntax(expression));
            case BoundConversionExpression conversion when !conversion.IsUserDefined && conversion.Conversion.Exists &&
                (conversion.IsBoxing || conversion.Expression.Type is TypeParameterSymbol) &&
                (conversion.Type.GetNonNullableType().TypeKind == TypeKind.Interface ||
                 conversion.Type.GetNonNullableType().SpecialType is (SpecialType.System_ValueType or SpecialType.System_Enum) && capabilities?.Allows(EmissionDeclarationKind.ValueTypeAncestry) == true ||
                 conversion.Type is StructuralUnionTypeSymbol && capabilities?.AllowsImportedCompositionCalls == true) &&
                capabilities?.Allows(LinearInstructionKind.BoxToObject) == true && capabilities.Allows(LinearInstructionKind.ReferenceConvert) &&
                TryType(conversion.Expression.Type, false, out var interfaceValue) && capabilities.Allows(interfaceValue) &&
                TryType(conversion.Type, false, out var interfaceTarget) && capabilities.Allows(interfaceTarget):
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                instructions.Add(new(LinearInstructionKind.BoxToObject, Syntax(expression), Type: conversion.Expression.Type));
                instructions.Add(new(LinearInstructionKind.ReferenceConvert, Syntax(expression), Type: conversion.Type));
                return true;
            case BoundConversionExpression conversion when !conversion.IsUserDefined && conversion.Conversion.Exists &&
                conversion.Type.GetNonNullableType().SpecialType == SpecialType.System_Object &&
                (conversion.IsBoxing || conversion.Expression.Type is TypeParameterSymbol or FunctionReturnTypeSymbol) &&
                capabilities?.Allows(LinearInstructionKind.BoxToObject) == true &&
                TryType(conversion.Expression.Type, false, out var boxedType) && capabilities.Allows(boxedType):
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                instructions.Add(new(LinearInstructionKind.BoxToObject, Syntax(expression), Type: conversion.Expression.Type));
                return true;
            case BoundConversionExpression conversion when !conversion.IsUserDefined && conversion.Conversion.Exists &&
                (conversion.Expression.Type.IsReferenceType ||
                 conversion.Expression.Type is StructuralUnionTypeSymbol && capabilities?.AllowsImportedCompositionCalls == true) &&
                (conversion.Type is TypeParameterSymbol or FunctionReturnTypeSymbol || conversion.Conversion.IsUnboxing) &&
                capabilities?.Allows(LinearInstructionKind.UnboxAny) == true &&
                TryType(conversion.Type, false, out var unboxedType) && capabilities.Allows(unboxedType):
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                instructions.Add(new(LinearInstructionKind.UnboxAny, Syntax(expression), Type: conversion.Type));
                return true;
            case BoundConversionExpression conversion when conversion.Conversion.IsReference && conversion.Conversion.IsImplicit &&
                !conversion.IsUserDefined && capabilities?.AllowsImportedCompositionCalls == true &&
                conversion.Expression.Type is IntersectionTypeSymbol &&
                conversion.Type is IntersectionTypeSymbol:
                // Reference-only intersection views preserve storage. Union values
                // require an explicit conversion because payload layouts can differ.
                return LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary);
            case BoundConversionExpression conversion when conversion.Conversion.IsReference && !conversion.IsUserDefined &&
                capabilities?.Allows(LinearInstructionKind.ReferenceConvert) == true &&
                (conversion.Expression.Type.IsReferenceType || conversion.Expression.Type is StructuralUnionTypeSymbol && capabilities.AllowsImportedCompositionCalls) &&
                (conversion.Type.IsReferenceType || conversion.Type is StructuralUnionTypeSymbol && capabilities?.AllowsImportedCompositionCalls == true) && conversion.Type.TypeKind != TypeKind.Delegate &&
                TryType(conversion.Type, false, out var targetType) && capabilities.Allows(targetType) &&
                TryType(conversion.Expression.Type, false, out var sourceType) && capabilities.Allows(sourceType):
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                instructions.Add(new(LinearInstructionKind.ReferenceConvert, Syntax(expression), Type: conversion.Type));
                return true;
            case BoundConversionExpression conversion when conversion.Conversion.IsReference && conversion.Conversion.IsImplicit &&
                capabilities?.AllowsInterfaceDispatch == true && conversion.Type.GetNonNullableType() is NamedTypeSymbol { TypeKind: TypeKind.Interface, Arity: 0 } target &&
                SourceInterfacePlan.HasSupportedIdentity(target, capabilities) && TryType(conversion.Expression.Type, false, out var from) && capabilities.Allows(from):
                return LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary);
            case BoundConversionExpression conversion when !conversion.IsUserDefined && conversion.Conversion.Exists && capabilities?.Allows(EmissionDeclarationKind.Enum) == true &&
                conversion.Expression.Type.SpecialType == SpecialType.System_Int32 && conversion.Type is NamedTypeSymbol { TypeKind: TypeKind.Enum, EnumUnderlyingType.SpecialType: SpecialType.System_Int32 }:
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                instructions.Add(new(LinearInstructionKind.EnumFromInt32, Syntax(expression), Type: conversion.Type)); return true;
            case BoundConversionExpression conversion when !conversion.IsUserDefined && conversion.Conversion.Exists && capabilities?.Allows(EmissionDeclarationKind.Enum) == true &&
                conversion.Type.SpecialType == SpecialType.System_Int32 && conversion.Expression.Type is NamedTypeSymbol { TypeKind: TypeKind.Enum, EnumUnderlyingType.SpecialType: SpecialType.System_Int32 }:
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                instructions.Add(new(LinearInstructionKind.EnumToInt32, Syntax(expression), Type: conversion.Expression.Type)); return true;
            case BoundConversionExpression conversion when conversion.Conversion.IsPointer &&
                (conversion.Expression.Type is PointerTypeSymbol && LinearNumeric.IsNumeric(conversion.Type.SpecialType) ||
                 conversion.Type is PointerTypeSymbol && LinearNumeric.IsNumeric(conversion.Expression.Type.SpecialType)) &&
                TryType(conversion.Expression.Type, false, out var addressSource) &&
                TryType(conversion.Type, false, out var addressTarget) &&
                capabilities?.Allows(addressSource) == true && capabilities.Allows(addressTarget):
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                if (conversion.Type is PointerTypeSymbol)
                {
                    ConvertNumeric(conversion.Expression.Type.SpecialType, SpecialType.System_UIntPtr, Syntax(expression), conversion.IsChecked);
                    instructions.Add(new(LinearInstructionKind.PointerCast, Syntax(expression), Type: conversion.Type));
                }
                else
                {
                    ConvertNumeric(SpecialType.System_UIntPtr, conversion.Type.SpecialType, Syntax(expression), conversion.IsChecked);
                }
                return true;
            case BoundConversionExpression conversion when !conversion.IsIdentity && !conversion.IsUserDefined && conversion.Conversion.Exists &&
                conversion.Expression.Type is PointerTypeSymbol && conversion.Type is PointerTypeSymbol &&
                TryType(conversion.Expression.Type, false, out var sourcePointer) &&
                TryType(conversion.Type, false, out var targetPointer) &&
                capabilities?.Allows(sourcePointer) == true && capabilities.Allows(targetPointer) &&
                capabilities.Allows(LinearInstructionKind.PointerCast):
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                instructions.Add(new(LinearInstructionKind.PointerCast, Syntax(expression), Type: conversion.Type));
                return true;
            case BoundConversionExpression conversion when !conversion.IsUserDefined && conversion.Conversion.Exists &&
                conversion.Expression.Type is ArrayTypeSymbol { Rank: 1, FixedLength: not null } sizedArray &&
                conversion.Type is ArrayTypeSymbol { Rank: 1, FixedLength: null } vector &&
                SymbolEqualityComparer.Default.Equals(sizedArray.ElementType, vector.ElementType):
                return LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary);
            case BoundConversionExpression { IsIdentity: true } conversion:
                return LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary);
            case BoundConversionExpression conversion when conversion.Conversion.IsNumeric && !conversion.IsUserDefined &&
                LinearNumeric.IsNumeric(conversion.Expression.Type.SpecialType) && LinearNumeric.IsNumeric(conversion.Type.SpecialType):
                if (!LowerValue(conversion.Expression, atStatementBoundary: atStatementBoundary)) return false;
                ConvertNumeric(conversion.Expression.Type.SpecialType, conversion.Type.SpecialType, Syntax(expression), conversion.IsChecked);
                return true;
            case BoundBinaryExpression { Operator.MethodSymbol: { IsStatic: true } binaryMethod } binary when
                binaryMethod.Parameters.Length == 2 && binaryMethod.Parameters.All(p => p.RefKind == RefKind.None) &&
                TrySignature(binaryMethod, out var binarySignature) && memberAccess.SupportsTypeArguments(binaryMethod) &&
                (capabilities is null || capabilities.Allows(binarySignature)):
                // Operator calls have the same ordered operand/early-exit
                // contract as ordinary calls, including late async blocks.
                return LowerValue(new BoundInvocationExpression(binaryMethod,
                    [binary.Left, binary.Right]), atStatementBoundary: atStatementBoundary);
            case BoundBinaryExpression characterComparison when model.Compilation.Options.UseGraphemeChar &&
                characterComparison.Operator.MethodSymbol is null &&
                characterComparison.Left.Type.SpecialType == SpecialType.System_Char &&
                characterComparison.Right.Type.SpecialType == SpecialType.System_Char &&
                characterComparison.Operator.OperatorKind is OperatorKind.Equality or OperatorKind.Inequality:
                var characterOwner = model.Compilation.GetSpecialType(SpecialType.System_Char);
                var characterSyntax = Syntax(expression);
                if (!LinearGrapheme.TryComparison(bodyTypes, memberAccess, characterOwner, out var characterTest))
                    return Reject("grapheme equality contract unavailable", characterSyntax);
                if (!LowerValue(characterComparison.Left, atStatementBoundary: atStatementBoundary)) return false;
                characterTest.EmitReceiver(instructions, locals, characterSyntax);
                if (!LowerValue(characterComparison.Right)) return false;
                Add(LinearInstructionKind.ValueInstanceCall, characterSyntax, method: characterTest.Method);
                if (characterComparison.Operator.OperatorKind == OperatorKind.Inequality) Add(LinearInstructionKind.Not, characterSyntax);
                return true;
            case BoundBinaryExpression logical when logical.Operator.MethodSymbol is null &&
                logical.Operator.LeftType.SpecialType == SpecialType.System_Boolean &&
                logical.Operator.RightType.SpecialType == SpecialType.System_Boolean &&
                logical.Operator.OperatorKind is OperatorKind.LogicalAnd or OperatorKind.LogicalOr:
                var shortCircuit = instructions.DefineLabel();
                var completed = instructions.DefineLabel();
                var isOr = logical.Operator.OperatorKind == OperatorKind.LogicalOr;
                // Keep pattern-success edges intact until both operands have
                // been evaluated. Materializing the LHS boolean first merges
                // assigned and unassigned pattern locals before the RHS.
                if (!LowerBranch(logical, shortCircuit, isOr, Syntax(expression), atStatementBoundary)) return false;
                Add(LinearInstructionKind.Boolean, Syntax(expression), isOr ? 0 : 1);
                Add(LinearInstructionKind.Branch, Syntax(expression), completed);
                Add(LinearInstructionKind.Label, Syntax(expression), shortCircuit);
                Add(LinearInstructionKind.Boolean, Syntax(expression), isOr ? 1 : 0);
                Add(LinearInstructionKind.Label, Syntax(expression), completed);
                return true;
            case BoundBinaryExpression comparison when capabilities?.Allows(LinearInstructionKind.ReferenceIsNull) == true &&
                comparison.Operator.MethodSymbol is null && comparison.Operator.OperatorKind is OperatorKind.Equality or OperatorKind.Inequality &&
                LinearConstantPattern.ComparedWithNull(comparison.Left, comparison.Right) is { } reference:
                if (!reference.Type.IsReferenceType || !TryType(reference.Type, false, out var referenceType) || !capabilities.Allows(referenceType))
                    return Reject("null comparison requires a supported reference", Syntax(expression));
                if (!LowerValue(reference)) return false;
                Add(LinearInstructionKind.ReferenceIsNull, Syntax(expression));
                if (comparison.Operator.OperatorKind == OperatorKind.Inequality) Add(LinearInstructionKind.Not, Syntax(expression));
                return true;
            case BoundBinaryExpression arrayComparison when capabilities?.AllowsArrayReferenceEquality == true &&
                arrayComparison.Operator.MethodSymbol is null && arrayComparison.Left.Type is ArrayTypeSymbol && arrayComparison.Right.Type is ArrayTypeSymbol &&
                arrayComparison.Operator.OperatorKind is OperatorKind.Equality or OperatorKind.Inequality &&
                TryType(arrayComparison.Left.Type, false, out var leftArray) && capabilities.Allows(leftArray) &&
                TryType(arrayComparison.Right.Type, false, out var rightArray) && capabilities.Allows(rightArray):
                if (!LowerValue(arrayComparison.Left) || !LowerValue(arrayComparison.Right)) return false;
                Add(LinearInstructionKind.Equal, Syntax(expression));
                if (arrayComparison.Operator.OperatorKind == OperatorKind.Inequality) Add(LinearInstructionKind.Not, Syntax(expression));
                return true;
            case BoundBinaryExpression pointerComparison when pointerComparison.Operator.MethodSymbol is null &&
                pointerComparison.Left.Type is PointerTypeSymbol && pointerComparison.Right.Type is PointerTypeSymbol &&
                pointerComparison.Operator.OperatorKind is OperatorKind.Equality or OperatorKind.Inequality or
                    OperatorKind.LessThan or OperatorKind.GreaterThan or OperatorKind.LessThanOrEqual or OperatorKind.GreaterThanOrEqual &&
                TryType(pointerComparison.Left.Type, false, out var leftPointer) &&
                TryType(pointerComparison.Right.Type, false, out var rightPointer) &&
                capabilities?.Allows(leftPointer) == true && capabilities.Allows(rightPointer):
                if (!LowerValue(pointerComparison.Left) || !LowerValue(pointerComparison.Right)) return false;
                var pointerComparisonKind = pointerComparison.Operator.OperatorKind;
                Add(pointerComparisonKind switch
                {
                    OperatorKind.LessThan or OperatorKind.GreaterThanOrEqual => LinearInstructionKind.UnsignedLess,
                    OperatorKind.GreaterThan or OperatorKind.LessThanOrEqual => LinearInstructionKind.UnsignedGreater,
                    _ => LinearInstructionKind.Equal
                }, Syntax(expression));
                if (pointerComparisonKind is OperatorKind.Inequality or OperatorKind.LessThanOrEqual or OperatorKind.GreaterThanOrEqual)
                    Add(LinearInstructionKind.Not, Syntax(expression));
                return true;
            case BoundBinaryExpression enumBits when capabilities?.Allows(EmissionDeclarationKind.Enum) == true &&
                enumBits.Operator.MethodSymbol is null && enumBits.Operator.OperatorKind is OperatorKind.BitwiseAnd or OperatorKind.BitwiseOr or OperatorKind.BitwiseXor &&
                enumBits.Left.Type is NamedTypeSymbol { TypeKind: TypeKind.Enum, EnumUnderlyingType.SpecialType: SpecialType.System_Int32 } &&
                SymbolEqualityComparer.Default.Equals(enumBits.Left.Type, enumBits.Right.Type) &&
                SymbolEqualityComparer.Default.Equals(enumBits.Left.Type, enumBits.Type):
                if (!LowerValue(enumBits.Left)) return false;
                instructions.Add(new(LinearInstructionKind.EnumToInt32, Syntax(expression), Type: enumBits.Left.Type));
                if (!LowerValue(enumBits.Right)) return false;
                instructions.Add(new(LinearInstructionKind.EnumToInt32, Syntax(expression), Type: enumBits.Right.Type));
                instructions.Add(new(enumBits.Operator.OperatorKind == OperatorKind.BitwiseAnd ? LinearInstructionKind.BitwiseAnd :
                    enumBits.Operator.OperatorKind == OperatorKind.BitwiseOr ? LinearInstructionKind.BitwiseOr : LinearInstructionKind.BitwiseXor, Syntax(expression)));
                instructions.Add(new(LinearInstructionKind.EnumFromInt32, Syntax(expression), Type: enumBits.Type));
                return true;
            case BoundBinaryExpression enumComparison when enumComparison.Operator.MethodSymbol is null &&
                capabilities?.Allows(EmissionDeclarationKind.Enum) == true && enumComparison.Operator.OperatorKind is
                    OperatorKind.Equality or OperatorKind.Inequality or OperatorKind.LessThan or OperatorKind.GreaterThan or
                    OperatorKind.LessThanOrEqual or OperatorKind.GreaterThanOrEqual &&
                enumComparison.Left.Type.TypeKind == TypeKind.Enum && SymbolEqualityComparer.Default.Equals(enumComparison.Left.Type, enumComparison.Right.Type):
                if (!LowerValue(enumComparison.Left)) return false;
                instructions.Add(new(LinearInstructionKind.EnumToInt32, Syntax(expression), Type: enumComparison.Left.Type));
                if (!LowerValue(enumComparison.Right)) return false;
                instructions.Add(new(LinearInstructionKind.EnumToInt32, Syntax(expression), Type: enumComparison.Right.Type));
                Add(enumComparison.Operator.OperatorKind switch
                {
                    OperatorKind.Equality or OperatorKind.Inequality => LinearInstructionKind.Equal,
                    OperatorKind.LessThan or OperatorKind.GreaterThanOrEqual => LinearInstructionKind.Less,
                    _ => LinearInstructionKind.Greater
                }, Syntax(expression));
                if (enumComparison.Operator.OperatorKind is OperatorKind.Inequality or OperatorKind.LessThanOrEqual or OperatorKind.GreaterThanOrEqual)
                    Add(LinearInstructionKind.Not, Syntax(expression));
                return true;
            case BoundBinaryExpression binary when binary.Operator.MethodSymbol is null &&
                LinearNumeric.TryCreate(binary.Operator.LeftType.SpecialType, binary.Operator.RightType.SpecialType,
                    binary.Operator.OperatorKind, out var numeric):
                // Only the first operand can inherit an empty evaluation stack.
                if (!LowerBinaryOperand(binary.Left, binary.Operator.LeftType, atStatementBoundary) ||
                    !LowerBinaryOperand(binary.Right, binary.Operator.RightType)) return false;
                numeric.Emit(instructions, Syntax(expression));
                return true;
            case BoundBinaryExpression unsupported when unsupported.Operator.MethodSymbol is null &&
                LinearNumeric.IsNumeric(unsupported.Operator.LeftType.SpecialType) &&
                unsupported.Operator.RightType.SpecialType == unsupported.Operator.LeftType.SpecialType:
                return Reject("binary operator " + unsupported.Operator.OperatorKind, Syntax(expression));
            case BoundFunctionExpression function when capabilities?.AllowsFunctionValues == true &&
                function.Symbol is SourceLambdaSymbol { IsAsync: false, IsIterator: false, IsExpressionTreeLambda: false, IsGenericMethod: false } lambda &&
                (lambda.ContainingType?.Arity is not > 0 || capabilities.AllowsGenericFunctionCaptures) &&
                TryType(function.DelegateType, false, out var lambdaType) && capabilities.Allows(lambdaType):
                foreach (var capture in function.CapturedVariables)
                {
                    BoundExpression? captured = capture switch
                    {
                        NamedTypeSymbol { IsReferenceType: true } selfType => new BoundSelfExpression(selfType),
                        // Heap async lowering moved suspension locals into fields. Capture
                        // their current value, retaining the same immutable-reference semantics
                        // as ordinary native closures; the callback still uses its capture slot.
                        LocalSymbol { IsMutable: false } local when source.ContainingType is SynthesizedAsyncStateMachineTypeSymbol machine &&
                            machine.TryGetHoistedLocalField(local, out var field) => new BoundFieldAccess(field),
                        LocalSymbol { IsMutable: false } local => new BoundLocalAccess(local),
                        ParameterSymbol { IsMutable: false, RefKind: RefKind.None } parameter => new BoundParameterAccess(parameter),
                        _ => null
                    };
                    if (captured is null || capabilities.Allows(LinearInstructionKind.LoadCapture) != true ||
                        !TryType(captured.Type, false, out var capturedType) || !capabilities.Allows(capturedType) ||
                        !(captured.Type.IsReferenceType || captured.Type is NamedTypeSymbol capturedValue && capabilities.AllowsValueCapture(capturedValue) || captured.Type is TypeParameterSymbol && capabilities.AllowsGenericFunctionCaptures || capturedType.Primitive is EmissionPrimitiveType.Int32 or
                            EmissionPrimitiveType.Int64 or EmissionPrimitiveType.Single or EmissionPrimitiveType.Double or EmissionPrimitiveType.Boolean or EmissionPrimitiveType.Byte))
                        return Reject("closure capture requires an immutable reference or supported primitive local or by-value parameter", Syntax(expression));
                    if (!LowerValue(captured)) return false;
                }
                instructions.BindFunction(function, lambda, Syntax(expression));
                return true;
            case BoundDelegateCreationExpression creation when capabilities?.AllowsFunctionValues == true &&
                creation.Method is { } target &&
                (!target.IsGenericMethod || capabilities.AllowsGenericMethods) &&
                (target.IsStatic || target.ContainingType is { IsReferenceType: true } && memberAccess.SupportsInstanceCall(target) &&
                    (creation.Receiver is not BoundBaseExpression || !target.IsVirtual && !target.IsOverride)
                    || target.ContainingType?.TypeKind == TypeKind.Interface && capabilities.AllowsInterfaceDispatch) &&
                (target.ContainingType?.Arity is not > 0 || capabilities.AllowsGenericClassOwners) &&
                (!target.OriginalDefinition.DeclaringSyntaxReferences.IsEmpty ||
                    capabilities.AllowsImportedFunctionValues && target.IsStatic && !target.IsGenericMethod && target.ContainingType is null) &&
                TryType(creation.DelegateType, false, out var functionType) && capabilities.Allows(functionType):
                if (!target.IsStatic && !Receiver(creation.Receiver, target.ContainingType!, Syntax(expression))) return false;
                instructions.Add(new(LinearInstructionKind.FunctionBind, Syntax(expression), Method: target, Type: creation.DelegateType));
                return true;
            case BoundDelegateCreationExpression unsupportedFunction:
                return Reject("function reference " + unsupportedFunction.Method?.ToDisplayString() + " in " + source.ToDisplayString(), Syntax(expression));
            case BoundInvocationExpression call when capabilities?.AllowsFunctionValues == true &&
                call.Method.Name == "Invoke" && call.Method.ContainingType?.TypeKind == TypeKind.Delegate && call.Receiver is not null &&
                call.Receiver.Type is NamedTypeSymbol function && CallableSignature.TryFunction(function, out var shape, capabilities):
                if (call.Arguments.Count() != shape.ParameterCount || !LowerValue(call.Receiver)) return false;
                foreach (var argument in call.Arguments) if (!LowerValue(argument)) return false;
                instructions.Add(new(LinearInstructionKind.FunctionInvoke, Syntax(expression), Type: function));
                return CompleteCallValue(call, materializeUnit);
            case BoundInvocationExpression call when capabilities?.Allows(LinearInstructionKind.ConstrainedCall) == true &&
                call.Method is { IsStatic: false, IsAbstract: true, IsGenericMethod: false, ContainingType.TypeKind: TypeKind.Interface } &&
                call.Receiver?.Type is TypeParameterSymbol receiverParameter:
                var constrainedArguments = LinearOperands.Indexed(call.Arguments);
                if (!TrySignature(call.Method, out var constrainedSignature) || !capabilities.Allows(constrainedSignature) ||
                    constrainedArguments.Count != call.Method.Parameters.Length || call.Method.Parameters.Any(p => p.RefKind != RefKind.None))
                    return Reject("unsupported constrained instance signature", Syntax(expression));
                if (!LowerReference(call.Receiver is BoundLocalAccess receiverLocal
                    ? new BoundAddressOfExpression(receiverLocal) : call.Receiver)) return false;
                for (int i = 0; i < constrainedArguments.Count; i++)
                    if (!LowerValue(constrainedArguments[i], call.Method.Parameters[i].Type)) return false;
                instructions.Add(new(LinearInstructionKind.ConstrainedCall, Syntax(expression), Method: call.Method is NativeSelfMethodSymbol projectedCall ? projectedCall.AdapterMethod : call.Method, Type: receiverParameter));
                return CompleteCallValue(call, materializeUnit);
            case BoundInvocationExpression call when call.ExtensionReceiver is null &&
                (call.Method.IsStatic && call.Receiver is null or BoundTypeExpression ||
                 call.Method.MethodKind is (MethodKind.Ordinary or MethodKind.PropertyGet or MethodKind.PropertySet or MethodKind.InitOnly or MethodKind.UserDefinedOperator) && memberAccess.SupportsInstanceCall(call.Method)):
                if (!TrySignature(call.Method, out var callSignature)) return Reject("only supported value signatures and unconstrained generics (Unit only as result): " + call.Method.Name, Syntax(expression));
                if (capabilities is not null && (!capabilities.Allows(callSignature) ||
                    !memberAccess.SupportsTypeArguments(call.Method)))
                    return Reject("target does not support call signature types", Syntax(expression));
                var arguments = LinearOperands.Indexed(call.Arguments);
                if (arguments.Count != call.Method.Parameters.Length) return Reject("optional/expanded arguments", Syntax(expression));
                if (atStatementBoundary && LinearOperands.NeedsSpill(call.Method, call.Receiver, arguments))
                {
                    int offset = call.Method.IsStatic ? 0 : 1;
                    var spills = new int[arguments.Count + offset];
                    if (!call.Method.IsStatic && !SpillOperand(call.Receiver!, call.Receiver!.Type!, out spills[0])) return false;
                    for (int i = 0; i < arguments.Count; i++)
                        if (!SpillOperand(arguments[i], call.Method.Parameters[i].Type, out spills[i + offset])) return false;
                    var callSyntax = Syntax(expression);
                    foreach (var spillSlot in spills) Add(LinearInstructionKind.LoadLocal, callSyntax, spillSlot);
                }
                else
                {
                    if (!call.Method.IsStatic && !Receiver(call.Receiver, call.Method.ContainingType!, Syntax(expression))) return false;
                    for (int i = 0; i < arguments.Count; i++)
                    {
                        if (call.Method.Parameters[i].RefKind is RefKind.Ref or RefKind.Out
                            ? !LowerReference(arguments[i]) : !LowerValue(arguments[i], call.Method.Parameters[i].Type,
                                atStatementBoundary && call.Method.IsStatic && i == 0)) return false;
                    }
                }
                Add(call.Method.IsStatic ? LinearInstructionKind.Call : LinearBodyMembers.InstanceCallKind(call.Method, call.Receiver), Syntax(expression), method: call.Method);
                return CompleteCallValue(call, materializeUnit);
            case BoundInvocationExpression rejectedCall:
                return Reject("invocation " + rejectedCall.Method.ToDisplayString(), Syntax(expression));
            case BoundConversionExpression conversion:
                return Reject("lowered expression BoundConversionExpression (" + conversion.Expression.Type.ToDisplayString() + " -> " +
                    conversion.Type.ToDisplayString() + (conversion.IsBoxing ? "; boxing" : "") + ")", Syntax(expression));
            default: return Reject("lowered expression " + expression.GetType().Name, Syntax(expression));
        }
    }
}
