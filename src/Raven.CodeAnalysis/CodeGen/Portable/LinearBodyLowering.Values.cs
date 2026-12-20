using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering : LinearConditionalEmitter, LinearIndexEmitter, LinearOperatorEmitter, LinearCallEmitter
{
    bool LinearCallEmitter.CallReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax) =>
        Receiver(receiver, owner, syntax);

    bool LinearCallEmitter.CallReference(BoundExpression expression) => LowerReference(expression);

    bool LinearCallEmitter.SpillArgument(BoundExpression expression, TypeSymbol type, out int slot) =>
        SpillOperand(expression, type, out slot);

    NamedTypeSymbol? LinearOperatorEmitter.GraphemeOwner => model.Compilation.Options.UseGraphemeChar
        ? model.Compilation.GetSpecialType(SpecialType.System_Char) : null;

    bool LinearOperatorEmitter.OperatorValue(BoundExpression expression, bool boundary) =>
        LowerValue(expression, atStatementBoundary: boundary);

    bool LinearOperatorEmitter.NumericOperand(BoundExpression expression, TypeSymbol expected, bool boundary) =>
        LowerBinaryOperand(expression, expected, boundary);

    bool LinearOperatorEmitter.LogicalBranch(BoundExpression expression, int target, bool jumpIfTrue, SyntaxNode syntax, bool boundary) =>
        LowerBranch(expression, target, jumpIfTrue, syntax, boundary);

    bool LinearOperatorEmitter.RejectOperator(string detail, SyntaxNode syntax) => Reject(detail, syntax);

    RuntimeFailureContract? LinearIndexEmitter.FailureContract => model.Compilation.Options.RuntimeFailureContract;
    NamespaceSymbol LinearIndexEmitter.FailureNamespace => model.Compilation.GlobalNamespace;
    bool LinearIndexEmitter.IndexValue(BoundExpression expression) => LowerValue(expression);
    bool LinearIndexEmitter.RejectIndex(string detail, BoundExpression expression) => Reject(detail, Syntax(expression));

    bool LinearConditionalEmitter.ConditionalValue(BoundExpression expression, TypeSymbol? expected, bool boundary) =>
        LowerValue(expression, expected, boundary);

    bool LinearConditionalEmitter.ConditionalStatement(BoundStatement statement, bool boundary) =>
        LowerStatements(statement, boundary);

    bool LinearConditionalEmitter.ConditionalBranch(BoundExpression condition, int target, SyntaxNode syntax, bool boundary) =>
        LowerBranch(condition, target, false, syntax, boundary);

    bool LinearConditionalEmitter.RejectConditional(string detail, BoundNode node) =>
        Reject(detail, Syntax(node));

    private bool LowerFieldValue(BoundExpression expression, FieldSymbol member, BoundExpression? receiver)
    {
        var syntax = Syntax(expression);
        if (LinearConstants.TryField(member, capabilities, instructions, syntax))
            return true;
        if (!memberAccess.SupportsField(member))
            return Reject("lowered expression " + expression.GetType().Name, syntax);
        if (!member.IsStatic && !Receiver(receiver, member.ContainingType!, syntax))
            return false;
        instructions.Add(new(LinearInstructionKind.LoadField, syntax, Field: member));
        return true;
    }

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
            case BoundCarrierConditionalAccessExpression access:
                return conditionalValues.Carrier(ref this, access, Syntax(access), atStatementBoundary);
            case BoundNullCoalesceExpression coalesce:
                return conditionalValues.Coalesce(ref this, coalesce, Syntax(coalesce), atStatementBoundary);
            case BoundUnitExpression { Type: UnitTypeSymbol { RuntimeRepresentation: { } representation } } when TryType(representation, false, out var unitType) &&
                unitType.Nominal is not null && capabilities?.Allows(unitType) == true &&
                capabilities.Allows(LinearInstructionKind.DefaultValue):
                instructions.Add(new(LinearInstructionKind.DefaultValue, Syntax(expression), Type: representation)); return true;
            case BoundDefaultValueExpression value when TryType(value.Type, false, out var defaultType) &&
                (capabilities is null || capabilities.Allows(defaultType)):
                instructions.Add(new(LinearInstructionKind.DefaultValue, Syntax(expression), Type: value.Type)); return true;
            case BoundIndexExpression indexValue when indexValue.Type is NamedTypeSymbol indexOwner:
                return indexValues.Index(ref this, indexValue, indexOwner);
            case BoundRangeExpression range when range.Type is NamedTypeSymbol rangeOwner:
                return indexValues.Range(ref this, range, rangeOwner);
            case BoundIndexerAccessExpression indexer when indexer.Indexer.GetMethod is { } indexGetter:
                if (!LowerIndexerReceiverAndArguments(indexer, indexGetter, false)) return false;
                Add(indexGetter.IsStatic ? LinearInstructionKind.Call : LinearBodyMembers.InstanceCallKind(indexGetter, indexer.Receiver), Syntax(expression), method: indexGetter); return true;
            case BoundArrayCreationExpression arrayCreation when arrays.Supports(arrayCreation.Type):
                return arrays.Create(ref this, arrayCreation, Syntax(expression));
            case BoundCollectionExpression collection when arrays.Supports(collection.Type):
                return arrays.Literal(ref this, (ArrayTypeSymbol)collection.Type, collection.Elements, Syntax(expression));
            case BoundCollectionExpression { Type: NamedTypeSymbol { TypeArguments: [var itemType] } view } literal
                when capabilities?.AllowsSpanLiteral(view) == true:
                // Reuse ordinary array construction and the library's checked array-to-view conversion.
                var backingType = model.Compilation.CreateArrayTypeSymbol(itemType);
                var toView = model.Compilation.ClassifyConversion(backingType, view);
                if (!arrays.Supports(backingType) || !toView.IsImplicit || !toView.IsUserDefined)
                    return Reject("span literal requires an implicit array conversion", Syntax(expression));
                var backing = new BoundCollectionExpression(backingType, literal.Elements);
                return LowerValue(new BoundConversionExpression(backing, view, toView));
            case BoundEmptyCollectionExpression { Type: NamedTypeSymbol emptyType } empty
                when capabilities?.AllowsSpanLiteral(emptyType) == true:
                return LowerValue(new BoundDefaultValueExpression(empty.Type));
            case BoundEmptyCollectionExpression empty when arrays.Supports(empty.Type):
                return arrays.Literal(ref this, (ArrayTypeSymbol)empty.Type, [], Syntax(expression));
            case BoundArrayAccessExpression access:
                return arrays.Read(ref this, access, Syntax(expression), address: false);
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
                when arrays.Supports(length.Receiver.Type) && (lengthProperty.ContainingType?.SpecialType == SpecialType.System_Array ||
                    lengthProperty.ContainingType is { } arrayShape && model.Compilation.IsRuntimeArrayShape(arrayShape)):
                if (!LowerValue(length.Receiver)) return false;
                Add(LinearInstructionKind.ArrayLength, Syntax(expression)); return true;
            case BoundBlockExpression block:
                return conditionalValues.Block(ref this, block, atStatementBoundary);
            case BoundIfExpression conditional:
                return conditionalValues.Choose(ref this, conditional, Syntax(conditional), atStatementBoundary);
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
            case BoundSelfExpression { Type: { } selfType } when frame.TryLoadSelf(selfType, instructions, Syntax(expression)):
                return true;
            case BoundBaseExpression { Receiver: { } receiver } when capabilities?.AllowsClassVirtualSlots == true:
                return LowerValue(receiver);
            case BoundBaseExpression { Type: { } baseType } when capabilities?.AllowsClassVirtualSlots == true &&
                frame.TryLoadBase(baseType, instructions, Syntax(expression)):
                return true;
            case BoundFieldAccess field:
                return LowerFieldValue(field, field.Field, field.Receiver);
            case BoundMemberAccessExpression { Member: FieldSymbol memberField } access:
                return LowerFieldValue(access, memberField, access.Receiver);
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
            case BoundLiteralExpression literal when
                LinearConstants.TryScalar(literal.Value, literal.Type, capabilities, instructions, Syntax(expression)):
                return true;
            case BoundLocalAccess local:
                var localSyntax = Syntax(local);
                return frame.TryLoadLocal(local.Local, locals, instructions, localSyntax) ||
                    Reject("undeclared local", localSyntax);
            case BoundAddressOfExpression address:
                return LowerReference(address);
            case BoundDereferenceExpression dereference:
                if (!LowerIndirectAddress(dereference.Reference)) return false;
                instructions.Add(new(LinearInstructionKind.LoadIndirect, Syntax(expression), Type: dereference.ElementType));
                return true;
            case BoundParameterAccess parameter:
                var parameterSyntax = Syntax(parameter);
                return frame.TryLoadParameter(parameter.Parameter, instructions, parameterSyntax) ||
                    Reject("captured parameter", parameterSyntax);
            case BoundUnaryExpression unary:
                return operators.Unary(ref this, unary, Syntax(expression), atStatementBoundary);
            case BoundRequiredResultExpression required:
                return LowerValue(required.Operand, atStatementBoundary: atStatementBoundary);
            case BoundParenthesizedExpression parenthesized:
                return LowerValue(parenthesized.Expression, atStatementBoundary: atStatementBoundary);
            case BoundConversionExpression conversion:
                return operands.Convert(ref this, conversion, memberAccess, model.Compilation, Syntax(expression), atStatementBoundary);
            case BoundBinaryExpression binary:
                return operators.Binary(ref this, binary, Syntax(expression), atStatementBoundary);
            case BoundFunctionExpression function:
                return calls.Function(ref this, function, Syntax(expression));
            case BoundDelegateCreationExpression creation:
                return calls.Bind(ref this, creation, Syntax(expression));
            case BoundInvocationExpression call:
                return calls.Invoke(ref this, call, Syntax(expression), atStatementBoundary) && CompleteCallValue(call, materializeUnit);
            default: return Reject("lowered expression " + expression.GetType().Name, Syntax(expression));
        }
    }
}
