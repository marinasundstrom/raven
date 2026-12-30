using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class AttributeDataFactory
{
    internal static bool TryCreateTypedConstant(BoundExpression expression, out TypedConstant constant)
    {
        if (TryCreateTypedConstantCore(expression, out constant))
            return constant.Kind != TypedConstantKind.Error;

        constant = TypedConstant.CreateError(expression.Type);
        return false;
    }

    internal static AttributeData? Create(BoundExpression? boundExpression, AttributeSyntax attribute)
    {
        if (boundExpression is not BoundObjectCreationExpression creation ||
            creation.Constructor is not MethodSymbol ctor ||
            ctor.ContainingType is not NamedTypeSymbol attributeType)
        {
            return null;
        }

        var argumentConstants = ImmutableArray.CreateBuilder<TypedConstant>();
        var namedArguments = ImmutableArray.CreateBuilder<KeyValuePair<string, TypedConstant>>();

        foreach (var argument in creation.Arguments)
            argumentConstants.Add(CreateTypedConstant(argument));

        if (creation.Initializer is not null)
        {
            foreach (var entry in creation.Initializer.Entries)
            {
                if (entry is not BoundObjectInitializerAssignmentEntry assignment)
                    continue;

                switch (assignment.Member)
                {
                    case PropertySymbol property:
                        namedArguments.Add(new(property.Name, Retarget(CreateTypedConstant(assignment.Value), property.Type)));
                        break;
                    case FieldSymbol field:
                        namedArguments.Add(new(field.Name, Retarget(CreateTypedConstant(assignment.Value), field.Type)));
                        break;
                }
            }
        }

        return new AttributeData(
            attributeType,
            ctor,
            argumentConstants.ToImmutable(),
            namedArguments.ToImmutable(),
            attribute.GetReference());
    }

    internal static TypedConstant CreateTypedConstant(BoundExpression expression)
    {
        if (TryCreateTypedConstantCore(expression, out var constant))
            return constant;

        return TypedConstant.CreateError(expression.Type);
    }

    private static TypedConstant Retarget(TypedConstant constant, TypeSymbol? target)
        => target?.SpecialType == SpecialType.System_Object && constant.Kind is TypedConstantKind.Array or TypedConstantKind.Enum
            ? constant
            : constant.WithType(target);

    private static bool TryCreateTypedConstantCore(BoundExpression expression, out TypedConstant constant)
    {
        switch (expression)
        {
            case BoundLiteralExpression literal:
                {
                    var type = literal.GetConvertedType() ?? literal.Type;

                    if (literal.Kind == BoundLiteralExpressionKind.NullLiteral)
                    {
                        constant = TypedConstant.CreateNull(type);
                        return true;
                    }

                    constant = TypedConstant.CreatePrimitive(type, literal.Value);
                    return true;
                }

            case BoundConversionExpression conversion:
                if (TryCreateTypedConstantCore(conversion.Expression, out var converted))
                {
                    constant = Retarget(converted, conversion.Type);
                    return true;
                }
                break;

            case BoundTypeOfExpression typeOfExpression:
                constant = TypedConstant.CreateType(typeOfExpression.SystemType, typeOfExpression.OperandType);
                return true;

            case BoundCollectionExpression collection when collection.Type is ArrayTypeSymbol arrayType:
                {
                    var elements = ImmutableArray.CreateBuilder<TypedConstant>();
                    foreach (var element in collection.Elements)
                    {
                        if (!TryCreateTypedConstantCore(element, out var elementConstant))
                        {
                            constant = TypedConstant.CreateError(arrayType);
                            return false;
                        }

                        elements.Add(elementConstant);
                    }

                    constant = TypedConstant.CreateArray(arrayType, elements.ToImmutable());
                    return true;
                }

            case BoundEmptyCollectionExpression emptyCollection:
                constant = TypedConstant.CreateArray(emptyCollection.Type, ImmutableArray<TypedConstant>.Empty);
                return true;

            case BoundFieldAccess fieldAccess when IsConstantField(fieldAccess.Field):
                constant = CreateConstant(fieldAccess.Type, fieldAccess.Field.GetConstantValue());
                return true;

            case BoundMemberAccessExpression { Member: FieldSymbol field } memberAccess when IsConstantField(field):
                constant = CreateConstant(memberAccess.Type, field.GetConstantValue());
                return true;

            case BoundBinaryExpression binary:
                return TryCreateBinaryConstant(binary, out constant);

            case BoundErrorExpression error:
                constant = TypedConstant.CreateError(error.Type);
                return false;
        }

        constant = TypedConstant.CreateError(expression.Type);
        return false;
    }

    private static TypedConstant CreateConstant(TypeSymbol? type, object? value)
        => IsEnumType(type)
            ? TypedConstant.CreateEnum(type, value)
            : TypedConstant.CreatePrimitive(type, value);

    private static bool TryCreateBinaryConstant(BoundBinaryExpression binary, out TypedConstant constant)
    {
        if (!TryCreateTypedConstantCore(binary.Left, out var left) ||
            !TryCreateTypedConstantCore(binary.Right, out var right))
        {
            constant = TypedConstant.CreateError(binary.Type);
            return false;
        }

        if (left.Value is null || right.Value is null)
        {
            constant = TypedConstant.CreateError(binary.Type);
            return false;
        }

        var operatorKind = binary.Operator.OperatorKind & ~(BinaryOperatorKind.Lifted | BinaryOperatorKind.Checked);
        if (operatorKind is not (BinaryOperatorKind.BitwiseAnd or BinaryOperatorKind.BitwiseOr or BinaryOperatorKind.BitwiseXor))
        {
            constant = TypedConstant.CreateError(binary.Type);
            return false;
        }

        // Preserve all 64 bits, including unsigned high bits and signed operands.
        var leftBits = ToBits(left.Value);
        var rightBits = ToBits(right.Value);
        var bits = operatorKind switch
        {
            BinaryOperatorKind.BitwiseAnd => leftBits & rightBits,
            BinaryOperatorKind.BitwiseOr => leftBits | rightBits,
            _ => leftBits ^ rightBits
        };
        var storage = binary.Type is NamedTypeSymbol { TypeKind: TypeKind.Enum } enumType
            ? enumType.EnumUnderlyingType
            : binary.Type;
        object? storedValue = storage?.SpecialType switch
        {
            SpecialType.System_Boolean => bits != 0,
            SpecialType.System_SByte => unchecked((sbyte)bits),
            SpecialType.System_Byte => unchecked((byte)bits),
            SpecialType.System_Int16 => unchecked((short)bits),
            SpecialType.System_UInt16 => unchecked((ushort)bits),
            SpecialType.System_Int32 => unchecked((int)bits),
            SpecialType.System_UInt32 => unchecked((uint)bits),
            SpecialType.System_Int64 => unchecked((long)bits),
            SpecialType.System_UInt64 => bits,
            _ => null
        };
        if (storedValue is null)
        {
            constant = TypedConstant.CreateError(binary.Type);
            return false;
        }
        constant = CreateConstant(binary.Type, storedValue);
        return true;
    }

    private static ulong ToBits(object value)
        => value is ulong unsigned ? unsigned : unchecked((ulong)Convert.ToInt64(value));

    private static bool IsEnumType(TypeSymbol? type)
        => type is NamedTypeSymbol { TypeKind: TypeKind.Enum };

    private static bool IsConstantField(FieldSymbol field)
        => field.IsConst || field.ContainingType?.TypeKind == TypeKind.Enum;
}
