using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class BoundBinaryOperator
{
    public BinaryOperatorKind OperatorKind { get; }
    public TypeSymbol LeftType { get; }
    public TypeSymbol RightType { get; }
    public TypeSymbol ResultType { get; }
    public MethodSymbol? MethodSymbol { get; }

    private BoundBinaryOperator(
        BinaryOperatorKind operatorKind,
        TypeSymbol left,
        TypeSymbol right,
        TypeSymbol result,
        MethodSymbol? methodSymbol = null)
    {
        OperatorKind = operatorKind;
        LeftType = left;
        RightType = right;
        ResultType = result;
        MethodSymbol = methodSymbol;
    }

    internal BoundBinaryOperator WithChecked()
        => new(OperatorKind | BinaryOperatorKind.Checked, LeftType, RightType, ResultType, MethodSymbol);

    public static bool TryLookup(BinaryOperatorServices compilation, SyntaxKind kind, TypeSymbol left, TypeSymbol right, out BoundBinaryOperator op)
    {
        if (left is ILiteralTypeInfo litLeft)
            left = litLeft.UnderlyingType;
        if (right is ILiteralTypeInfo litRight)
            right = litRight.UnderlyingType;

        // Nullable reference types are represented with a wrapper symbol in Raven.
        // For built-in operator lookup they should behave like their underlying reference type.
        if (left is INullableTypeIdentity { UnderlyingType: { IsValueType: false } leftUnderlying })
            left = leftUnderlying;

        if (right is INullableTypeIdentity { UnderlyingType: { IsValueType: false } rightUnderlying })
            right = rightUnderlying;

        if (left.TypeKind == TypeKind.Error || right.TypeKind == TypeKind.Error)
        {
            op = new BoundBinaryOperator(BinaryOperatorKind.None, compilation.ErrorTypeSymbol, compilation.ErrorTypeSymbol, compilation.ErrorTypeSymbol);
            return false;
        }

        if (TryLookupArithmeticPredefinedOperatorFast(kind, left, right, out op))
            return true;

        var nintType = compilation.GetSpecialType(SpecialType.System_IntPtr);
        var boolType = compilation.GetSpecialType(SpecialType.System_Boolean);

        if (left is PointerTypeSymbol && right is PointerTypeSymbol)
        {
            var comparison = kind switch
            {
                SyntaxKind.EqualsEqualsToken => BinaryOperatorKind.Equality,
                SyntaxKind.NotEqualsToken => BinaryOperatorKind.Inequality,
                SyntaxKind.LessThanToken => BinaryOperatorKind.LessThan,
                SyntaxKind.GreaterThanToken => BinaryOperatorKind.GreaterThan,
                SyntaxKind.LessThanOrEqualsToken => BinaryOperatorKind.LessThanOrEqual,
                SyntaxKind.GreaterThanOrEqualsToken => BinaryOperatorKind.GreaterThanOrEqual,
                _ => BinaryOperatorKind.None
            };
            if (comparison != BinaryOperatorKind.None)
            {
                op = new BoundBinaryOperator(comparison, left, right, boolType);
                return true;
            }
        }

        if (TryCreatePointerArithmetic(kind, left, right, nintType, out op))
            return true;

        if (TryCreateEnumLikeOperator(compilation, kind, left, right, out op))
            return true;

        if (TryLookupPredefinedOperator(compilation, kind, left, right, boolType, out op))
            return true;

        if (left is TypeParameterSymbol && RuntimeSelfTypesEnabled(compilation, kind, left, right, out op))
            return true;

        if (TryLookupConstrainedInterfaceOperator(kind, left, right, out op))
            return true;

        if (TryLookupTypeParameterConstraintOperator(kind, left, right, boolType, out op))
            return true;

        if (TryLookupUserDefinedOperator(compilation, kind, left, right, out op))
            return true;

        // Reference identity is available when either standard reference conversion exists.
        if (kind is SyntaxKind.EqualsEqualsToken or SyntaxKind.NotEqualsToken &&
            left.IsReferenceType && right.IsReferenceType &&
            (SymbolEqualityComparer.Default.Equals(left, right) ||
             compilation.ClassifyConversion(left, right, includeUserDefined: false).IsReference ||
             compilation.ClassifyConversion(right, left, includeUserDefined: false).IsReference))
        {
            if (kind == SyntaxKind.EqualsEqualsToken)
            {
                op = new BoundBinaryOperator(BinaryOperatorKind.Equality, left, right, boolType);
                return true;
            }

            if (kind == SyntaxKind.NotEqualsToken)
            {
                op = new BoundBinaryOperator(BinaryOperatorKind.Inequality, left, right, boolType);
                return true;
            }
        }

        // Null literal equality/inequality for nullable/reference operands.
        if (kind is SyntaxKind.EqualsEqualsToken or SyntaxKind.NotEqualsToken)
        {
            if (left.TypeKind == TypeKind.Null && (right.IsReferenceType || right.IsNullable))
            {
                op = new BoundBinaryOperator(
                    kind == SyntaxKind.EqualsEqualsToken ? BinaryOperatorKind.Equality : BinaryOperatorKind.Inequality,
                    left,
                    right,
                    boolType);
                return true;
            }

            if (right.TypeKind == TypeKind.Null && (left.IsReferenceType || left.IsNullable))
            {
                op = new BoundBinaryOperator(
                    kind == SyntaxKind.EqualsEqualsToken ? BinaryOperatorKind.Equality : BinaryOperatorKind.Inequality,
                    left,
                    right,
                    boolType);
                return true;
            }
        }

        // Nullable comparisons produce bool; arithmetic keeps nullable results.
        if (left.IsNullable && right.IsNullable)
        {
            var underlyingLeft = left.GetNullableUnderlyingType() ?? left;
            var underlyingRight = right.GetNullableUnderlyingType() ?? right;

            if (TryLookup(compilation, kind, underlyingLeft, underlyingRight, out var lifted))
            {
                var liftedKind = lifted.OperatorKind & ~(BinaryOperatorKind.Lifted | BinaryOperatorKind.Checked);
                var resultType = liftedKind is BinaryOperatorKind.Equality or BinaryOperatorKind.Inequality or
                    BinaryOperatorKind.LessThan or BinaryOperatorKind.GreaterThan or
                    BinaryOperatorKind.LessThanOrEqual or BinaryOperatorKind.GreaterThanOrEqual
                    ? boolType
                    : compilation.CreateNullableType(lifted.ResultType);

                op = new BoundBinaryOperator(
                    lifted.OperatorKind | BinaryOperatorKind.Lifted,
                    left,
                    right,
                    resultType);
                return true;
            }
        }

        // Try lifting for nullable-value/non-nullable and non-nullable/nullable-value.
        // Example: int? == int, int == int?, FooStruct? != FooStruct.
        if (kind is SyntaxKind.EqualsEqualsToken or SyntaxKind.NotEqualsToken or
            SyntaxKind.LessThanToken or SyntaxKind.GreaterThanToken or
            SyntaxKind.LessThanOrEqualsToken or SyntaxKind.GreaterThanOrEqualsToken)
        {
            if (left is INullableTypeIdentity { UnderlyingType: { IsValueType: true } leftValueUnderlying } &&
                right is not INullableTypeIdentity &&
                TryLookup(compilation, kind, leftValueUnderlying, right, out var leftLiftedBase))
            {
                var liftedBaseKind = leftLiftedBase.OperatorKind & ~(BinaryOperatorKind.Lifted | BinaryOperatorKind.Checked);
                if (liftedBaseKind is BinaryOperatorKind.Equality or BinaryOperatorKind.Inequality or
                    BinaryOperatorKind.LessThan or BinaryOperatorKind.GreaterThan or
                    BinaryOperatorKind.LessThanOrEqual or BinaryOperatorKind.GreaterThanOrEqual)
                {
                    op = new BoundBinaryOperator(
                        liftedBaseKind | BinaryOperatorKind.Lifted,
                        left,
                        right,
                        boolType);
                    return true;
                }
            }

            if (right is INullableTypeIdentity { UnderlyingType: { IsValueType: true } rightValueUnderlying } &&
                left is not INullableTypeIdentity &&
                TryLookup(compilation, kind, left, rightValueUnderlying, out var rightLiftedBase))
            {
                var liftedBaseKind = rightLiftedBase.OperatorKind & ~(BinaryOperatorKind.Lifted | BinaryOperatorKind.Checked);
                if (liftedBaseKind is BinaryOperatorKind.Equality or BinaryOperatorKind.Inequality or
                    BinaryOperatorKind.LessThan or BinaryOperatorKind.GreaterThan or
                    BinaryOperatorKind.LessThanOrEqual or BinaryOperatorKind.GreaterThanOrEqual)
                {
                    op = new BoundBinaryOperator(
                        liftedBaseKind | BinaryOperatorKind.Lifted,
                        left,
                        right,
                        boolType);
                    return true;
                }
            }
        }

        op = new BoundBinaryOperator(BinaryOperatorKind.None, compilation.ErrorTypeSymbol, compilation.ErrorTypeSymbol, compilation.ErrorTypeSymbol);
        return false;
    }

    private static bool TryLookupArithmeticPredefinedOperatorFast(
        SyntaxKind kind,
        TypeSymbol left,
        TypeSymbol right,
        out BoundBinaryOperator op)
    {
        op = default!;

        var leftSpecialType = left.SpecialType;
        var rightSpecialType = right.SpecialType;
        if (leftSpecialType == SpecialType.None ||
            rightSpecialType == SpecialType.None ||
            leftSpecialType != rightSpecialType ||
            !IsArithmeticNumericType(leftSpecialType))
        {
            return false;
        }

        var operatorKind = kind switch
        {
            SyntaxKind.PlusToken => BinaryOperatorKind.Addition,
            SyntaxKind.MinusToken => BinaryOperatorKind.Subtraction,
            SyntaxKind.StarToken => BinaryOperatorKind.Multiplication,
            SyntaxKind.SlashToken => BinaryOperatorKind.Division,
            SyntaxKind.PercentToken => BinaryOperatorKind.Modulo,
            _ => BinaryOperatorKind.None
        };

        if (operatorKind == BinaryOperatorKind.None)
            return false;

        op = new BoundBinaryOperator(operatorKind, left, right, left);
        return true;
    }

    private static bool TryLookupPredefinedOperator(
        BinaryOperatorServices compilation,
        SyntaxKind kind,
        TypeSymbol left,
        TypeSymbol right,
        TypeSymbol boolType,
        out BoundBinaryOperator op)
    {
        if (TryLookupBooleanOperator(kind, left, right, boolType, out op))
            return true;

        if (TryLookupShiftOperator(compilation, kind, left, right, out op))
            return true;

        if (!TryApplyBinaryNumericPromotion(compilation, kind, left, right, out var promotedLeft, out var promotedRight))
        {
            op = default!;
            return false;
        }

        var leftSpecialType = promotedLeft.SpecialType;
        var rightSpecialType = promotedRight.SpecialType;
        if (leftSpecialType == SpecialType.None || rightSpecialType == SpecialType.None || leftSpecialType != rightSpecialType)
        {
            op = default!;
            return false;
        }

        switch (kind)
        {
            case SyntaxKind.PlusToken:
                if (IsArithmeticNumericType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.Addition, promotedLeft, promotedRight, promotedLeft);
                    return true;
                }
                break;

            case SyntaxKind.MinusToken:
                if (IsArithmeticNumericType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.Subtraction, promotedLeft, promotedRight, promotedLeft);
                    return true;
                }
                break;

            case SyntaxKind.StarToken:
                if (IsArithmeticNumericType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.Multiplication, promotedLeft, promotedRight, promotedLeft);
                    return true;
                }
                break;

            case SyntaxKind.SlashToken:
                if (IsArithmeticNumericType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.Division, promotedLeft, promotedRight, promotedLeft);
                    return true;
                }
                break;

            case SyntaxKind.PercentToken:
                if (IsArithmeticNumericType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.Modulo, promotedLeft, promotedRight, promotedLeft);
                    return true;
                }
                break;

            case SyntaxKind.EqualsEqualsToken:
                if (IsEqualityComparablePredefinedType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.Equality, promotedLeft, promotedRight, boolType);
                    return true;
                }
                break;

            case SyntaxKind.NotEqualsToken:
                if (IsEqualityComparablePredefinedType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.Inequality, promotedLeft, promotedRight, boolType);
                    return true;
                }
                break;

            case SyntaxKind.GreaterThanToken:
                if (IsOrderedNumericType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.GreaterThan, promotedLeft, promotedRight, boolType);
                    return true;
                }
                break;

            case SyntaxKind.LessThanToken:
                if (IsOrderedNumericType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.LessThan, promotedLeft, promotedRight, boolType);
                    return true;
                }
                break;

            case SyntaxKind.GreaterThanOrEqualsToken:
                if (IsOrderedNumericType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.GreaterThanOrEqual, promotedLeft, promotedRight, boolType);
                    return true;
                }
                break;

            case SyntaxKind.LessThanOrEqualsToken:
                if (IsOrderedNumericType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.LessThanOrEqual, promotedLeft, promotedRight, boolType);
                    return true;
                }
                break;

            case SyntaxKind.AmpersandToken:
                if (IsBitwiseIntegralType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.BitwiseAnd, promotedLeft, promotedRight, promotedLeft);
                    return true;
                }
                break;

            case SyntaxKind.BarToken:
                if (IsBitwiseIntegralType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.BitwiseOr, promotedLeft, promotedRight, promotedLeft);
                    return true;
                }
                break;

            case SyntaxKind.CaretToken:
                if (IsBitwiseIntegralType(leftSpecialType))
                {
                    op = new BoundBinaryOperator(BinaryOperatorKind.BitwiseXor, promotedLeft, promotedRight, promotedLeft);
                    return true;
                }
                break;
        }

        op = default!;
        return false;
    }

    private static bool TryLookupBooleanOperator(
        SyntaxKind kind,
        TypeSymbol left,
        TypeSymbol right,
        TypeSymbol boolType,
        out BoundBinaryOperator op)
    {
        if (left.SpecialType != SpecialType.System_Boolean || right.SpecialType != SpecialType.System_Boolean)
        {
            op = default!;
            return false;
        }

        switch (kind)
        {
            case SyntaxKind.AmpersandToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.BitwiseAnd, boolType, boolType, boolType);
                return true;

            case SyntaxKind.BarToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.BitwiseOr, boolType, boolType, boolType);
                return true;

            case SyntaxKind.CaretToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.BitwiseXor, boolType, boolType, boolType);
                return true;

            case SyntaxKind.AmpersandAmpersandToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.LogicalAnd, boolType, boolType, boolType);
                return true;

            case SyntaxKind.BarBarToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.LogicalOr, boolType, boolType, boolType);
                return true;

            case SyntaxKind.EqualsEqualsToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.Equality, boolType, boolType, boolType);
                return true;

            case SyntaxKind.NotEqualsToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.Inequality, boolType, boolType, boolType);
                return true;
        }

        op = default!;
        return false;
    }

    private static bool RuntimeSelfTypesEnabled(BinaryOperatorServices compilation, SyntaxKind kind, TypeSymbol left, TypeSymbol right, out BoundBinaryOperator op)
    {
        op = default!;
        if (!compilation.HasRuntimeSelfContract || !OperatorFacts.TryGetUserDefinedOperatorInfo(kind, 2, out var info))
            return false;
        foreach (var contract in EnumerateOperatorInterfaceCandidates(left))
            foreach (var method in contract.GetMembers(info.MetadataName).OfType<MethodSymbol>())
            {
                if (!method.IsStatic || !method.IsAbstract || method.Parameters.Length != 2)
                    continue;
                var projected = compilation.ProjectRuntimeSelfOperator(left, method);
                if (projected is null)
                    continue;
                if (!SymbolEqualityComparer.Default.Equals(projected.Parameters[0].Type, left) || !SymbolEqualityComparer.Default.Equals(projected.Parameters[1].Type, right))
                    continue;
                op = new BoundBinaryOperator(GetBinaryOperatorKind(kind), left, right, projected.ReturnType, projected);
                return true;
            }
        return false;
    }

    private static bool TryLookupConstrainedInterfaceOperator(
        SyntaxKind kind,
        TypeSymbol left,
        TypeSymbol right,
        out BoundBinaryOperator op)
    {
        foreach (var candidate in EnumerateOperatorInterfaceCandidates(left))
        {
            if (candidate.TypeArguments.IsDefaultOrEmpty || candidate.TypeArguments.Length != 3)
                continue;

            if (!MatchesConstrainedOperatorOperand(candidate.TypeArguments[0], left) ||
                !MatchesConstrainedOperatorOperand(candidate.TypeArguments[1], right))
            {
                continue;
            }

            if (!TryMatchConstrainedOperator(kind, candidate, out var operatorKind))
                continue;

            if (!OperatorFacts.TryGetUserDefinedOperatorInfo(kind, parameterCount: 2, out var operatorInfo))
                continue;

            var operatorMethod = candidate
                .GetMembers()
                .OfType<MethodSymbol>()
                .FirstOrDefault(method => IsMatchingOperatorMethod(method, operatorInfo.MetadataName));

            if (operatorMethod is null)
                continue;

            op = new BoundBinaryOperator(
                operatorKind,
                left,
                right,
                GetConstrainedOperatorResultType(operatorKind, candidate.TypeArguments[2], left, right),
                operatorMethod);
            return true;
        }

        op = default!;
        return false;
    }

    private static bool TryLookupUserDefinedOperator(
        BinaryOperatorServices compilation,
        SyntaxKind kind,
        TypeSymbol left,
        TypeSymbol right,
        out BoundBinaryOperator op)
    {
        op = default!;

        if (!OperatorFacts.TryGetUserDefinedOperatorInfo(kind, parameterCount: 2, out var operatorInfo))
            return false;

        var seen = new HashSet<MethodSymbol>(SymbolEqualityComparer.Default);

        foreach (var candidate in EnumerateOperatorCandidates(left).Concat(EnumerateOperatorCandidates(right)))
        {
            if (!seen.Add(candidate))
                continue;

            if (!IsMatchingOperatorMethod(candidate, operatorInfo.MetadataName))
                continue;

            var leftParameterType = candidate.Parameters[0].Type;
            var rightParameterType = candidate.Parameters[1].Type;

            var leftConversion = compilation.ClassifyConversion(left, leftParameterType, includeUserDefined: false);
            var rightConversion = compilation.ClassifyConversion(right, rightParameterType, includeUserDefined: false);
            // Applicability cannot insert a conversion that requires an explicit cast.
            if (!leftConversion.Exists || !leftConversion.IsImplicit ||
                !rightConversion.Exists || !rightConversion.IsImplicit)
                continue;

            op = new BoundBinaryOperator(
                GetBinaryOperatorKind(kind),
                leftParameterType,
                rightParameterType,
                candidate.ReturnType,
                candidate);
            return true;
        }

        return false;
    }

    private static IEnumerable<MethodSymbol> EnumerateOperatorCandidates(TypeSymbol type)
    {
        if (type is not NamedTypeSymbol named)
            yield break;

        for (NamedTypeSymbol? current = named; current is not null; current = current.BaseType)
        {
            foreach (var method in current.GetMembers().OfType<MethodSymbol>())
                yield return method;
        }
    }

    private static bool IsMatchingOperatorMethod(MethodSymbol method, string metadataName)
    {
        if (!method.IsStatic || method.Parameters.Length != 2)
            return false;

        return string.Equals(method.MetadataName, metadataName, StringComparison.Ordinal) ||
               string.Equals(method.Name, metadataName, StringComparison.Ordinal);
    }

    private static BinaryOperatorKind GetBinaryOperatorKind(SyntaxKind kind)
        => kind switch
        {
            SyntaxKind.PlusToken => BinaryOperatorKind.Addition,
            SyntaxKind.MinusToken => BinaryOperatorKind.Subtraction,
            SyntaxKind.StarToken => BinaryOperatorKind.Multiplication,
            SyntaxKind.SlashToken => BinaryOperatorKind.Division,
            SyntaxKind.PercentToken => BinaryOperatorKind.Modulo,
            SyntaxKind.EqualsEqualsToken => BinaryOperatorKind.Equality,
            SyntaxKind.NotEqualsToken => BinaryOperatorKind.Inequality,
            SyntaxKind.GreaterThanToken => BinaryOperatorKind.GreaterThan,
            SyntaxKind.LessThanToken => BinaryOperatorKind.LessThan,
            SyntaxKind.GreaterThanOrEqualsToken => BinaryOperatorKind.GreaterThanOrEqual,
            SyntaxKind.LessThanOrEqualsToken => BinaryOperatorKind.LessThanOrEqual,
            SyntaxKind.AmpersandToken => BinaryOperatorKind.BitwiseAnd,
            SyntaxKind.BarToken => BinaryOperatorKind.BitwiseOr,
            SyntaxKind.CaretToken => BinaryOperatorKind.BitwiseXor,
            SyntaxKind.AmpersandAmpersandToken => BinaryOperatorKind.LogicalAnd,
            SyntaxKind.BarBarToken => BinaryOperatorKind.LogicalOr,
            SyntaxKind.LessThanLessThanToken => BinaryOperatorKind.ShiftLeft,
            SyntaxKind.GreaterThanGreaterThanToken => BinaryOperatorKind.ShiftRight,
            SyntaxKind.GreaterThanGreaterThanGreaterThanToken => BinaryOperatorKind.UnsignedShiftRight,
            _ => BinaryOperatorKind.None,
        };

    private static bool TryLookupTypeParameterConstraintOperator(
        SyntaxKind kind,
        TypeSymbol left,
        TypeSymbol right,
        TypeSymbol boolType,
        out BoundBinaryOperator op)
    {
        if (left is not TypeParameterSymbol leftTypeParameter ||
            right is not TypeParameterSymbol rightTypeParameter ||
            !AreEquivalentTypeParameterOperands(leftTypeParameter, rightTypeParameter))
        {
            op = default!;
            return false;
        }

        if (!TryMatchTypeParameterConstraintOperator(kind, leftTypeParameter, out var operatorKind))
        {
            op = default!;
            return false;
        }

        var resultType = operatorKind is BinaryOperatorKind.Equality or
            BinaryOperatorKind.Inequality or
            BinaryOperatorKind.GreaterThan or
            BinaryOperatorKind.LessThan or
            BinaryOperatorKind.GreaterThanOrEqual or
            BinaryOperatorKind.LessThanOrEqual
            ? boolType
            : left;

        op = new BoundBinaryOperator(operatorKind, left, right, resultType);
        return true;
    }

    private static bool TryMatchTypeParameterConstraintOperator(
        SyntaxKind kind,
        TypeParameterSymbol typeParameter,
        out BinaryOperatorKind operatorKind)
    {
        operatorKind = BinaryOperatorKind.None;

        return kind switch
        {
            SyntaxKind.PlusToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "IAdditionOperators") => Set(BinaryOperatorKind.Addition, out operatorKind),
            SyntaxKind.MinusToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "ISubtractionOperators") => Set(BinaryOperatorKind.Subtraction, out operatorKind),
            SyntaxKind.StarToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "IMultiplyOperators") => Set(BinaryOperatorKind.Multiplication, out operatorKind),
            SyntaxKind.SlashToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "IDivisionOperators") => Set(BinaryOperatorKind.Division, out operatorKind),
            SyntaxKind.PercentToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "IModulusOperators") => Set(BinaryOperatorKind.Modulo, out operatorKind),
            SyntaxKind.EqualsEqualsToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "IEqualityOperators") => Set(BinaryOperatorKind.Equality, out operatorKind),
            SyntaxKind.NotEqualsToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "IEqualityOperators") => Set(BinaryOperatorKind.Inequality, out operatorKind),
            SyntaxKind.GreaterThanToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "IComparisonOperators") => Set(BinaryOperatorKind.GreaterThan, out operatorKind),
            SyntaxKind.LessThanToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "IComparisonOperators") => Set(BinaryOperatorKind.LessThan, out operatorKind),
            SyntaxKind.GreaterThanOrEqualsToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "IComparisonOperators") => Set(BinaryOperatorKind.GreaterThanOrEqual, out operatorKind),
            SyntaxKind.LessThanOrEqualsToken when HasTypeParameterOperatorConstraint(typeParameter, "INumber", "IComparisonOperators") => Set(BinaryOperatorKind.LessThanOrEqual, out operatorKind),
            SyntaxKind.AmpersandToken when HasTypeParameterOperatorConstraint(typeParameter, "IBitwiseOperators") => Set(BinaryOperatorKind.BitwiseAnd, out operatorKind),
            SyntaxKind.BarToken when HasTypeParameterOperatorConstraint(typeParameter, "IBitwiseOperators") => Set(BinaryOperatorKind.BitwiseOr, out operatorKind),
            SyntaxKind.CaretToken when HasTypeParameterOperatorConstraint(typeParameter, "IBitwiseOperators") => Set(BinaryOperatorKind.BitwiseXor, out operatorKind),
            SyntaxKind.LessThanLessThanToken when HasTypeParameterOperatorConstraint(typeParameter, "IShiftOperators") => Set(BinaryOperatorKind.ShiftLeft, out operatorKind),
            SyntaxKind.GreaterThanGreaterThanToken when HasTypeParameterOperatorConstraint(typeParameter, "IShiftOperators") => Set(BinaryOperatorKind.ShiftRight, out operatorKind),
            SyntaxKind.GreaterThanGreaterThanGreaterThanToken when HasTypeParameterOperatorConstraint(typeParameter, "IShiftOperators") => Set(BinaryOperatorKind.UnsignedShiftRight, out operatorKind),
            _ => false,
        };

        static bool Set(BinaryOperatorKind value, out BinaryOperatorKind destination)
        {
            destination = value;
            return true;
        }
    }

    private static bool HasTypeParameterOperatorConstraint(
        TypeParameterSymbol typeParameter,
        params string[] interfaceNames)
    {
        foreach (var constraintType in typeParameter.ConstraintTypes)
        {
            if (constraintType is not NamedTypeSymbol namedConstraint)
                continue;

            if (IsMatchingSystemNumericsConstraint(namedConstraint, interfaceNames))
                return true;

            foreach (var interfaceType in namedConstraint.AllInterfaces)
            {
                if (IsMatchingSystemNumericsConstraint(interfaceType, interfaceNames))
                    return true;
            }
        }

        return false;
    }

    private static bool AreEquivalentTypeParameterOperands(
        TypeParameterSymbol left,
        TypeParameterSymbol right)
    {
        if (SymbolEqualityComparer.Default.Equals(left, right))
            return true;

        if (left.MetadataIdentityEquals(right))
            return true;

        return string.Equals(left.Name, right.Name, StringComparison.Ordinal) &&
               left.OwnerKind == right.OwnerKind;
    }

    private static bool IsMatchingSystemNumericsConstraint(NamedTypeSymbol type, string[] interfaceNames)
    {
        var definition = (type.OriginalDefinition as NamedTypeSymbol) ?? type;
        if (!IsNamespace(definition.ContainingNamespace, "System", "Numerics"))
            return false;

        foreach (var interfaceName in interfaceNames)
        {
            if (string.Equals(definition.Name, interfaceName, StringComparison.Ordinal))
                return true;
        }

        return false;
    }

    private static bool TryMatchConstrainedOperator(
        SyntaxKind kind,
        NamedTypeSymbol candidate,
        out BinaryOperatorKind operatorKind)
    {
        operatorKind = BinaryOperatorKind.None;

        switch (kind)
        {
            case SyntaxKind.PlusToken when IsSystemNumericsOperatorInterface(candidate, "IAdditionOperators", 3):
                operatorKind = BinaryOperatorKind.Addition;
                return true;

            case SyntaxKind.MinusToken when IsSystemNumericsOperatorInterface(candidate, "ISubtractionOperators", 3):
                operatorKind = BinaryOperatorKind.Subtraction;
                return true;

            case SyntaxKind.StarToken when IsSystemNumericsOperatorInterface(candidate, "IMultiplyOperators", 3):
                operatorKind = BinaryOperatorKind.Multiplication;
                return true;

            case SyntaxKind.SlashToken when IsSystemNumericsOperatorInterface(candidate, "IDivisionOperators", 3):
                operatorKind = BinaryOperatorKind.Division;
                return true;

            case SyntaxKind.PercentToken when IsSystemNumericsOperatorInterface(candidate, "IModulusOperators", 3):
                operatorKind = BinaryOperatorKind.Modulo;
                return true;

            case SyntaxKind.EqualsEqualsToken when IsSystemNumericsOperatorInterface(candidate, "IEqualityOperators", 3):
                operatorKind = BinaryOperatorKind.Equality;
                return true;

            case SyntaxKind.NotEqualsToken when IsSystemNumericsOperatorInterface(candidate, "IEqualityOperators", 3):
                operatorKind = BinaryOperatorKind.Inequality;
                return true;

            case SyntaxKind.GreaterThanToken when IsSystemNumericsOperatorInterface(candidate, "IComparisonOperators", 3):
                operatorKind = BinaryOperatorKind.GreaterThan;
                return true;

            case SyntaxKind.LessThanToken when IsSystemNumericsOperatorInterface(candidate, "IComparisonOperators", 3):
                operatorKind = BinaryOperatorKind.LessThan;
                return true;

            case SyntaxKind.GreaterThanOrEqualsToken when IsSystemNumericsOperatorInterface(candidate, "IComparisonOperators", 3):
                operatorKind = BinaryOperatorKind.GreaterThanOrEqual;
                return true;

            case SyntaxKind.LessThanOrEqualsToken when IsSystemNumericsOperatorInterface(candidate, "IComparisonOperators", 3):
                operatorKind = BinaryOperatorKind.LessThanOrEqual;
                return true;

            case SyntaxKind.AmpersandToken when IsSystemNumericsOperatorInterface(candidate, "IBitwiseOperators", 3):
                operatorKind = BinaryOperatorKind.BitwiseAnd;
                return true;

            case SyntaxKind.BarToken when IsSystemNumericsOperatorInterface(candidate, "IBitwiseOperators", 3):
                operatorKind = BinaryOperatorKind.BitwiseOr;
                return true;

            case SyntaxKind.CaretToken when IsSystemNumericsOperatorInterface(candidate, "IBitwiseOperators", 3):
                operatorKind = BinaryOperatorKind.BitwiseXor;
                return true;

            case SyntaxKind.LessThanLessThanToken when IsSystemNumericsOperatorInterface(candidate, "IShiftOperators", 3):
                operatorKind = BinaryOperatorKind.ShiftLeft;
                return true;

            case SyntaxKind.GreaterThanGreaterThanGreaterThanToken when IsSystemNumericsOperatorInterface(candidate, "IShiftOperators", 3):
                operatorKind = BinaryOperatorKind.UnsignedShiftRight;
                return true;

            case SyntaxKind.GreaterThanGreaterThanToken when IsSystemNumericsOperatorInterface(candidate, "IShiftOperators", 3):
                operatorKind = BinaryOperatorKind.ShiftRight;
                return true;

            default:
                return false;
        }
    }

    private static bool IsSystemNumericsOperatorInterface(NamedTypeSymbol type, string name, int arity)
    {
        var definition = (type.OriginalDefinition as NamedTypeSymbol) ?? type;
        if (!string.Equals(definition.Name, name, StringComparison.Ordinal) || definition.Arity != arity)
            return false;

        return IsNamespace(definition.ContainingNamespace, "System", "Numerics");
    }

    private static bool IsNamespace(NamespaceSymbol? ns, params string[] segments)
    {
        if (ns is null)
            return false;

        for (int i = segments.Length - 1; i >= 0; i--)
        {
            if (ns.IsGlobalNamespace || !string.Equals(ns.Name, segments[i], StringComparison.Ordinal))
                return false;

            ns = ns.ContainingNamespace;
        }

        return ns is { IsGlobalNamespace: true };
    }

    private static bool MatchesConstrainedOperatorOperand(TypeSymbol candidateOperand, TypeSymbol actualOperand)
    {
        if (SymbolEqualityComparer.Default.Equals(candidateOperand, actualOperand))
            return true;

        if (candidateOperand.MetadataIdentityEquals(actualOperand))
            return true;

        return candidateOperand is TypeParameterSymbol && actualOperand is TypeParameterSymbol;
    }

    private static TypeSymbol GetConstrainedOperatorResultType(
        BinaryOperatorKind operatorKind,
        TypeSymbol candidateResult,
        TypeSymbol left,
        TypeSymbol right)
    {
        if (operatorKind is BinaryOperatorKind.Equality or
            BinaryOperatorKind.Inequality or
            BinaryOperatorKind.GreaterThan or
            BinaryOperatorKind.LessThan or
            BinaryOperatorKind.GreaterThanOrEqual or
            BinaryOperatorKind.LessThanOrEqual)
        {
            return candidateResult;
        }

        if (MatchesConstrainedOperatorOperand(candidateResult, left))
            return left;

        if (MatchesConstrainedOperatorOperand(candidateResult, right))
            return right;

        return candidateResult;
    }

    private static System.Collections.Generic.IEnumerable<NamedTypeSymbol> EnumerateOperatorInterfaceCandidates(TypeSymbol type)
    {
        if (type is NamedTypeSymbol namedType)
        {
            yield return namedType;

            foreach (var interfaceType in namedType.AllInterfaces)
                yield return interfaceType;

            yield break;
        }

        if (type is TypeParameterSymbol typeParameter)
        {
            foreach (var interfaceType in typeParameter.AllInterfaces)
                yield return interfaceType;
        }
    }

    private static bool TryLookupShiftOperator(
        BinaryOperatorServices compilation,
        SyntaxKind kind,
        TypeSymbol left,
        TypeSymbol right,
        out BoundBinaryOperator op)
    {
        if (kind is not (SyntaxKind.LessThanLessThanToken or SyntaxKind.GreaterThanGreaterThanToken or SyntaxKind.GreaterThanGreaterThanGreaterThanToken))
        {
            op = default!;
            return false;
        }

        if (!TryPromoteShiftLeftOperand(compilation, left, out var promotedLeft) ||
            !TryPromoteShiftRightOperand(compilation, right, out var promotedRight))
        {
            op = default!;
            return false;
        }

        op = new BoundBinaryOperator(
            kind == SyntaxKind.LessThanLessThanToken ? BinaryOperatorKind.ShiftLeft :
                kind == SyntaxKind.GreaterThanGreaterThanGreaterThanToken ? BinaryOperatorKind.UnsignedShiftRight : BinaryOperatorKind.ShiftRight,
            promotedLeft,
            promotedRight,
            promotedLeft);
        return true;
    }

    private static bool TryCreatePointerArithmetic(
        SyntaxKind kind,
        TypeSymbol left,
        TypeSymbol right,
        TypeSymbol nativeIntType,
        out BoundBinaryOperator op)
    {
        var leftPointer = left as PointerTypeSymbol;
        var rightPointer = right as PointerTypeSymbol;

        if (kind == SyntaxKind.PlusToken)
        {
            if (leftPointer is not null && IsIntegralType(right))
            {
                op = new BoundBinaryOperator(BinaryOperatorKind.Addition, left, right, left);
                return true;
            }

            if (rightPointer is not null && IsIntegralType(left))
            {
                op = new BoundBinaryOperator(BinaryOperatorKind.Addition, left, right, right);
                return true;
            }
        }

        if (kind == SyntaxKind.MinusToken)
        {
            if (leftPointer is not null && IsIntegralType(right))
            {
                op = new BoundBinaryOperator(BinaryOperatorKind.Subtraction, left, right, left);
                return true;
            }

            if (leftPointer is not null &&
                rightPointer is not null &&
                SymbolEqualityComparer.Default.Equals(leftPointer.PointedAtType, rightPointer.PointedAtType))
            {
                op = new BoundBinaryOperator(BinaryOperatorKind.Subtraction, left, right, nativeIntType);
                return true;
            }
        }

        op = new BoundBinaryOperator(BinaryOperatorKind.None, left, right, left);
        return false;
    }

    private static TypeSymbol UnwrapLiteralType(TypeSymbol type)
        => type is ILiteralTypeInfo literal ? literal.UnderlyingType ?? type : type;

    private static bool IsIntegralType(TypeSymbol type)
    {
        if (type is ILiteralTypeInfo literal)
            type = literal.UnderlyingType;

        return type.SpecialType switch
        {
            SpecialType.System_SByte => true,
            SpecialType.System_Byte => true,
            SpecialType.System_Int16 => true,
            SpecialType.System_UInt16 => true,
            SpecialType.System_Int32 => true,
            SpecialType.System_UInt32 => true,
            SpecialType.System_Int64 => true,
            SpecialType.System_UInt64 => true,
            SpecialType.System_Char => true,
            SpecialType.System_IntPtr => true,
            SpecialType.System_UIntPtr => true,
            _ => false,
        };
    }

    private static bool TryApplyBinaryNumericPromotion(
        BinaryOperatorServices compilation,
        SyntaxKind kind,
        TypeSymbol left,
        TypeSymbol right,
        out TypeSymbol promotedLeft,
        out TypeSymbol promotedRight)
    {
        promotedLeft = left;
        promotedRight = right;

        if (!IsNumericPromotionOperator(kind))
            return false;

        left = UnwrapLiteralType(left);
        right = UnwrapLiteralType(right);

        if (left.SpecialType == right.SpecialType &&
            left.SpecialType is SpecialType.System_IntPtr or SpecialType.System_UIntPtr)
        {
            promotedLeft = left;
            promotedRight = right;
            return true;
        }

        if (!IsSupportedPredefinedNumericType(left.SpecialType) || !IsSupportedPredefinedNumericType(right.SpecialType))
            return false;

        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var longType = compilation.GetSpecialType(SpecialType.System_Int64);
        var uintType = compilation.GetSpecialType(SpecialType.System_UInt32);
        var ulongType = compilation.GetSpecialType(SpecialType.System_UInt64);
        var floatType = compilation.GetSpecialType(SpecialType.System_Single);
        var doubleType = compilation.GetSpecialType(SpecialType.System_Double);
        var decimalType = compilation.GetSpecialType(SpecialType.System_Decimal);

        var leftSpecialType = left.SpecialType;
        var rightSpecialType = right.SpecialType;

        if (leftSpecialType == SpecialType.System_Decimal || rightSpecialType == SpecialType.System_Decimal)
        {
            if (leftSpecialType is SpecialType.System_Single or SpecialType.System_Double ||
                rightSpecialType is SpecialType.System_Single or SpecialType.System_Double)
            {
                return false;
            }

            promotedLeft = decimalType;
            promotedRight = decimalType;
            return true;
        }

        if (leftSpecialType == SpecialType.System_Double || rightSpecialType == SpecialType.System_Double)
        {
            promotedLeft = doubleType;
            promotedRight = doubleType;
            return true;
        }

        if (leftSpecialType == SpecialType.System_Single || rightSpecialType == SpecialType.System_Single)
        {
            promotedLeft = floatType;
            promotedRight = floatType;
            return true;
        }

        if (leftSpecialType == SpecialType.System_UInt64 || rightSpecialType == SpecialType.System_UInt64)
        {
            if (IsSignedIntegralType(leftSpecialType) || IsSignedIntegralType(rightSpecialType))
                return false;

            promotedLeft = ulongType;
            promotedRight = ulongType;
            return true;
        }

        if (leftSpecialType == SpecialType.System_Int64 || rightSpecialType == SpecialType.System_Int64)
        {
            promotedLeft = longType;
            promotedRight = longType;
            return true;
        }

        if (leftSpecialType == SpecialType.System_UInt32 || rightSpecialType == SpecialType.System_UInt32)
        {
            if (leftSpecialType is SpecialType.System_Int32 or SpecialType.System_Int16 or SpecialType.System_SByte ||
                rightSpecialType is SpecialType.System_Int32 or SpecialType.System_Int16 or SpecialType.System_SByte)
            {
                promotedLeft = longType;
                promotedRight = longType;
                return true;
            }

            promotedLeft = uintType;
            promotedRight = uintType;
            return true;
        }

        promotedLeft = intType;
        promotedRight = intType;
        return true;
    }

    private static bool IsNumericPromotionOperator(SyntaxKind kind)
    {
        return kind switch
        {
            SyntaxKind.PlusToken => true,
            SyntaxKind.MinusToken => true,
            SyntaxKind.StarToken => true,
            SyntaxKind.SlashToken => true,
            SyntaxKind.PercentToken => true,
            SyntaxKind.AmpersandToken => true,
            SyntaxKind.BarToken => true,
            SyntaxKind.CaretToken => true,

            SyntaxKind.EqualsEqualsToken => true,
            SyntaxKind.NotEqualsToken => true,

            SyntaxKind.GreaterThanToken => true,
            SyntaxKind.LessThanToken => true,
            SyntaxKind.GreaterThanOrEqualsToken => true,
            SyntaxKind.LessThanOrEqualsToken => true,

            _ => false,
        };
    }

    private static bool TryPromoteShiftLeftOperand(BinaryOperatorServices compilation, TypeSymbol type, out TypeSymbol promotedType)
    {
        type = UnwrapLiteralType(type);
        switch (type.SpecialType)
        {
            case SpecialType.System_SByte:
            case SpecialType.System_Byte:
            case SpecialType.System_Int16:
            case SpecialType.System_UInt16:
            case SpecialType.System_Int32:
            case SpecialType.System_Char:
                promotedType = compilation.GetSpecialType(SpecialType.System_Int32);
                return true;

            case SpecialType.System_UInt32:
            case SpecialType.System_Int64:
            case SpecialType.System_UInt64:
                promotedType = type;
                return true;

            default:
                promotedType = default!;
                return false;
        }
    }

    private static bool TryPromoteShiftRightOperand(BinaryOperatorServices compilation, TypeSymbol type, out TypeSymbol promotedType)
    {
        type = UnwrapLiteralType(type);
        switch (type.SpecialType)
        {
            case SpecialType.System_SByte:
            case SpecialType.System_Byte:
            case SpecialType.System_Int16:
            case SpecialType.System_UInt16:
            case SpecialType.System_Int32:
            case SpecialType.System_Char:
                promotedType = compilation.GetSpecialType(SpecialType.System_Int32);
                return true;

            default:
                promotedType = default!;
                return false;
        }
    }

    private static bool IsSupportedPredefinedNumericType(SpecialType specialType)
    {
        return specialType switch
        {
            SpecialType.System_SByte => true,
            SpecialType.System_Byte => true,
            SpecialType.System_Int16 => true,
            SpecialType.System_UInt16 => true,
            SpecialType.System_Int32 => true,
            SpecialType.System_UInt32 => true,
            SpecialType.System_Int64 => true,
            SpecialType.System_UInt64 => true,
            SpecialType.System_Char => true,
            SpecialType.System_Single => true,
            SpecialType.System_Double => true,
            SpecialType.System_Decimal => true,
            _ => false,
        };
    }

    private static bool IsSignedIntegralType(SpecialType specialType)
    {
        return specialType switch
        {
            SpecialType.System_SByte => true,
            SpecialType.System_Int16 => true,
            SpecialType.System_Int32 => true,
            SpecialType.System_Int64 => true,
            _ => false,
        };
    }

    private static bool IsArithmeticNumericType(SpecialType specialType)
    {
        return IsBitwiseIntegralType(specialType) ||
               specialType is SpecialType.System_Single or SpecialType.System_Double or SpecialType.System_Decimal;
    }

    private static bool IsOrderedNumericType(SpecialType specialType)
    {
        return IsArithmeticNumericType(specialType);
    }

    private static bool IsEqualityComparablePredefinedType(SpecialType specialType)
    {
        return specialType == SpecialType.System_Boolean ||
               IsArithmeticNumericType(specialType);
    }

    private static bool IsBitwiseIntegralType(SpecialType specialType)
    {
        return specialType switch
        {
            SpecialType.System_Int32 => true,
            SpecialType.System_UInt32 => true,
            SpecialType.System_Int64 => true,
            SpecialType.System_UInt64 => true,
            SpecialType.System_IntPtr => true,
            SpecialType.System_UIntPtr => true,
            _ => false,
        };
    }

    private static bool MatchesSyntaxKind(SyntaxKind kind, BinaryOperatorKind operatorKind)
    {
        return kind switch
        {
            SyntaxKind.PlusToken => operatorKind == BinaryOperatorKind.Addition,
            SyntaxKind.MinusToken => operatorKind == BinaryOperatorKind.Subtraction,
            SyntaxKind.StarToken => operatorKind == BinaryOperatorKind.Multiplication,
            SyntaxKind.SlashToken => operatorKind == BinaryOperatorKind.Division,
            SyntaxKind.PercentToken => operatorKind == BinaryOperatorKind.Modulo,
            SyntaxKind.EqualsEqualsToken => operatorKind == BinaryOperatorKind.Equality,
            SyntaxKind.NotEqualsToken => operatorKind == BinaryOperatorKind.Inequality,
            SyntaxKind.GreaterThanToken => operatorKind == BinaryOperatorKind.GreaterThan,
            SyntaxKind.LessThanToken => operatorKind == BinaryOperatorKind.LessThan,
            SyntaxKind.GreaterThanOrEqualsToken => operatorKind == BinaryOperatorKind.GreaterThanOrEqual,
            SyntaxKind.LessThanOrEqualsToken => operatorKind == BinaryOperatorKind.LessThanOrEqual,
            SyntaxKind.AmpersandToken => operatorKind == BinaryOperatorKind.BitwiseAnd,
            SyntaxKind.BarToken => operatorKind == BinaryOperatorKind.BitwiseOr,
            SyntaxKind.CaretToken => operatorKind == BinaryOperatorKind.BitwiseXor,
            SyntaxKind.AmpersandAmpersandToken => operatorKind == BinaryOperatorKind.LogicalAnd,
            SyntaxKind.BarBarToken => operatorKind == BinaryOperatorKind.LogicalOr,
            SyntaxKind.LessThanLessThanToken => operatorKind == BinaryOperatorKind.ShiftLeft,
            SyntaxKind.GreaterThanGreaterThanToken => operatorKind == BinaryOperatorKind.ShiftRight,
            SyntaxKind.GreaterThanGreaterThanGreaterThanToken => operatorKind == BinaryOperatorKind.UnsignedShiftRight,
            _ => false,
        };
    }

    private static bool TypesMatchForBuiltInOperator(TypeSymbol expected, TypeSymbol actual)
    {
        if (SymbolEqualityComparer.Default.Equals(expected, actual))
            return true;

        return expected.SpecialType != SpecialType.None &&
            actual.SpecialType == expected.SpecialType;
    }

    private static bool AreEquivalentEnumTypes(TypeSymbol left, TypeSymbol right)
    {
        if (left is not NamedTypeSymbol leftNamed || right is not NamedTypeSymbol rightNamed ||
            !(leftNamed.TypeKind == TypeKind.Enum || leftNamed.EnumUnderlyingType is not null) ||
            !(rightNamed.TypeKind == TypeKind.Enum || rightNamed.EnumUnderlyingType is not null))
            return false;

        if (SymbolEqualityComparer.Default.Equals(left, right) || left.MetadataIdentityEquals(right))
            return true;

        return string.Equals(leftNamed.MetadataName, rightNamed.MetadataName, StringComparison.Ordinal) &&
            string.Equals(leftNamed.ContainingNamespace?.ToDisplayString(), rightNamed.ContainingNamespace?.ToDisplayString(), StringComparison.Ordinal) &&
            leftNamed.EnumUnderlyingType?.SpecialType == rightNamed.EnumUnderlyingType?.SpecialType;
    }

    internal static bool TryCreateEnumLikeOperator(
        BinaryOperatorServices compilation,
        SyntaxKind kind,
        TypeSymbol left,
        TypeSymbol right,
        out BoundBinaryOperator op)
    {
        op = null!;

        if (!AreEquivalentEnumTypes(left, right))
            return false;

        var boolType = compilation.GetSpecialType(SpecialType.System_Boolean);
        switch (kind)
        {
            case SyntaxKind.EqualsEqualsToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.Equality, left, right, boolType);
                return true;
            case SyntaxKind.NotEqualsToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.Inequality, left, right, boolType);
                return true;
            case SyntaxKind.LessThanToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.LessThan, left, right, boolType);
                return true;
            case SyntaxKind.LessThanOrEqualsToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.LessThanOrEqual, left, right, boolType);
                return true;
            case SyntaxKind.GreaterThanToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.GreaterThan, left, right, boolType);
                return true;
            case SyntaxKind.GreaterThanOrEqualsToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.GreaterThanOrEqual, left, right, boolType);
                return true;
            case SyntaxKind.AmpersandToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.BitwiseAnd, left, right, left);
                return true;
            case SyntaxKind.BarToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.BitwiseOr, left, right, left);
                return true;
            case SyntaxKind.CaretToken:
                op = new BoundBinaryOperator(BinaryOperatorKind.BitwiseXor, left, right, left);
                return true;
            default:
                return false;
        }
    }
}

[Flags]
internal enum BinaryOperatorKind
{
    None = 0,
    Addition,
    Subtraction,
    Multiplication,
    Division,
    Equality,
    Inequality,
    GreaterThan,
    LessThan,
    GreaterThanOrEqual,
    LessThanOrEqual,
    Modulo,
    BitwiseAnd,
    BitwiseOr,
    BitwiseXor,
    LogicalAnd,
    LogicalOr,
    StringConcatenation,

    ShiftLeft,
    ShiftRight,
    UnsignedShiftRight,


    Lifted = 1 << 8,
    Checked = 1 << 9,
}
