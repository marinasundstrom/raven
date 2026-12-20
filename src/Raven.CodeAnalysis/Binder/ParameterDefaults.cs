using System;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class ParameterDefaults
{
    internal readonly record struct Evaluation(bool HasExplicitDefaultValue, object? ExplicitDefaultValue);

    internal static bool IsVarParamsSyntax(ParameterSyntax parameterSyntax)
        => parameterSyntax.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken ||
           parameterSyntax.ParamsKeyword.Kind == SyntaxKind.ParamsKeyword;

    internal static Evaluation Process(ParameterSyntax parameterSyntax, TypeSymbol parameterType,
        string parameterName, DiagnosticBag diagnostics, ref bool seenOptionalParameter, Binder? context = null)
    {
        if (parameterSyntax.DefaultValue is not { } clause)
        {
            if (seenOptionalParameter && !IsVarParamsSyntax(parameterSyntax))
                diagnostics.ReportOptionalParameterMustBeTrailing(parameterName, parameterSyntax.Identifier.GetLocation());
            return default;
        }

        seenOptionalParameter = true;
        return Evaluate(clause, parameterType, context, diagnostics, parameterName);
    }

    internal static Evaluation Process(EqualsValueClauseSyntax? defaultValue, TypeSymbol parameterType,
        string parameterName, Location parameterLocation, DiagnosticBag diagnostics,
        ref bool seenOptionalParameter, bool requireTrailingOptional = true, Binder? context = null)
    {
        if (defaultValue is null)
        {
            if (requireTrailingOptional && seenOptionalParameter)
                diagnostics.ReportOptionalParameterMustBeTrailing(parameterName, parameterLocation);
            return default;
        }

        seenOptionalParameter = true;
        return Evaluate(defaultValue, parameterType, context, diagnostics, parameterName);
    }

    internal static Evaluation Evaluate(EqualsValueClauseSyntax? clause, TypeSymbol parameterType, Binder? context = null,
        DiagnosticBag? diagnostics = null, string? parameterName = null)
    {
        if (clause is null)
            return default;

        var expression = clause.Value;
        if (expression is DefaultExpressionSyntax)
            return new(true, CreateParameterTypeDefaultValue(parameterType));

        if (TryEvaluateOptionNoneDefault(expression, parameterType, out var none))
            return new(true, none);

        if (TryEvaluateTargetTypedEnumDefault(expression, parameterType, out var member))
            return new(true, member);

        object? rawValue;
        bool constant;
        if (context is null)
        {
            constant = ConstantValueEvaluator.TryEvaluate(expression, out rawValue);
        }
        else
        {
            var binder = new BlockBinder(context.ContainingSymbol ?? parameterType, context);
            var bound = binder.BindExpression(expression);
            var arithmeticError = false;
            foreach (var diagnostic in binder.Diagnostics.AsEnumerable())
            {
                if (diagnostic.Id is "RAV0374" or "RAV0375")
                {
                    diagnostics?.Report(diagnostic);
                    arithmeticError = true;
                }
            }

            if (bound is BoundErrorExpression && arithmeticError)
                return default;

            rawValue = null;
            constant = bound is not BoundErrorExpression && binder.TryEvaluateConstant(bound, expression, out rawValue);
        }

        if (!constant)
        {
            diagnostics?.ReportParameterDefaultValueMustBeConstant(parameterName, expression.GetLocation());
            return default;
        }

        if (ConstantValueEvaluator.TryConvert(parameterType, rawValue, out var converted))
            return new(true, converted);

        if (parameterType.TypeKind != TypeKind.Error)
            diagnostics?.ReportParameterDefaultValueCannotConvert(parameterName,
                parameterType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), expression.GetLocation());
        return default;
    }

    private static bool TryEvaluateOptionNoneDefault(
        ExpressionSyntax expression,
        TypeSymbol parameterType,
        out object? value)
    {
        value = null;

        if (expression is not MemberBindingExpressionSyntax { Name.Identifier.ValueText: OptionalFacts.NoneCaseName })
            return false;

        parameterType = UnwrapParameterDefaultType(parameterType);
        if (parameterType is not NamedTypeSymbol { Name: OptionalFacts.TypeName, Arity: 1 } optionType ||
            optionType.ContainingNamespace?.ToMetadataName() != "System" ||
            optionType.TryGetUnion() is null)
        {
            return false;
        }

        value = OptionNoneParameterDefaultValue.Instance;
        return true;
    }

    private static bool TryEvaluateTargetTypedEnumDefault(
        ExpressionSyntax expression,
        TypeSymbol parameterType,
        out object? value)
    {
        value = null;

        if (expression is not MemberBindingExpressionSyntax memberBinding ||
            GetParameterDefaultEnumType(parameterType) is not { } enumType)
            return false;

        var memberName = memberBinding.Name.Identifier.ValueText;
        if (string.IsNullOrEmpty(memberName))
            return false;

        var field = enumType.GetMembers(memberName)
            .OfType<FieldSymbol>()
            .FirstOrDefault(static field => field.IsConst && field.ContainingType?.TypeKind == TypeKind.Enum);
        if (field is null)
            return false;

        return ConstantValueEvaluator.TryConvert(parameterType, field.GetConstantValue(), out value);
    }

    private static NamedTypeSymbol? GetParameterDefaultEnumType(TypeSymbol parameterType)
    {
        parameterType = UnwrapParameterDefaultType(parameterType);

        if (parameterType is NullableTypeSymbol nullableType)
            parameterType = UnwrapParameterDefaultType(nullableType.UnderlyingType);

        return parameterType is NamedTypeSymbol { TypeKind: TypeKind.Enum } enumType
            ? enumType
            : null;
    }

    private static TypeSymbol UnwrapParameterDefaultType(TypeSymbol type)
    {
        while (true)
        {
            if (type.IsAlias && type.UnderlyingSymbol is TypeSymbol alias)
            {
                type = alias;
                continue;
            }

            if (type is LiteralTypeSymbol literal)
            {
                type = literal.UnderlyingType;
                continue;
            }

            return type;
        }
    }

    private static object? CreateParameterTypeDefaultValue(TypeSymbol parameterType)
    {
        if (parameterType.TypeKind == TypeKind.Error)
            return null;

        parameterType = UnwrapParameterDefaultType(parameterType);
        if (parameterType is NamedTypeSymbol { TypeKind: TypeKind.Enum } enumType)
            return ConstantValueEvaluator.TryConvert(enumType, 0, out var zero) ? zero : null;

        if (parameterType is NullableTypeSymbol)
            return null;

        if (!parameterType.IsValueType)
            return null;

        return parameterType.SpecialType switch
        {
            SpecialType.System_Boolean => false,
            SpecialType.System_Char => '\0',
            SpecialType.System_SByte => (sbyte)0,
            SpecialType.System_Byte => (byte)0,
            SpecialType.System_Int16 => (short)0,
            SpecialType.System_UInt16 => (ushort)0,
            SpecialType.System_Int32 => 0,
            SpecialType.System_UInt32 => 0u,
            SpecialType.System_Int64 => 0L,
            SpecialType.System_UInt64 => 0UL,
            SpecialType.System_Single => 0f,
            SpecialType.System_Double => 0d,
            SpecialType.System_Decimal => 0m,
            SpecialType.System_DateTime => default(DateTime),
            _ => null
        };
    }
}
