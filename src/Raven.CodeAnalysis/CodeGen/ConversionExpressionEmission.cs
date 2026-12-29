using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ConversionExpressionEmission
{
    internal static void Emit(ExpressionGenerator host, BoundConversionExpression node)
    {
        var source = node.Expression.Type!;
        var conversion = node.Conversion;
        // A null reference alone does not carry the generic stack type at a join or return.
        if (source.TypeKind == TypeKind.Null && !conversion.IsUserDefined &&
            node.Type!.GetNonNullableType() is TypeParameterSymbol)
        {
            if (node.Expression is not BoundLiteralExpression)
            {
                host.EmitRequiredValue(node.Expression);
                host.ILGenerator.Emit(OpCodes.Pop);
            }
            host.EmitDefaultValue(node.Type!);
            return;
        }

        if (node.Expression is BoundTypeExpression)
        {
            var candidate = conversion.IsUserDefined && conversion.MethodSymbol is { Parameters.Length: 1 } method
                ? method.Parameters[0].Type : source;
            if (TryEmitEmptyCase(host, candidate))
            {
                host.EmitConversion(candidate, node.Type!, conversion, node.IsChecked);
                return;
            }
        }

        host.EmitRequiredValue(node.Expression);
        host.EmitConversion(source, node.Type!, conversion, node.IsChecked);
    }

    internal static void EmitAs(ExpressionGenerator host, BoundAsExpression node)
    {
        host.EmitRequiredValue(node.Expression);
        var target = host.ResolveClrType(node.Type!);
        host.ILGenerator.Emit(OpCodes.Isinst, target);

        // Restore the generic stack type before joining a path that produces T directly.
        if (target.IsGenericParameter && node.Type!.GetNonNullableType().IsReferenceType)
            host.ILGenerator.Emit(OpCodes.Unbox_Any, target);
    }

    internal static bool TryEmitEmptyCase(ExpressionGenerator host, TypeSymbol type)
    {
        if (type is not NamedTypeSymbol named ||
            (named.TryGetUnionCase() is null && named.ContainingType?.TryGetUnion() is null) ||
            UnionLowering.TryCreateEmpty(named) is not { } creation)
            return false;

        ObjectCreationEmission.Emit(host, creation);
        return true;
    }

    // Fallback for trees that reach emission before case lowering.
    internal static void EmitCase(ExpressionGenerator host, BoundUnionCaseExpression node)
        => ObjectCreationEmission.Emit(host, UnionLowering.CreateCase(node, visitor: null));
}
