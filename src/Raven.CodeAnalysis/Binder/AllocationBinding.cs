using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface AllocationServices : CheckedBindingServices
{
    TypeSymbol BindAllocationType(TypeSyntax syntax);
    TypeSymbol CountType { get; }
    Conversion CountConversion(TypeSymbol source, TypeSymbol target, bool includeUserDefined);
    BoundExpression ConvertLength(BoundExpression length, TypeSymbol target, Conversion conversion, ExpressionSyntax syntax);
    void InvalidLength(TypeSymbol source, TypeSymbol target, ExpressionSyntax syntax);
    ArrayTypeSymbol SizedArray(TypeSymbol element, int length);
    TypeSymbol? AllocationTarget(StackAllocExpressionSyntax syntax);
    TypeSymbol? SpanElement(TypeSymbol? target);
    TypeSymbol? StackSpan(TypeSymbol element);
    TypeSymbol Pointer(TypeSymbol element);
    bool UnsafeAllowed { get; }
    BoundErrorExpression InvalidAllocation(BoundExpressionReason reason);
}

internal static class AllocationBinding
{
    internal static BoundExpression BindArray(AllocationServices host, DiagnosticBag diagnostics,
        InvocationExpressionSyntax syntax, ArrayTypeSyntax arraySyntax)
    {
        var type = host.BindAllocationType(arraySyntax);
        if (type is not ArrayTypeSymbol array || type.ContainsErrorType())
            return host.InvalidAllocation(BoundExpressionReason.TypeMismatch);

        var arguments = syntax.ArgumentList.Arguments;
        if (arguments.Count != 1 || syntax.Initializer is not null ||
            arguments[0].NameColon is { Name.Identifier.ValueText: not "count" } ||
            arguments[0].DotDotDotToken.Kind != SyntaxKind.None || arguments[0].RefKindKeyword.Kind != SyntaxKind.None)
        {
            diagnostics.ReportNoOverloadForMethod("array constructor", type.ToDisplayString(), arguments.Count, syntax.GetLocation());
            return host.InvalidAllocation(BoundExpressionReason.ArgumentBindingFailed);
        }

        var argument = arguments[0].Expression;
        var integer = host.CountType;
        var length = host.Operand(argument, integer);
        if (length.Type is not { } source)
            return host.InvalidAllocation(BoundExpressionReason.TypeMismatch);
        var conversion = host.CountConversion(source, integer, includeUserDefined: true);
        if (!conversion.Exists || !conversion.IsImplicit)
        {
            host.InvalidLength(source, integer, argument);
            return host.InvalidAllocation(BoundExpressionReason.TypeMismatch);
        }

        if (ConstantCount(host, length, argument) is int value)
        {
            if (value < 0)
            {
                diagnostics.ReportArrayLengthCannotBeNegative(argument.GetLocation());
                return host.InvalidAllocation(BoundExpressionReason.ArgumentBindingFailed);
            }
            array = host.SizedArray(array.ElementType, value);
        }

        return new BoundArrayCreationExpression(array, host.ConvertLength(length, integer, conversion, argument));
    }

    private static int? ConstantCount(AllocationServices host, BoundExpression count, ExpressionSyntax syntax)
        => CheckedBinding.TryEvaluateConstant(host, count, syntax, out var value) && value is int number ? number : null;

    internal static BoundExpression BindStack(AllocationServices host, DiagnosticBag diagnostics, StackAllocExpressionSyntax syntax)
    {
        var element = host.BindAllocationType(syntax.ElementType);
        if (element.TypeKind == TypeKind.Error)
            return host.InvalidAllocation(BoundExpressionReason.OtherError);
        if (!IsUnmanaged(element))
        {
            diagnostics.ReportStackAllocElementTypeMustBeUnmanaged(element.ToDisplayString(), syntax.ElementType.GetLocation());
            return host.InvalidAllocation(BoundExpressionReason.OtherError);
        }

        var integer = host.CountType;
        var count = host.Operand(syntax.Count, integer);
        if (count.Type is not { } source)
            return host.InvalidAllocation(BoundExpressionReason.OtherError);
        var conversion = host.CountConversion(source, integer, includeUserDefined: false);
        if (!conversion.Exists || !conversion.IsImplicit)
        {
            diagnostics.ReportStackAllocCountMustBeInteger(source.ToDisplayString(), syntax.Count.GetLocation());
            return host.InvalidAllocation(BoundExpressionReason.OtherError);
        }
        if (!conversion.IsIdentity)
            count = new BoundConversionExpression(count, integer, conversion);

        if (ConstantCount(host, count, syntax.Count) is < 0)
        {
            diagnostics.ReportStackAllocCountCannotBeNegative(syntax.Count.GetLocation());
            return host.InvalidAllocation(BoundExpressionReason.OtherError);
        }

        var target = host.AllocationTarget(syntax);
        var allocation = target is PointerTypeSymbol pointer && SymbolEqualityComparer.Default.Equals(pointer.PointedAtType, element)
            ? pointer : host.SpanElement(target) is { } item && SymbolEqualityComparer.Default.Equals(item, element)
                ? target! : host.StackSpan(element) ?? host.Pointer(element);
        if (allocation is PointerTypeSymbol && !host.UnsafeAllowed)
        {
            diagnostics.ReportPointerOperationRequiresUnsafe(syntax.GetLocation());
            return host.InvalidAllocation(BoundExpressionReason.OtherError);
        }
        return new BoundStackAllocExpression(element, count, allocation);
    }

    private static bool IsUnmanaged(TypeSymbol type, HashSet<TypeSymbol>? active = null)
    {
        if (type.TypeKind is TypeKind.Pointer or TypeKind.Enum)
            return true;
        if (type.SpecialType != SpecialType.None)
            return type.IsValueType;
        if (type is not NamedTypeSymbol { IsValueType: true } named)
            return false;

        active ??= new HashSet<TypeSymbol>(SymbolEqualityComparer.Default);
        if (!active.Add(named))
            return false;
        foreach (var member in named.GetMembers())
        {
            if (member is FieldSymbol { IsStatic: false } field && !IsUnmanaged(field.Type, active))
                return false;
        }
        active.Remove(named);
        return true;
    }
}
