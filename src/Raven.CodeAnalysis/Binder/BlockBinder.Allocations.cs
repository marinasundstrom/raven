using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : AllocationServices
{
    TypeSymbol AllocationServices.BindAllocationType(TypeSyntax syntax) => BindTypeSyntaxAndReport(syntax);
    TypeSymbol AllocationServices.CountType => Compilation.GetSpecialType(SpecialType.System_Int32);
    Conversion AllocationServices.CountConversion(TypeSymbol source, TypeSymbol target, bool includeUserDefined)
        => Compilation.ClassifyConversion(source, target, includeUserDefined: includeUserDefined);
    BoundExpression AllocationServices.ConvertLength(BoundExpression length, TypeSymbol target, Conversion conversion, ExpressionSyntax syntax)
        => ApplyConversion(length, target, conversion, syntax);
    void AllocationServices.InvalidLength(TypeSymbol source, TypeSymbol target, ExpressionSyntax syntax)
        => ReportCannotConvertFromTypeToType(source, target, syntax.GetLocation());
    ArrayTypeSymbol AllocationServices.SizedArray(TypeSymbol element, int length)
        => (ArrayTypeSymbol)Compilation.CreateArrayTypeSymbol(element, fixedLength: length);
    TypeSymbol? AllocationServices.AllocationTarget(StackAllocExpressionSyntax syntax) => GetTargetType(syntax);
    TypeSymbol? AllocationServices.SpanElement(TypeSymbol? target) => Compilation.SpanElement(target);
    TypeSymbol? AllocationServices.StackSpan(TypeSymbol element) => Compilation.StackSpan(element);
    TypeSymbol AllocationServices.Pointer(TypeSymbol element) => Compilation.CreatePointerTypeForTarget(element);
    bool AllocationServices.UnsafeAllowed => IsUnsafeEnabled;
    BoundErrorExpression AllocationServices.InvalidAllocation(BoundExpressionReason reason) => ErrorExpression(reason: reason);
}
