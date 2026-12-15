using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : MutationBindingServices
{
    TypeSymbol MutationBindingServices.NullType => Compilation.NullTypeSymbol;
    TypeSymbol MutationBindingServices.BooleanType => Compilation.GetSpecialType(SpecialType.System_Boolean);

    LocalSymbol MutationBindingServices.CreateLocation(TypeSymbol type, SyntaxNode syntax)
        => CreateTempLocal("mutationLocation", type, syntax);

    private BoundExpression StabilizeMutation(BoundExpression result, BoundExpression target, SyntaxNode syntax)
        => MutationBinding.Stabilize(this, result, target, syntax);

    private BoundExpression GuardNullCoalescingAssignment(BoundExpression expression, SyntaxNode syntax)
        => MutationBinding.GuardNullCoalescingAssignment(this, expression, syntax);
}
