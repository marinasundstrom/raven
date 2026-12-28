using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : InvocationCalleeServices
{
    private BoundExpression BindInvocationExpressionCore(InvocationExpressionSyntax syntax)
        => InvocationCalleeBinding.Bind(this, syntax);

    BoundExpression InvocationCalleeServices.Allocate(InvocationExpressionSyntax syntax, ArrayTypeSyntax array)
        => AllocationBinding.BindArray(this, _diagnostics, syntax, array);

    BoundExpression InvocationCalleeServices.Member(MemberAccessExpressionSyntax access)
        => BindMemberAccessExpression(access, preferMethods: true, allowEventAccess: true, deferNullableMethodGroupCheck: true);

    TypeSymbol? InvocationCalleeServices.CallTarget(InvocationExpressionSyntax syntax)
        => GetTargetType(syntax);

    TypeSymbol InvocationCalleeServices.ConstructorTarget(TypeSymbol type)
        => UnwrapTaskLikeTargetType(UnwrapAlias(type)).GetNonNullableType();

    BoundExpression InvocationCalleeServices.ImplicitMember(MemberBindingExpressionSyntax binding, TypeSymbol? target)
        => target is not null && target.TypeKind != TypeKind.Error ? BindMemberBindingExpression(binding, target, allowEventAccess: true) : BindMemberBindingExpression(binding, allowEventAccess: true);

    BoundExpression InvocationCalleeServices.Identifier(IdentifierNameSyntax id)
        => BindIdentifierName(id, allowEventAccess: true);

    BoundUnionCaseExpression? InvocationCalleeServices.ContextualCase(TypeSymbol target, IdentifierNameSyntax id)
        => TryBindDiscriminatedUnionCase(UnwrapTaskLikeTargetType(target), id.Identifier.ValueText, id.Identifier.GetLocation()) as BoundUnionCaseExpression;

    BoundExpression InvocationCalleeServices.InvokeCase(BoundUnionCaseExpression callee, InvocationExpressionSyntax syntax)
        => UnionInvocationBinding.Bind(this, callee, syntax);

    BoundExpression? InvocationCalleeServices.Alternative(NamedTypeSymbol type, string name, InvocationExpressionSyntax syntax)
        => HasExplicitFunctionExpressionArgument(syntax) && !HasApplicableExplicitFunctionConstructor(type, syntax) && TryBindInferredGenericConstructorAlternative(name, syntax, out var inferred) ? inferred : null;

    BoundExpression InvocationCalleeServices.Dispatch(BoundExpression? receiver, string name, InvocationExpressionSyntax syntax)
        => DispatchInvocation(receiver, name, syntax);

    BoundExpression InvocationCalleeServices.Group(BoundMethodGroupExpression methodGroup, InvocationExpressionSyntax syntax)
    {
        var invocation = BindInvocationOnMethodGroup(methodGroup, syntax);
        if (syntax.Expression is not MemberAccessExpressionSyntax memberAccess)
            return invocation;

        if (methodGroup.Receiver is BoundTypeExpression typeReceiver &&
            invocation is BoundInvocationExpression selectedCall)
        {
            if (selectedCall.Method.IsStatic)
            {
                CacheBoundNode(memberAccess.Expression, typeReceiver);
            }
            else if (memberAccess.Expression is IdentifierNameSyntax sameNamedReceiver &&
                     TryGetSameNamedValueType(memberAccess, out _))
            {
                if (LookupSymbol(sameNamedReceiver.Identifier.ValueText) is (FieldSymbol or PropertySymbol) and { IsStatic: false } &&
                    BindImplicitMethodGroupReceiver([selectedCall.Method]) is BoundErrorExpression)
                {
                    _diagnostics.ReportSelfNotAvailableInStaticContext(sameNamedReceiver.GetLocation());
                    return ErrorExpression(reason: BoundExpressionReason.NotFound);
                }
                var valueReceiver = BindIdentifierName(sameNamedReceiver);
                CacheBoundNode(sameNamedReceiver, valueReceiver);
                if (IsErrorExpression(valueReceiver))
                    return valueReceiver;
                ReportNullableValueMemberAccess(valueReceiver, sameNamedReceiver);
                invocation = new BoundInvocationExpression(selectedCall.Method, selectedCall.Arguments,
                    valueReceiver, selectedCall.ExtensionReceiver, selectedCall.RequiresReceiverAddress,
                    selectedCall.IsConditionallyOmitted);
            }
        }
        if (methodGroup.Receiver?.Type is { IsNullable: true } nullableType &&
            !(invocation is BoundInvocationExpression call && AcceptsNullableExtensionReceiver(call.Method)) &&
            Compilation.GetNullableValueMemberLookupType(nullableType, memberAccess.Name.Identifier.ValueText) is null)
            ReportNullableValueMemberAccess(methodGroup.Receiver, memberAccess.Expression);
        return invocation;
    }

    ImmutableArray<TypeSymbol> InvocationCalleeServices.TypeArguments(GenericNameSyntax generic)
        => TryBindTypeArguments(generic) ?? default;

    bool InvocationCalleeServices.AmbiguousGenericCase(InvocationExpressionSyntax syntax, string name, int arity)
        => ReportAmbiguousUnionCase(syntax, name, arity);

    BoundExpression InvocationCalleeServices.GenericType(GenericNameSyntax generic)
        => BindTypeSyntaxAsExpression(generic);

    BoundExpression InvocationCalleeServices.Methods(ImmutableArray<MethodSymbol> methods, InvocationExpressionSyntax syntax)
        => BindInvocationOnMethodGroup(CreateMethodGroup(null, methods), syntax);

    ImmutableArray<MethodSymbol> InvocationCalleeServices.Instantiate(ImmutableArray<MethodSymbol> methods, ImmutableArray<TypeSymbol> types, GenericNameSyntax generic, Location location, out bool failed)
        => InstantiateMethodCandidates(methods, types, generic, location, out failed);
}
