using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ConditionalChainServices : ConditionalAccessServices
{
    BoundExpression Member(BoundExpression receiver, SimpleNameSyntax name, bool preferMethods, bool conditional, TypeSymbol? lookup);
    BoundExpression Pointer(BoundExpression receiver, MemberAccessExpressionSyntax member, bool preferMethods);
    BoundExpression Element(BoundExpression receiver, BracketedArgumentListSyntax arguments, ExpressionSyntax syntax, bool conditional);
    BoundExpression Invoke(BoundExpression target, InvocationExpressionSyntax syntax);
    void Cache(ExpressionSyntax syntax, BoundExpression result);
    BoundExpression HasValue(BoundExpression receiver);
    BoundExpression Assign(BoundExpression target, ExpressionSyntax right, SyntaxNode node, ConditionalAccessExpressionSyntax left, SyntaxKind op);
}

internal static class ConditionalChainBinding
{
    // Only the first access uses the guarded receiver. Ordinary links retain nullable warnings.
    internal static BoundExpression Bind(ConditionalChainServices services, DiagnosticBag diagnostics,
        ExpressionSyntax syntax, BoundExpression receiver, TypeSymbol? lookup, bool preferMethods = false)
    {
        BoundExpression result;
        switch (syntax)
        {
            case MemberBindingExpressionSyntax member:
                result = services.Member(receiver, member.Name, preferMethods, true, lookup);
                break;
            case ReceiverBindingExpressionSyntax:
                result = receiver;
                break;
            case ElementBindingExpressionSyntax element:
                result = services.Element(receiver, element.ArgumentList, element, true);
                break;
            case MemberAccessExpressionSyntax member:
                var owner = Bind(services, diagnostics, member.Expression, receiver, lookup);
                result = member.IsKind(SyntaxKind.PointerMemberAccessExpression)
                    ? services.Pointer(owner, member, preferMethods)
                    : services.Member(owner, member.Name, preferMethods, false, null);
                break;
            case ElementAccessExpressionSyntax element:
                var collection = Bind(services, diagnostics, element.Expression, receiver, lookup);
                result = services.Element(collection, element.ArgumentList, element, false);
                break;
            case InvocationExpressionSyntax invocation:
                var target = Bind(services, diagnostics, invocation.Expression, receiver, lookup, preferMethods: true);
                if (target is BoundErrorExpression)
                    result = target;
                else if (target is BoundMethodGroupExpression || invocation.Expression is ReceiverBindingExpressionSyntax ||
                    target.Type?.GetNonNullableType().TypeKind == TypeKind.Delegate)
                    result = services.Invoke(target, invocation);
                else
                {
                    ReportInvalidCall(diagnostics, invocation.Expression, invocation.GetLocation());
                    result = new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.NotFound);
                }
                break;
            case ConditionalAccessExpressionSyntax nested:
                var inner = Bind(services, diagnostics, nested.Expression, receiver, lookup);
                result = ConditionalAccessBinding.Bind(services, diagnostics, nested, inner);
                break;
            default:
                result = new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.NotFound);
                break;
        }
        services.Cache(syntax, result);
        return result;
    }

    internal static void ReportInvalidCall(DiagnosticBag diagnostics, SyntaxNode target, Location location)
    {
        var name = target switch
        {
            IdentifierNameSyntax identifier => identifier.Identifier.ValueText,
            GenericNameSyntax generic => generic.Identifier.ValueText,
            MemberAccessExpressionSyntax member => member.Name.Identifier.ValueText,
            MemberBindingExpressionSyntax binding => binding.Name.Identifier.ValueText,
            _ => null
        };
        if (string.IsNullOrEmpty(name))
            diagnostics.ReportInvalidInvocation(location);
        else
            diagnostics.ReportNonInvocableMember(name, location);
    }

    internal static BoundExpression Assign(ConditionalChainServices services, DiagnosticBag diagnostics,
        ConditionalAccessExpressionSyntax syntax, BoundExpression receiver, ExpressionSyntax right, SyntaxNode node, SyntaxKind op)
    {
        var type = receiver.Type ?? services.ErrorType;
        if (type is NullableTypeSymbol { UnderlyingType.IsValueType: true })
        {
            diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(node.GetLocation());
            return new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.UnsupportedOperation);
        }

        var local = services.Temp("conditionalReceiver", type, syntax.Expression);
        var access = new BoundLocalAccess(local);
        var lookup = ConditionalAccessBinding.LookupType(type);
        var target = Bind(services, diagnostics, syntax.WhenNotNull, PresentReceiver(access, type, lookup), lookup);
        if (target is BoundErrorExpression)
            return target;

        var assignment = services.Assign(target, right, node, syntax, op);
        if (assignment is BoundErrorExpression)
            return assignment;

        var condition = services.HasValue(access);
        if (condition is BoundErrorExpression)
            return condition;

        return new BoundBlockExpression([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, receiver)]),
            new BoundIfStatement(condition, new BoundExpressionStatement(assignment))
        ], services.UnitType);
    }

    private static BoundExpression PresentReceiver(BoundExpression access, TypeSymbol type, TypeSymbol? lookup)
    {
        if (lookup is null)
            return access;
        var plain = type.UnwrapLiteralType() ?? type;
        if (SymbolEqualityComparer.Default.Equals(plain, lookup) ||
            !SymbolEqualityComparer.Default.Equals(plain.GetNonNullableType(), lookup))
            return access;
        return new BoundConversionExpression(access, lookup, new Conversion(isImplicit: true, isIdentity: true,
            isReference: !lookup.IsValueType, isLifted: plain is NullableTypeSymbol));
    }
}
