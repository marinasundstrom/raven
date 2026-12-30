using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface MemberReceiverServices : ImplicitMemberServices
{
    Symbol? ReceiverSymbol(IdentifierNameSyntax identifier, string name);
    TypeSymbol PrepareReceiver(TypeSymbol type, string name);
    ImmutableArray<MethodSymbol> ReceiverMethods(string name, TypeSymbol type, Location location, bool isStatic);
    void RememberType(ExpressionSyntax syntax, BoundTypeExpression receiver);
    BoundExpression ReadMember(BoundExpression receiver, SimpleNameSyntax name, bool preferMethods, bool allowEventAccess, TypeSymbol? lookup);
    void CheckNullableReceiver(BoundExpression receiver, ExpressionSyntax syntax);
}

internal static class MemberReceiverBinding
{
    internal static BoundExpression Bind(MemberReceiverServices host, MemberAccessExpressionSyntax syntax,
        bool preferMethods, bool allowEventAccess, bool deferNullableMethodGroupCheck)
    {
        if (syntax.IsKind(SyntaxKind.PointerMemberAccessExpression))
            return Pointer(host, syntax, preferMethods, allowEventAccess, null);

        // A nested type or union case can consume the whole access.
        if (host.Scope.TryBindMemberAccessExpressionAsType(syntax, out var type) && type.TypeKind != TypeKind.Error)
        {
            if (!host.CheckMember(type, syntax.Name.GetLocation()))
                return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Inaccessible);
            return UnionCaseValueBinding.FromType(type, null) ?? new BoundTypeExpression(type);
        }

        if (SameNamed(host, syntax, preferMethods, allowEventAccess) is { } member)
            return member;

        var receiver = Receiver(host, syntax.Expression);
        if (receiver is BoundErrorExpression)
            return receiver;

        var receiverType = receiver.Type;
        if (receiverType is not null && receiverType.ContainsErrorType())
            return new BoundErrorExpression(receiverType, receiver.Symbol, BoundExpressionReason.OtherError);

        if (syntax.OperatorToken.Kind == SyntaxKind.ArrowToken)
            return Pointer(host, syntax, preferMethods, allowEventAccess, receiver);

        var lookup = receiverType is null ? null :
            host.Scope.Compilation.GetNullableValueMemberLookupType(receiverType, syntax.Name.Identifier.ValueText);
        var result = host.ReadMember(receiver, syntax.Name, preferMethods, allowEventAccess, lookup);
        if (lookup is null && receiverType?.IsNullable == true &&
            !(result is BoundMethodGroupExpression group &&
              (deferNullableMethodGroupCheck || group.Methods.All(AcceptsNullableExtensionReceiver))))
            host.CheckNullableReceiver(receiver, syntax.Expression);
        return result;
    }

    // Names also implement TypeSyntax. Preserve the value interpretation for them.
    private static BoundExpression Receiver(MemberReceiverServices host, ExpressionSyntax syntax)
        => syntax is TypeSyntax type && syntax is not NameSyntax
            ? host.TypeExpression(type)
            : host.BindValue(syntax, null);

    internal static bool AcceptsNullableExtensionReceiver(MethodSymbol method)
        => method.IsExtensionMethod && !method.Parameters.IsDefaultOrEmpty && method.Parameters[0].Type.IsNullable;

    private static BoundExpression? SameNamed(MemberReceiverServices host, MemberAccessExpressionSyntax syntax,
        bool preferMethods, bool allowEventAccess)
    {
        if (SameNamedType(host, syntax) is not { } type)
            return null;

        var name = syntax.Name.Identifier.ValueText;
        var lookup = host.PrepareReceiver(type, name);
        if (preferMethods)
        {
            var location = syntax.Name.GetLocation();
            var methods = host.ReceiverMethods(name, lookup, location, true);
            if (!methods.IsDefaultOrEmpty)
            {
                // Only evaluate the value if overload selection picks an instance method.
                var instances = host.ReceiverMethods(name, lookup, location, false);
                return host.MethodGroup(type, methods.AddRange(instances), location);
            }
        }

        if (!new SymbolQuery(name, lookup, IsStatic: true).Lookup(host.Scope)
            .Any(static member => member is FieldSymbol or PropertySymbol))
            return null;

        var receiver = new BoundTypeExpression(type);
        host.RememberType(syntax.Expression, receiver);
        return host.ReadMember(receiver, syntax.Name, preferMethods, allowEventAccess, null);
    }

    internal static NamedTypeSymbol? SameNamedType(MemberReceiverServices host, MemberAccessExpressionSyntax syntax)
    {
        if (syntax.Expression is not IdentifierNameSyntax id)
            return null;
        var name = id.Identifier.ValueText;
        return MatchingType(host, name, host.ReceiverSymbol(id, name));
    }

    internal static NamedTypeSymbol? MatchingType(MemberReceiverServices host, string name, Symbol? symbol)
    {
        var value = symbol switch
        {
            LocalSymbol local => local.Type,
            ParameterSymbol parameter => parameter.Type,
            FieldSymbol field => field.Type,
            PropertySymbol property => property.Type,
            _ => null
        };
        // Nullable references keep their static type. Nullable values do not.
        if (value?.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType)
            value = value.GetNonNullableType();
        if (value is null || host.Scope.LookupType(name) is not NamedTypeSymbol candidate)
            return null;
        return SymbolEqualityComparer.Default.Equals(value, candidate) ? candidate : null;
    }

    internal static BoundExpression Pointer(MemberReceiverServices host, MemberAccessExpressionSyntax syntax,
        bool preferMethods, bool allowEventAccess, BoundExpression? boundReceiver)
    {
        var receiver = boundReceiver ?? Receiver(host, syntax.Expression);
        if (receiver is BoundErrorExpression)
            return receiver;
        if (!host.UnsafeAllowed)
        {
            host.Scope.Diagnostics.ReportPointerOperationRequiresUnsafe(syntax.OperatorToken.GetLocation());
            return host.InvalidAddress(BoundExpressionReason.UnsupportedOperation);
        }

        if (receiver.Type is not PointerTypeSymbol pointer)
        {
            var display = (receiver.Type ?? host.ErrorType).ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
            host.Scope.Diagnostics.ReportPointerMemberAccessRequiresPointer(display, syntax.OperatorToken.GetLocation());
            return host.InvalidAddress(BoundExpressionReason.TypeMismatch);
        }

        var target = pointer.PointedAtType;
        var dereferenced = new BoundDereferenceExpression(receiver, target);
        var result = host.ReadMember(dereferenced, syntax.Name, preferMethods, allowEventAccess, target);
        if (syntax.IsKind(SyntaxKind.PointerMemberAccessExpression) && result is BoundMemberAccessExpression member)
            return new BoundPointerMemberAccessExpression(receiver, member.Member, member.Reason);
        return result;
    }
}
