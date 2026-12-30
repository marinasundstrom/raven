using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TryGetWithReceiverType(ExpressionSyntax receiver, out NamedTypeSymbol? receiverType)
    {
        receiverType = null;

        if (receiver is TypeSyntax typeSyntax)
        {
            receiverType = GetTypeInfo(typeSyntax).Type as NamedTypeSymbol;
            if (receiverType is not null && receiverType.TypeKind != TypeKind.Error)
                return true;
        }

        if (GetTypeInfo(receiver).Type is NamedTypeSymbol expressionType &&
            expressionType.TypeKind != TypeKind.Error)
        {
            receiverType = expressionType;
            return true;
        }

        var symbol = GetSymbolInfo(receiver).Symbol;
        receiverType = symbol switch
        {
            NamedTypeSymbol namedType => namedType,
            LocalSymbol { Type: NamedTypeSymbol localType } => localType,
            ParameterSymbol { Type: NamedTypeSymbol parameterType } => parameterType,
            PropertySymbol { Type: NamedTypeSymbol propertyType } => propertyType,
            FieldSymbol { Type: NamedTypeSymbol fieldType } => fieldType,
            _ => null
        };

        if (receiverType is not null && receiverType.TypeKind != TypeKind.Error)
            return true;

        receiverType = TryGetCachedBoundNode(receiver) switch
        {
            BoundTypeExpression { Type: NamedTypeSymbol boundType } => boundType,
            BoundObjectCreationExpression { Type: NamedTypeSymbol createdType } => createdType,
            _ => receiverType
        };
        return receiverType is { TypeKind: not TypeKind.Error };
    }

    private TypeInfo? GetAvailableMemberAccessTypeInfo(MemberAccessExpressionSyntax memberAccess)
    {
        if (!TryGetAvailableTypeInfo(memberAccess.Expression, out var receiverTypeInfo))
            return null;

        var receiverType = receiverTypeInfo.Type ?? receiverTypeInfo.ConvertedType;
        if (receiverType?.GetNonNullableType() is not NamedTypeSymbol namedReceiver ||
            namedReceiver.TypeKind == TypeKind.Error)
            return null;

        var memberName = memberAccess.Name.Identifier.ValueText;
        if (string.IsNullOrEmpty(memberName))
            return null;

        var member = TryGetAvailableInstanceValueMember(namedReceiver, memberName);
        var memberType = GetTypeFromSymbol(member);
        if (memberType is not { TypeKind: not TypeKind.Error } &&
            TryEnsureSourceTypeValueMemberSignatureDeclared(namedReceiver, memberName, out _, out var valueMembers))
        {
            member = valueMembers.FirstOrDefault();
            memberType = GetTypeFromSymbol(member);
        }

        if (memberType is not { TypeKind: not TypeKind.Error } &&
            TryEnsureSourceTypeMemberSignaturesDeclared(namedReceiver, out var ensuredReceiver))
        {
            member = TryGetAvailableInstanceValueMember(ensuredReceiver, memberName);
            memberType = GetTypeFromSymbol(member);
        }

        if (memberType is null || memberType.TypeKind == TypeKind.Error)
            return null;

        var info = AvailableIdentity(memberType);
        if (member is not null)
            StoreSymbolMapping(memberAccess, new SymbolInfo(member));

        return info;
    }

    private static Symbol? TryGetAvailableInstanceValueMember(NamedTypeSymbol receiverType, string memberName)
    {
        foreach (var member in GetMemberCandidates(receiverType, memberName))
        {
            if (member.CanBeReferencedByName && member is FieldSymbol or PropertySymbol or EventSymbol)
                return member;
        }

        return null;
    }

    private static ImmutableArray<Symbol> GetMemberCandidates(NamedTypeSymbol receiverType, string memberName)
        => receiverType is SourceNamedTypeSymbol sourceType
            ? sourceType.GetDeclaredMembersWithoutEnsuring(memberName)
            : receiverType.GetMembers(memberName);

    private static ImmutableArray<MethodSymbol> GetAvailableMethods(NamedTypeSymbol receiverType, string memberName)
    {
        ImmutableArray<MethodSymbol>.Builder? methods = null;
        foreach (var member in GetMemberCandidates(receiverType, memberName))
        {
            if (member is MethodSymbol method && method.CanBeReferencedByName)
                (methods ??= ImmutableArray.CreateBuilder<MethodSymbol>()).Add(method);
        }

        return methods?.ToImmutable() ?? [];
    }

    private ImmutableArray<MethodSymbol> GetAvailableMethodMembers(NamedTypeSymbol receiverType, string memberName)
    {
        var methods = GetAvailableMethods(receiverType, memberName);
        if (!methods.IsDefaultOrEmpty)
            return methods;

        if (TryEnsureSourceTypeMethodSignaturesDeclared(receiverType, memberName, out _, out methods))
            return methods;

        return TryEnsureSourceTypeMemberSignaturesDeclared(receiverType, out var ensuredReceiverType)
            ? GetAvailableMethods(ensuredReceiverType, memberName)
            : [];
    }
}
