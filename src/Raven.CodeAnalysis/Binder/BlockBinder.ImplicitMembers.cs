using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ImplicitMemberServices
{
    TypeSymbol? ImplicitMemberServices.Expected(SyntaxNode syntax) => GetTargetType(syntax);

    TypeSymbol ImplicitMemberServices.ReturnTarget(MethodSymbol method) => GetReturnTargetType(method);

    TypeSymbol ImplicitMemberServices.ValueTarget(TypeSymbol type) => UnwrapTaskLikeTargetType(type);

    TypeSymbol ImplicitMemberServices.CarrierTarget(TypeSymbol type) => UnwrapTaskLikeTargetType(UnwrapAlias(type));

    TypeSymbol ImplicitMemberServices.AccessibleType(TypeSymbol type, Location location) => EnsureTypeAccessible(type, location);

    bool ImplicitMemberServices.CheckMember(Symbol member, Location location)
        => EnsureMemberAccessible(member, location, GetSymbolKindForDiagnostic(member));

    void ImplicitMemberServices.UseMember(Symbol member, Location location) => ReportMemberUseDiagnostics(member, location);

    BoundExpression ImplicitMemberServices.MethodGroup(TypeSymbol type, ImmutableArray<MethodSymbol> methods, Location location)
        => BindMethodGroup(new BoundTypeExpression(type), methods, location);

    ImmutableArray<PropertySymbol> ImplicitMemberServices.VisibleProperties(ImmutableArray<PropertySymbol> properties, Location location)
        => GetAccessibleProperties(properties, location);
}
