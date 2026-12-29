using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ObjectInitializerServices
{
    private BoundObjectInitializer BindObjectInitializer(NamedTypeSymbol type, ObjectInitializerExpressionSyntax syntax) =>
        ObjectInitializerBinding.Bind(this, _diagnostics, type, syntax);

    BoundNodeFactory ObjectInitializerServices.Factory => BoundFactory;

    ImmutableArray<Symbol> ObjectInitializerServices.Members(NamedTypeSymbol type, string name) =>
        GetNearestTypeMembers(type, name);

    void ObjectInitializerServices.Reference(IdentifierNameSyntax name, Symbol member) =>
        CacheBoundNode(name, new BoundMemberAccessExpression(null, member));

    bool ObjectInitializerServices.Accessible(Symbol member, Location location, string kind) =>
        EnsureMemberAccessible(member, location, kind);

    bool ObjectInitializerServices.CanAccess(MethodSymbol accessor) => IsSymbolAccessible(accessor);

    BoundExpression ObjectInitializerServices.Right(ExpressionSyntax expression, TypeSymbol? target) =>
        target is null ? BindExpression(expression, allowReturn: false) : BindExpressionWithTargetType(expression, target, allowReturn: false);

    BoundExpression ObjectInitializerServices.Guard(BoundExpression store, SyntaxNode syntax) =>
        GuardNullCoalescingAssignment(store, syntax);

    private ImmutableArray<Symbol> GetNearestTypeMembers(NamedTypeSymbol type, string name)
    {
        Compilation.EnsureSourceTypeDeclarationsDeclared();

        // Stop at the nearest declaration. Preparing every remaining base at each step is quadratic.
        for (NamedTypeSymbol? current = type; current is not null; current = current.BaseType)
        {
            var lookupType = PrepareSourceMember(current, name, includeBaseTypes: false) as NamedTypeSymbol ?? current;
            var members = lookupType.GetMembers(name);
            if (!members.IsDefaultOrEmpty)
                return members;
        }

        return [];
    }
}
