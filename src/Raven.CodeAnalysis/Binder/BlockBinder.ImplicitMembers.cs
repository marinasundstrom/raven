using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ImplicitMemberServices
{
    private BoundExpression BindMemberBindingExpression(MemberBindingExpressionSyntax binding, bool allowEventAccess = false)
        => ImplicitMemberBinding.Bind(this, binding, allowEventAccess);

    private BoundExpression BindMemberBindingExpression(MemberBindingExpressionSyntax binding, TypeSymbol expectedType, bool allowEventAccess = false)
        => ImplicitMemberBinding.Resolve(this, binding.Name.Identifier, binding.Name, expectedType, allowEventAccess);

    private BoundExpression? TryBindDiscriminatedUnionCase(TypeSymbol? receiverType, string memberName, Location location)
        => UnionCaseValueBinding.Lookup(this, receiverType, memberName, location);

    private TypeSymbol UnwrapTaskLikeTargetType(TypeSymbol? type)
    {
        if (type is null)
            return Compilation.ErrorTypeSymbol;

        // Normalize literals first.
        type = type.UnwrapLiteralType() ?? type;

        if (type is NamedTypeSymbol { Name: "Task" or "ValueTask" } named && !named.TypeArguments.IsDefaultOrEmpty)
        {
            // Unwrap common task-like wrappers so target-typed members bind to the underlying value.
            // This is important for constructs like `return .None` in an `async` method returning `Task<Optional<T>>`.
            var ns = named.ContainingNamespace?.ToDisplayString(SymbolDisplayFormat.RavenErrorMessageFormat
                .WithTypeQualificationStyle(SymbolDisplayTypeQualificationStyle.NameAndContainingTypesAndNamespaces));
            if (ns == "System.Threading.Tasks")
                return named.TypeArguments[0];
        }

        return type;
    }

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
