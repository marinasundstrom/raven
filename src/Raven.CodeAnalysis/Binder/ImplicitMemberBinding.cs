using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ImplicitMemberServices : InvocationCalleeServices
{
    TypeSymbol? Expected(SyntaxNode syntax);
    TypeSymbol ReturnTarget(MethodSymbol method);
    TypeSymbol ValueTarget(TypeSymbol type);
    TypeSymbol CarrierTarget(TypeSymbol type);
    TypeSymbol AccessibleType(TypeSymbol type, Location location);
    bool CheckMember(Symbol member, Location location);
    void UseMember(Symbol member, Location location);
    BoundExpression MethodGroup(TypeSymbol type, ImmutableArray<MethodSymbol> methods, Location location);
    ImmutableArray<PropertySymbol> VisibleProperties(ImmutableArray<PropertySymbol> properties, Location location);
}

internal static class ImplicitMemberBinding
{
    internal static BoundExpression Bind(ImplicitMemberServices host, MemberBindingExpressionSyntax binding, bool allowEventAccess)
    {
        var target = host.Expected(binding);
        if (target is null && binding.Parent is InvocationExpressionSyntax invocation)
        {
            target = host.CallTarget(invocation);
            if (target is null && invocation.Parent is ReturnStatementSyntax &&
                host.Scope.ContainingSymbol is MethodSymbol method)
                target = host.ReturnTarget(method);
        }

        if (target is not null && target.TypeKind != TypeKind.Error)
            return Resolve(host, binding.Name.Identifier, binding.Name, target, allowEventAccess);

        host.Scope.Diagnostics.ReportMemberAccessRequiresTargetType(binding.Name.Identifier.ValueText, binding.GetLocation());
        return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.MissingType);
    }

    internal static BoundExpression Resolve(ImplicitMemberServices host, SyntaxToken identifier,
        SimpleNameSyntax? syntax, TypeSymbol expected, bool allowEventAccess)
    {
        var type = host.ValueTarget(expected);
        var name = identifier.ValueText;
        var location = syntax?.GetLocation() ?? identifier.GetLocation();
        var generic = syntax as GenericNameSyntax;
        var types = generic is null ? default : MethodCandidates.TypeArguments(host, generic);
        if (generic is not null && types.IsDefault)
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.TypeMismatch);

        // A declared value such as an enum field hides inherited methods.
        var members = new SymbolQuery(name, type, IsStatic: true).Lookup(host.Scope).ToImmutableArray();
        var first = members.IsEmpty ? null : members[0];
        if (first is null or MethodSymbol || generic is not null)
        {
            var methods = first is null
                ? host.Scope.LookupExtensionStaticMethods(name, type).ToImmutableArray()
                : members.OfType<MethodSymbol>().ToImmutableArray();

            if (!methods.IsDefaultOrEmpty && generic is not null)
            {
                var binding = generic.Parent as MemberBindingExpressionSyntax;
                var call = binding?.Parent as InvocationExpressionSyntax;
                var infer = call is not null && ReferenceEquals(call.Expression, binding);
                methods = MethodCandidates.Instantiate(host.Scope, methods, types, generic, infer, out var failed);
                if (methods.IsDefaultOrEmpty && (failed || infer))
                {
                    if (!failed && call is not null)
                        host.Scope.Diagnostics.ReportNoOverloadForMethod("method", name, call.ArgumentList.Arguments.Count, call.GetLocation());
                    return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.OverloadResolutionFailed);
                }
            }
            if (!methods.IsDefaultOrEmpty)
                return host.MethodGroup(type, methods, location);
        }

        if (first is null)
        {
            var properties = host.Scope.LookupExtensionStaticProperties(name, type).ToImmutableArray();
            if (!properties.IsDefaultOrEmpty)
                return Property(host, type, name, properties, location);

            if (UnionCaseValueBinding.Lookup(host, type, name, location) is { } value)
                return value;

            host.Scope.Diagnostics.ReportTheNameDoesNotExistInTheCurrentContext(name, location);
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.NotFound);
        }

        if (!host.CheckMember(first, location))
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Inaccessible);

        if (first is TypeSymbol nested)
            return UnionCaseValueBinding.Lookup(host, type, name, location)
                ?? UnionCaseValueBinding.FromType(nested, type as NamedTypeSymbol)
                ?? new BoundTypeExpression(nested);

        if (first is EventSymbol && !allowEventAccess)
        {
            host.Scope.Diagnostics.ReportEventCanOnlyBeUsedWithPlusOrMinus(first.Name, location);
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.NotFound);
        }

        host.UseMember(first, location);
        return new BoundMemberAccessExpression(new BoundTypeExpression(type), first);
    }

    private static BoundExpression Property(ImplicitMemberServices host, TypeSymbol type, string name,
        ImmutableArray<PropertySymbol> properties, Location location)
    {
        var visible = host.VisibleProperties(properties, location);
        if (visible.IsDefaultOrEmpty)
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Inaccessible);
        if (visible.Length == 1)
        {
            host.UseMember(visible[0], location);
            return new BoundMemberAccessExpression(new BoundTypeExpression(type), visible[0]);
        }

        var accessors = visible.Select(p => p.GetMethod ?? p.SetMethod).OfType<MethodSymbol>().ToImmutableArray();
        if (!accessors.IsDefaultOrEmpty)
            host.Scope.Diagnostics.ReportCallIsAmbiguous(name, accessors, location);
        return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Ambiguous,
            ImmutableArray<Symbol>.CastUp(accessors));
    }
}
