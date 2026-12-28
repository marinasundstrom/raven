using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface MemberAccessServices : MemberReceiverServices
{
    NamedTypeSymbol? NamespaceType(NamespaceSymbol owner, string name, int arity);
    ImmutableArray<TypeSymbol> MemberArguments(GenericNameSyntax generic);
    TypeSymbol? ConstructMember(NamedTypeSymbol type, GenericNameSyntax syntax, ImmutableArray<TypeSymbol> arguments, bool requireConstruction);
    BoundExpression MemberGroup(BoundExpression? receiver, ImmutableArray<MethodSymbol> methods, Location location);
    BoundExpression InvokeGetter(MethodSymbol getter, BoundExpression receiver, SyntaxNode syntax);
}

internal static class MemberAccessBinding
{
    internal static BoundExpression Bind(MemberAccessServices host, BoundExpression receiver, SimpleNameSyntax syntax,
        bool preferMethods, bool allowEventAccess, bool suppressNullWarning, TypeSymbol? lookup, bool forceExtensions)
    {
        // Calls right-align explicit type arguments during overload resolution.
        if (preferMethods && syntax is GenericNameSyntax generic)
            syntax = SyntaxFactory.IdentifierName(generic.Identifier);

        if (syntax.Identifier.IsMissing)
        {
            host.Scope.Diagnostics.ReportIdentifierExpected(syntax.Identifier.GetLocation());
            return Error(host, BoundExpressionReason.NotFound);
        }

        var types = ImmutableArray<TypeSymbol>.Empty;
        if (syntax is GenericNameSyntax explicitName)
        {
            types = host.MemberArguments(explicitName);
            if (types.IsDefault)
                return Error(host, BoundExpressionReason.TypeMismatch);
        }

        if (receiver is BoundNamespaceExpression ns)
            return NamespaceMember(host, ns.Namespace, syntax, types);

        var name = syntax.Identifier.ValueText;
        var location = syntax.GetLocation();
        var owner = receiver as BoundTypeExpression;
        var source = owner?.TypeSymbol ?? lookup ?? receiver.Type.UnwrapLiteralType() ?? receiver.Type;
        if (source is null)
        {
            host.Scope.Diagnostics.ReportTheNameDoesNotExistInTheCurrentContext(name, location);
            return Error(host, BoundExpressionReason.NotFound);
        }

        var type = host.PrepareReceiver(source, name);
        if (owner is null && !suppressNullWarning)
            host.CheckNullableReceiver(receiver, syntax);

        var extensions = owner is not null || forceExtensions || OverloadArgumentMapper.IsExtensionReceiver(receiver);
        if (preferMethods && Methods(host, receiver, syntax, type, types, location, true, extensions) is { } call)
            return call;

        // Remember the first candidate while finding the first non-method. An
        // inaccessible member must not hide an applicable method group.
        Symbol? first = null;
        foreach (var symbol in new SymbolQuery(name, type, IsStatic: owner is not null).Lookup(host.Scope))
        {
            first ??= symbol;
            if (symbol is MethodSymbol)
                continue;
            if (symbol is EventSymbol && !allowEventAccess)
            {
                host.Scope.Diagnostics.ReportEventCanOnlyBeUsedWithPlusOrMinus(symbol.Name, location);
                return Error(host, BoundExpressionReason.NotFound);
            }
            if (!host.Scope.IsSymbolAccessible(symbol))
                break;
            if (owner is not null && symbol is TypeSymbol nested)
                return Nested(host, owner, nested, syntax, types);
            return Read(host, receiver, symbol, location);
        }

        if (!preferMethods && Methods(host, receiver, syntax, type, types, location, false, extensions) is { } group)
            return group;

        if (first is not null)
        {
            if (!host.CheckMember(first, location))
                return Error(host, BoundExpressionReason.Inaccessible);
            return Read(host, receiver, first, location);
        }

        if (extensions)
        {
            var properties = owner is null
                ? host.Scope.LookupExtensionProperties(name, type).ToImmutableArray()
                : host.Scope.LookupExtensionStaticProperties(name, owner.TypeSymbol).ToImmutableArray();
            if (!properties.IsDefaultOrEmpty)
                return Property(host, receiver, properties, syntax, location);
        }

        if (owner is not null)
        {
            if (UnionCaseValueBinding.Lookup(host, type, name, location) is { } union)
                return union;
            if (HierarchyCase(host, type, syntax, types, location) is { } variant)
                return variant;
            host.Scope.Diagnostics.ReportMemberDoesNotContainDefinition(owner.TypeSymbol.Name, syntax.ToString(), location);
        }
        else if (preferMethods)
            host.Scope.Diagnostics.ReportMemberDoesNotContainDefinition(source.Name, name, location);
        else
            host.Scope.Diagnostics.ReportTheNameDoesNotExistInTheCurrentContext(name, location);
        return Error(host, BoundExpressionReason.NotFound);
    }

    private static BoundExpression Error(MemberAccessServices host, BoundExpressionReason reason)
        => new BoundErrorExpression(host.ErrorType, null, reason);

    private static BoundExpression Read(MemberAccessServices host, BoundExpression receiver, Symbol member, Location location)
    {
        host.UseMember(member, location);
        if (receiver is not BoundTypeExpression && member is PropertySymbol property &&
            MemberWriteAccess.FieldOnly(property) is { } storage)
            member = storage;
        return new BoundMemberAccessExpression(receiver, member);
    }

    private static BoundExpression? Methods(MemberAccessServices host, BoundExpression receiver, SimpleNameSyntax syntax,
        TypeSymbol type, ImmutableArray<TypeSymbol> types, Location location, bool preferMethods, bool extensions)
    {
        var name = syntax.Identifier.ValueText;
        var isStatic = receiver is BoundTypeExpression;
        var methods = isStatic || preferMethods
            ? host.ReceiverMethods(name, type, location, isStatic)
            : new SymbolQuery(name, type, IsStatic: false).LookupMethods(host.Scope).ToImmutableArray();
        if (isStatic)
        {
            if (methods.IsDefaultOrEmpty)
                methods = host.Scope.LookupExtensionStaticMethods(name, type).ToImmutableArray();
        }
        else if (extensions)
        {
            var extra = host.Scope.LookupExtensionMethods(name, type).ToImmutableArray();
            if (!extra.IsDefaultOrEmpty)
                methods = methods.IsDefaultOrEmpty ? extra : methods.AddRange(extra);
        }

        if (!methods.IsDefaultOrEmpty && syntax is GenericNameSyntax generic)
            methods = MethodCandidates.Instantiate(host.Scope, methods, types, generic, false, out _);
        return methods.IsDefaultOrEmpty ? null : host.MemberGroup(receiver, methods, location);
    }

    private static BoundExpression NamespaceMember(MemberAccessServices host, NamespaceSymbol owner, SimpleNameSyntax syntax,
        ImmutableArray<TypeSymbol> types)
    {
        var name = syntax.Identifier.ValueText;
        var location = syntax.GetLocation();
        if (owner.LookupNamespace(name) is { } child)
            return new BoundNamespaceExpression(child);
        if (host.NamespaceType(owner, name, types.Length) is { } definition)
        {
            var type = syntax is GenericNameSyntax ? definition.Construct(types.ToArray()) : definition;
            return host.CheckMember(type, location) ? new BoundTypeExpression(type) : Error(host, BoundExpressionReason.Inaccessible);
        }

        var compilation = host.Scope.Compilation;
        var members = compilation.GetNamespaceMembers(owner, name, compilation.Options.AllowNamespaceMemberImports);
        var methods = members.OfType<MethodSymbol>().ToImmutableArray();
        if (!methods.IsDefaultOrEmpty)
        {
            var container = methods[0].ContainingType;
            if (syntax is GenericNameSyntax generic)
                methods = MethodCandidates.Instantiate(host.Scope, methods, types, generic, false, out _);
            if (!methods.IsDefaultOrEmpty)
                return host.MemberGroup(container is null ? null : new BoundTypeExpression(container), methods, location);
        }

        if (members.OfType<FieldSymbol>().FirstOrDefault() is { } field)
        {
            if (!host.CheckMember(field, location))
                return Error(host, BoundExpressionReason.Inaccessible);
            var qualifier = field.ContainingType is { } declaring ? new BoundTypeExpression(declaring) : null;
            return new BoundMemberAccessExpression(qualifier, field);
        }

        host.Scope.Diagnostics.ReportTypeOrNamespaceNameDoesNotExistInTheNamespace(name, owner.Name, location);
        return Error(host, BoundExpressionReason.NotFound);
    }

    private static BoundExpression Nested(MemberAccessServices host, BoundTypeExpression owner, TypeSymbol type,
        SimpleNameSyntax syntax, ImmutableArray<TypeSymbol> types)
    {
        if (syntax is GenericNameSyntax generic && type is NamedTypeSymbol named)
        {
            var constructed = host.ConstructMember(named, generic, types, false);
            if (constructed is null)
                return Error(host, BoundExpressionReason.TypeMismatch);
            type = constructed;
        }

        return UnionCaseValueBinding.FromType(type, owner.TypeSymbol as NamedTypeSymbol) is { } value
            ? UnionCaseValueBinding.Project(host, value, syntax) : new BoundTypeExpression(type);
    }

    private static BoundExpression? HierarchyCase(MemberAccessServices host, TypeSymbol type, SimpleNameSyntax syntax,
        ImmutableArray<TypeSymbol> types, Location location)
    {
        if (host.CarrierTarget(type.UnwrapLiteralType() ?? type) is not NamedTypeSymbol root ||
            !SealedHierarchyFacts.TryGetCaseDefinition(root, syntax.Identifier.ValueText, out _, out var definition) ||
            definition is null)
            return null;

        var variant = syntax is GenericNameSyntax generic
            ? host.ConstructMember(definition, generic, types, true)
            : SealedHierarchyFacts.ProjectCaseTypeToHierarchyArguments(definition, root);
        if (variant is null)
            return Error(host, BoundExpressionReason.TypeMismatch);
        var accessible = host.AccessibleType(variant, location);
        return accessible.TypeKind == TypeKind.Error
            ? Error(host, BoundExpressionReason.Inaccessible) : new BoundTypeExpression(accessible);
    }

    private static BoundExpression Property(MemberAccessServices host, BoundExpression receiver,
        ImmutableArray<PropertySymbol> properties, SimpleNameSyntax syntax, Location location)
    {
        var visible = host.VisibleProperties(properties, location);
        if (visible.IsDefaultOrEmpty)
            return Error(host, BoundExpressionReason.Inaccessible);
        if (visible.Length > 1)
        {
            var accessors = visible.Select(static p => p.GetMethod ?? p.SetMethod).OfType<MethodSymbol>().ToImmutableArray();
            if (!accessors.IsDefaultOrEmpty)
                host.Scope.Diagnostics.ReportCallIsAmbiguous(syntax.Identifier.ValueText, accessors, location);
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Ambiguous,
                ImmutableArray<Symbol>.CastUp(accessors));
        }

        var site = receiver is BoundTypeExpression ? syntax : syntax.Parent ?? syntax;
        var property = visible[0];
        host.UseMember(property, site.GetLocation());
        var getter = property.GetMethod;
        if (getter is null || !(getter.IsExtensionMethod ||
            getter.IsStatic && getter.Parameters.Length > 0 && getter.Parameters[0].Name == "self"))
            return new BoundMemberAccessExpression(receiver, property);
        return host.InvokeGetter(getter, receiver, site);
    }
}
