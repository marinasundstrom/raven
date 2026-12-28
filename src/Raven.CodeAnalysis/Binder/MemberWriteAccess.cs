using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class MemberWriteAccess
{
    internal static bool CanInitialize(Symbol? owner, PropertySymbol property, BoundExpression? receiver)
    {
        if (property.IsStatic || owner is not MethodSymbol { IsStatic: false } method ||
            method.MethodKind is not (MethodKind.Constructor or MethodKind.InitOnly) ||
            receiver is not (null or BoundSelfExpression or BoundBaseExpression))
            return false;

        var declaringType = property.ContainingType?.OriginalDefinition;
        for (var type = method.ContainingType; type is not null; type = type.BaseType)
        {
            if (SymbolEqualityComparer.Default.Equals(type.OriginalDefinition, declaringType))
                return true;
        }
        return false;
    }

    internal static bool HasSetter(Binder scope, PropertySymbol property, BoundExpression? receiver) =>
        property.SetMethod is { } setter && scope.IsSymbolAccessible(setter) &&
        (setter.MethodKind == MethodKind.PropertySet ||
            setter.MethodKind == MethodKind.InitOnly && CanInitialize(scope.ContainingSymbol, property, receiver));

    internal static bool CanWriteField(Symbol owner, FieldSymbol field, BoundExpression? receiver)
    {
        if (!field.IsReadOnly)
            return true;
        if (owner is not MethodSymbol method ||
            !SymbolEqualityComparer.Default.Equals(method.ContainingType, field.ContainingType))
            return false;

        // Unlike an init property, readonly storage is private to the declaring type's initialization.
        if (field.IsStatic)
            return method.MethodKind == MethodKind.StaticConstructor;
        return !method.IsStatic && method.MethodKind is MethodKind.Constructor or MethodKind.InitOnly &&
            receiver is null or BoundSelfExpression;
    }

    internal static FieldSymbol? WritableBacking(Symbol owner, PropertySymbol property, BoundExpression? receiver)
    {
        if (owner is not MethodSymbol method || property.SetMethod is not null)
            return null;
        if (property.IsStatic)
        {
            if (method.MethodKind != MethodKind.StaticConstructor ||
                !SymbolEqualityComparer.Default.Equals(method.ContainingType, property.ContainingType))
                return null;
        }
        else if (method.MethodKind != MethodKind.Constructor || method.IsStatic ||
            receiver is not (null or BoundSelfExpression) ||
            !SymbolEqualityComparer.Default.Equals(method.ContainingType?.OriginalDefinition, property.ContainingType?.OriginalDefinition))
        {
            return null;
        }

        if ((property.OriginalDefinition ?? property) is not SourcePropertySymbol source ||
            (!source.IsAutoProperty && !source.EmitAsFieldOnly) || source.BackingField is not { } backing)
            return null;
        return Project(property, backing);
    }

    internal static FieldSymbol? FieldOnly(PropertySymbol property)
    {
        var definition = property.OriginalDefinition ?? property;
        if (definition is not SourcePropertySymbol && definition.UnderlyingSymbol is SourcePropertySymbol underlying)
            definition = underlying;
        return definition is SourcePropertySymbol { EmitAsFieldOnly: true, BackingField: { } backing }
            ? Project(property, backing)
            : null;
    }

    private static FieldSymbol Project(PropertySymbol property, SourceFieldSymbol field) =>
        property.ContainingType is ConstructedNamedTypeSymbol constructed
            ? new SubstitutedFieldSymbol(field, constructed)
            : field;
}
