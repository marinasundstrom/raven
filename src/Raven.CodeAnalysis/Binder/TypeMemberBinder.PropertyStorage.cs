using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private SourceMethodSymbol BindImplicitPropertyAccessor(SourcePropertySymbol owner, MethodKind kind,
        TypeSymbol propertyType, PropertyDeclarationSyntax? contract, MethodSymbol? inherited,
        bool isVirtual, bool isSealed, bool isAbstract, Accessibility accessibility)
    {
        var getter = kind == MethodKind.PropertyGet;
        var previous = getter ? owner.GetMethod : owner.SetMethod;
        if (previous is SourceMethodSymbol { IsSignatureSkeleton: false } existing && existing.MethodKind == kind)
            return existing;

        // Interface accessors refer to their declaration. Stored accessors have no syntax of their own.
        Location[] locations = contract is null ? [] : [contract.GetLocation()];
        SyntaxReference[] references = contract is null ? [] : [contract.GetReference()];
        var sourceNamespace = CurrentNamespace!.AsSourceNamespace();
        var method = new SourceMethodSymbol((getter ? "get_" : "set_") + owner.Name,
            getter ? propertyType : Compilation.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty, owner, _containingType, sourceNamespace, locations, references,
            isStatic: owner.IsStatic, methodKind: kind, isVirtual: isVirtual || contract is not null,
            isOverride: inherited is not null, isSealed: isSealed && contract is null,
            isAbstract: isAbstract || contract is not null, declaredAccessibility: accessibility);
        if (!getter)
        {
            var value = new SourceParameterSymbol("value", propertyType, method, _containingType,
                sourceNamespace, locations, references);
            method.SetParameters([value]);
        }

        if (inherited is not null)
            method.SetOverriddenMethod(inherited);

        return method;
    }

    private TypeSymbol BindPropertyStorage(SourcePropertySymbol owner, PropertyDeclarationSyntax declaration,
        TypeSymbol type, BoundExpression? initializer, bool fieldOnly, bool implicitStorage, bool autoAccessors,
        bool mutable, bool hasSetAccessor)
    {
        var fieldType = EnsureTypeValidForField(type, declaration.Type.Type.GetLocation());
        var field = owner.BackingField;
        if (field is null)
        {
            // Init-only and getter-only auto-properties use readonly storage. Custom bodies may write field.
            var writable = fieldOnly || implicitStorage ? mutable : !autoAccessors || hasSetAccessor;
            var name = fieldOnly ? owner.Name : $"<{owner.Name}>k__BackingField";
            field = new SourceFieldSymbol(name, fieldType, owner.IsStatic, writable, false, null,
                _containingType, _containingType, CurrentNamespace!.AsSourceNamespace(),
                [declaration.GetLocation()], [declaration.GetReference()], initializer, Accessibility.Private);
            owner.SetBackingField(field);
        }
        else
        {
            // Rebinding can complete an initializer that referenced a later member.
            field.SetInitializer(initializer);
        }

        if (fieldOnly)
            owner.MarkEmitAsFieldOnly();
        else if (autoAccessors || implicitStorage)
            owner.MarkSynthesizedBackingFieldAccessors();

        return fieldType;
    }
}
