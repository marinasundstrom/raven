using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface TypeBindingServices : TypeSyntaxLookupServices, ElementTypeServices
{
    bool AllowNullableValueTypes { get; }
    (TypeSymbol Type, NamedTypeSymbol? Definition) NormalizeResolvedTypeForTarget(TypeSymbol type, NamedTypeSymbol? definition);
}

internal interface TypeDispatchServices : SignatureTypeServices, CompositionTypeServices
{
    TypeBindingServices Services { get; }
    bool IsUnsafeEnabled { get; }
    Binder.ResolveTypeResult ResolveProjection(AssociatedTypeSyntax syntax);
    Binder.ResolveTypeResult ResolveIdentifier(IdentifierNameSyntax syntax);
    Binder.ResolveTypeResult ResolveGeneric(GenericNameSyntax syntax);
    Binder.ResolveTypeResult ResolveQualified(QualifiedNameSyntax syntax);
}

internal abstract partial class Binder
{
    internal static ResolveTypeResult BindTypeCore<T>(TypeSyntax syntax, T context) where T : TypeDispatchServices
    {
        while (syntax is ParenthesizedTypeSyntax group)
            syntax = group.Type;

        var services = context.Services;
        var result = syntax switch
        {
            AssociatedTypeSyntax projection => context.ResolveProjection(projection),
            IdentifierNameSyntax id => context.ResolveIdentifier(id),
            GenericNameSyntax generic => context.ResolveGeneric(generic),
            QualifiedNameSyntax qualified => context.ResolveQualified(qualified),
            PredefinedTypeSyntax predefined => BindPredefined(services, predefined),
            UnitTypeSyntax => BindUnit(services),
            TupleTypeSyntax tuple => BindTuple(tuple, context),
            UnionTypeSyntax unionType => BindUnion(unionType, context),
            IntersectionTypeSyntax intersection => BindIntersectionConstraint(intersection, context),
            FunctionTypeSyntax function => BindFunction(function, context),
            ArrayTypeSyntax array => BindArray(services, array, context.Resolve(array.ElementType)),
            ByRefTypeSyntax byRef => BindByRef(byRef, context.Resolve(byRef.ElementType)),
            PointerTypeSyntax pointer when !context.IsUnsafeEnabled => Fail(services.ErrorTypeSymbol, pointer, TypeResolutionFailureKind.PointerTypeRequiresUnsafe),
            PointerTypeSyntax pointer => BindPointer(services, pointer, context.Resolve(pointer.ElementType)),
            NullableTypeSyntax nullable => BindNullable(nullable, context.Resolve(nullable.ElementType)),
            _ => Fail(services.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.UnsupportedTypeSyntax)
        };
        return FinishTypeResolution(services, syntax, result);
    }

    private static ResolveTypeResult BindBuiltInType(TypeBindingServices services, TypeSyntax syntax)
        => FinishTypeResolution(services, syntax, syntax is PredefinedTypeSyntax predefined
            ? BindPredefined(services, predefined) : BindUnit(services));

    private static ResolveTypeResult BindUnit(TypeBindingServices services)
        => new() { ResolvedType = services.GetSpecialType(SpecialType.System_Unit) };

    private static ResolveTypeResult BindPredefined(TypeBindingServices services, PredefinedTypeSyntax syntax)
    {
        var special = TypeSyntaxLookup.GetPredefinedSpecialType(services, syntax.Keyword.Kind);
        if (special == SpecialType.None)
            return Fail(services.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.UnknownPredefinedKeyword);

        var type = services.GetSpecialType(special);
        return type is null
            ? Fail(services.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.FrameworkTypeNotFound)
            : new ResolveTypeResult { ResolvedType = type, ResolvedNamedDefinition = type };
    }

    private static ResolveTypeResult FinishTypeResolution(TypeBindingServices services, TypeSyntax syntax, ResolveTypeResult result)
    {
        if (!result.Success)
            return result;

        var (type, definition) = services.NormalizeResolvedTypeForTarget(result.ResolvedType, result.ResolvedNamedDefinition);
        if (!services.AllowNullableValueTypes && IsNullableValueType(type))
            return Fail(services.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.NullableValueTypesNotAllowed);

        return ReferenceEquals(type, result.ResolvedType) && ReferenceEquals(definition, result.ResolvedNamedDefinition)
            ? result
            : result with { ResolvedType = type, ResolvedNamedDefinition = definition };
    }

    private static bool IsNullableValueType(TypeSymbol type)
        => type is NullableTypeSymbol { UnderlyingType.IsValueType: true } ||
           type is NamedTypeSymbol { OriginalDefinition.SpecialType: SpecialType.System_Nullable_T };
}
