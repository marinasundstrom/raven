using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static partial class MemberSignatureDeclarationPass
{
    internal static SourceParameterSymbol CreateSkeletonParameterSymbol(
        SemanticModel semanticModel,
        ParameterSyntax parameter,
        SourceMethodSymbol methodSymbol,
        NamedTypeSymbol containingType)
        => CreateSkeletonParameterSymbol(
            semanticModel,
            parameter,
            methodSymbol,
            containingType,
            methodSymbol.TypeParameters);

    internal static SourceParameterSymbol CreateSkeletonParameterSymbol(
        SemanticModel semanticModel,
        ParameterSyntax parameter,
        Symbol containingSymbol,
        NamedTypeSymbol? containingType,
        ImmutableArray<TypeParameterSymbol> typeParameters,
        TypeSymbol? parameterTypeOverride = null,
        MacroParameterRole macroRole = MacroParameterRole.None)
    {
        var compilation = semanticModel.Compilation;
        var typeSyntax = parameter.TypeAnnotation?.Type;
        var parameterType = parameterTypeOverride ?? (typeSyntax is null
            ? compilation.ErrorTypeSymbol
            : ResolveSkeletonType(semanticModel, typeSyntax, compilation.ErrorTypeSymbol, containingType, typeParameters));
        parameterType = VariadicParameters.Normalize(compilation, parameter, parameterType,
            parameter.Identifier.ValueText, null, out var isVarParams);
        var defaultEvaluation = ParameterDefaults.Evaluate(parameter.DefaultValue, parameterType);
        var hasExplicitDefaultValue = defaultEvaluation.HasExplicitDefaultValue;
        var refKind = ParameterSyntaxUtilities.GetRefKind(parameter);
        var scopedKind = ParameterSyntaxUtilities.GetScopedKind(parameter);
        if (scopedKind == ScopedKind.ScopedValue &&
            parameterType.TypeKind != TypeKind.Error &&
            !SemanticFacts.MayBeRefLike(parameterType))
        {
            semanticModel.ReportDeclarationScopedModifierRequiresRefLikeTypeOrReference(
                parameter.ScopedKeyword.GetLocation());
        }

        return new SourceParameterSymbol(
            parameter.Identifier.ValueText,
            parameterType,
            containingSymbol,
            containingType,
            containingSymbol.ContainingNamespace,
            [parameter.Identifier.GetLocation()],
            [parameter.GetReference()],
            refKind,
            hasExplicitDefaultValue,
            defaultEvaluation.ExplicitDefaultValue,
            isMutable: refKind is RefKind.Ref or RefKind.Out,
            isVarParams: isVarParams,
            scopedKind: scopedKind,
            macroRole: macroRole);
    }

    internal static TypeSymbol ResolveSkeletonType(
        SemanticModel semanticModel,
        TypeSyntax typeSyntax,
        TypeSymbol fallbackType,
        NamedTypeSymbol? containingType = null,
        ImmutableArray<TypeParameterSymbol> methodTypeParameters = default)
        => new SkeletonTypeResolver(semanticModel, fallbackType, containingType, methodTypeParameters).Resolve(typeSyntax);

    private readonly struct SkeletonTypeResolver(SemanticModel model, TypeSymbol fallback,
        NamedTypeSymbol? containingType, ImmutableArray<TypeParameterSymbol> methodTypeParameters)
    {
        internal TypeSymbol Resolve(TypeSyntax syntax) => syntax switch
        {
            AssociatedTypeSyntax { Receiver: IdentifierNameSyntax self } projection when self.Identifier.ValueText == "Self" &&
                containingType?.TypeKind == TypeKind.Interface && AssociatedTypeBinding.Slot(containingType, projection.Member.ValueText) >= 0
                => containingType.TypeParameters[AssociatedTypeBinding.Slot(containingType, projection.Member.ValueText)],
            AssociatedTypeSyntax projection when model.Compilation.HasNativeSelfContract && !methodTypeParameters.IsDefaultOrEmpty &&
                AssociatedTypeBinding.FindOwners(projection, methodTypeParameters.FirstOrDefault(parameter =>
                    parameter.Name == AssociatedTypeBinding.ReceiverName(projection))) is [var owner] => owner.TypeArguments[AssociatedTypeBinding.Slot(owner, projection.Member.ValueText)],
            UnitTypeSyntax => model.Compilation.GetSpecialType(SpecialType.System_Unit),
            PredefinedTypeSyntax predefined => Predefined(predefined),
            ParenthesizedTypeSyntax parenthesized => Resolve(parenthesized.Type),
            ByRefTypeSyntax byRef => Resolve(byRef.ElementType),
            TupleTypeSyntax tuple => Tuple(tuple),
            FunctionTypeSyntax function => Function(function),
            NullableTypeSyntax nullable => Nullable(nullable),
            ArrayTypeSyntax array => Array(array),
            UnionTypeSyntax union => Composition(union.Types, false),
            IntersectionTypeSyntax intersection when model.Compilation.UsesStructuralCompositions =>
                Composition(intersection.Types, true),
            IdentifierNameSyntax identifier => ResolveIdentifierSkeletonType(model, identifier,
                identifier.Identifier.ValueText, containingType, methodTypeParameters, fallback, 0),
            GenericNameSyntax generic => Construct(ResolveIdentifierSkeletonType(model, generic,
                generic.Identifier.ValueText, containingType, methodTypeParameters, fallback,
                generic.TypeArgumentList.Arguments.Count), generic),
            QualifiedNameSyntax qualified => Qualified(qualified),
            _ => fallback
        };

        private TypeSymbol Predefined(PredefinedTypeSyntax syntax)
        {
            var special = TypeSyntaxLookup.GetPredefinedSpecialType(model.Compilation, syntax.Keyword.Kind);
            return special == SpecialType.None ? fallback : model.Compilation.GetSpecialType(special);
        }

        private TypeSymbol Nullable(NullableTypeSyntax syntax)
        {
            var element = Resolve(syntax.ElementType);
            return element.TypeKind == TypeKind.Error ? fallback : element.GetNullableType();
        }

        private TypeSymbol Array(ArrayTypeSyntax syntax)
        {
            var element = Resolve(syntax.ElementType);
            return element.TypeKind == TypeKind.Error ? fallback : Binder.ApplyArrayRanks(model.Compilation, syntax, element);
        }

        private TypeSymbol Tuple(TupleTypeSyntax tuple)
        {
            var syntax = tuple.Elements;
            var elements = new (string?, TypeSymbol)[syntax.Count];
            for (var i = 0; i < elements.Length; i++)
            {
                var element = syntax[i];
                var type = Resolve(element.Type);
                if (type.ContainsErrorType())
                    return fallback;

                elements[i] = (element.NameColon?.Name.Identifier.ValueText, type);
            }

            return model.Compilation.CreateTupleTypeSymbol(elements);
        }

        private TypeSymbol Function(FunctionTypeSyntax function)
        {
            var list = function.ParameterList;
            var parameters = list?.Parameters ?? default;
            var single = list is null ? function.Parameter : null;
            var count = single is null ? parameters.Count : 1;
            TypeSymbol[] types = count == 0 ? [] : new TypeSymbol[count];
            for (var i = 0; i < count; i++)
            {
                var type = Resolve(single ?? parameters[i]);
                if (type.ContainsErrorType())
                    return fallback;

                types[i] = type;
            }

            var result = Resolve(function.ReturnType);
            return result.ContainsErrorType() ? fallback : model.Compilation.CreateFunctionTypeSymbol(types, result);
        }

        private TypeSymbol Composition(SeparatedSyntaxList<TypeSyntax> syntax, bool intersection)
        {
            var count = syntax.Count;
            if (count < (intersection ? 1 : 2))
                return fallback;

            var structural = model.Compilation.UsesStructuralCompositions;
            var types = new TypeSymbol[count];
            for (var i = 0; i < count; i++)
            {
                var type = Resolve(syntax[i]);
                if (intersection)
                {
                    if (type is not (IntersectionTypeSymbol or NamedTypeSymbol { TypeKind: TypeKind.Interface }
                        or NamedTypeSymbol { TypeKind: TypeKind.Class, IsReferenceType: true, IsClosed: false }))
                        return fallback;
                }
                else if (type.TypeKind == TypeKind.Error || (structural && !CompositionTypeBounds.IsUnionAlternative(type)))
                    return fallback;

                types[i] = type;
            }

            if (intersection)
                return model.Compilation.CreateIntersectionTypeSymbol(types);
            if (structural)
                return model.Compilation.CreateStructuralUnionTypeSymbol(types);

            TypeBindingRuntime runtime = model.Compilation;
            return runtime.CreateCarrierUnion(types) ?? fallback;
        }

        private TypeSymbol Qualified(QualifiedNameSyntax qualified)
        {
            if (!TryGetQualifiedMetadataName(qualified, out var metadataName))
                return fallback;

            var generic = qualified.Right as GenericNameSyntax;
            var resolved = ResolveExactImportedSkeletonType(model.Compilation, metadataName, generic?.TypeArgumentList.Arguments.Count);
            return generic is null ? resolved ?? fallback : Construct(resolved, generic);
        }

        private TypeSymbol Construct(TypeSymbol? definition, GenericNameSyntax generic)
        {
            var arguments = generic.TypeArgumentList.Arguments;
            if (definition is not NamedTypeSymbol named || named.Arity != arguments.Count)
                return fallback;

            var types = new TypeSymbol[arguments.Count];
            for (var i = 0; i < types.Length; i++)
            {
                var type = Resolve(arguments[i].Type);
                if (type.TypeKind == TypeKind.Error)
                    return fallback;

                types[i] = type;
            }

            return named.Construct(types);
        }
    }
}
