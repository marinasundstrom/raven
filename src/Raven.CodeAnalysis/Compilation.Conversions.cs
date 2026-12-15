using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation : UserDefinedConversionServices, NullableConversionServices
{
    Conversion StandardConversionServices.ClassifyStandard(TypeSymbol source, TypeSymbol destination) =>
        ClassifyConversion(source, destination, includeUserDefined: false);

    private ImmutableArray<MethodSymbol> _extensionConversionOperators;
    private bool _extensionConversionOperatorsInitialized;
    private readonly ConcurrentDictionary<ConversionCacheKey, Conversion> _conversionCache = new(new ConversionCacheKeyComparer());

    public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined = true)
    {
        if (source is null || destination is null)
            return Conversion.None;

        // Declaration binding can query conversions before source base/interface
        // relationships are complete. Do not retain those provisional answers.
        if (!SourceDeclarationsComplete)
            return ClassifyConversionCore(source, destination, includeUserDefined);

        var key = new ConversionCacheKey(source, destination, includeUserDefined);
        if (_conversionCache.TryGetValue(key, out var cached))
            return cached;

        var conversion = ClassifyConversionCore(source, destination, includeUserDefined);
        return _conversionCache.GetOrAdd(key, conversion);
    }

    internal Conversion ClassifyCheckedConversion(TypeSymbol source, TypeSymbol destination)
        => ClassifyConversionCore(source, destination, isChecked: true);

    private static bool IsSystemNullableDefinition(NamedTypeSymbol named)
        => named.SpecialType == SpecialType.System_Nullable_T
           || (named.Arity == 1
               && named.Name == "Nullable"
               && named.ContainingNamespace?.ToDisplayString() == "System");

    internal static TypeSymbol NormalizeExplicitNullableGeneric(TypeSymbol type)
    {
        if (type is NamedTypeSymbol named &&
            IsSystemNullableDefinition(named) &&
            named.TypeArguments.Length == 1)
        {
            var underlying = named.TypeArguments[0];
            return underlying.IsNullable ? underlying : underlying.GetNullableType();
        }

        return type;
    }

    private Conversion ClassifyConversionCore(TypeSymbol source, TypeSymbol destination, bool includeUserDefined = true, bool isChecked = false)
    {
        if (source is null || destination is null)
            return Conversion.None;

        var aliasInvolved = source.IsAlias || destination.IsAlias;
        source = StandardConversion.Unalias(source);
        destination = StandardConversion.Unalias(destination);

        if (Options.UseGraphemeChar)
        {
            var from = source.UnwrapLiteralType().SpecialType;
            var to = destination.UnwrapLiteralType().SpecialType;
            if (from != to && ((from == SpecialType.System_Char && NumericConversion.IsNumeric(to))
                || (to == SpecialType.System_Char && NumericConversion.IsNumeric(from))))
                return Conversion.None;
        }

        source = NormalizeExplicitNullableGeneric(source);
        destination = NormalizeExplicitNullableGeneric(destination);

        // Unconstrained T? retains its annotation after substitution, but T = a
        // value type does not introduce Nullable<T>. Classify that representation
        // as the underlying value in both directions.
        if (source is NullableTypeSymbol { UnderlyingType.IsValueType: true } annotatedSource &&
            annotatedSource.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType)
            source = annotatedSource.UnderlyingType;
        if (destination is NullableTypeSymbol { UnderlyingType.IsValueType: true } annotatedDestination &&
            annotatedDestination.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType)
            destination = annotatedDestination.UnderlyingType;

        if (destination is null)
            return Conversion.None;

        static bool TryGetExpressionTreeDelegateType(TypeSymbol type, [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out NamedTypeSymbol? delegateType)
        => ExpressionTreeTypes.TryGetDelegateType(type, out delegateType);

        if (source.SpecialType is SpecialType.System_Unit &&
            destination.SpecialType is SpecialType.System_Void ||
            source.SpecialType is SpecialType.System_Void &&
            destination.SpecialType is SpecialType.System_Unit)
        {
            return Finalize(new Conversion(isImplicit: true, isIdentity: true));
        }

        Conversion Finalize(Conversion conversion)
        {
            if (!conversion.Exists)
                return conversion;

            return conversion.WithAlias(aliasInvolved);
        }

        if (SymbolEqualityComparer.Default.Equals(source, destination))
            return Finalize(new Conversion(isImplicit: true, isIdentity: true));

        // neoCLR's owned erased carrier is independent of Object boxing. Only the
        // selected core owner participates; similarly named application types do not.
        if (_target.RuntimeContract.ErasedValueCarrierMetadataName is { } carrierName &&
            source is NamedTypeSymbol { IsValueType: true, Arity: 0 } carrier &&
            carrier.ToFullyQualifiedMetadataName() == carrierName &&
            SymbolEqualityComparer.Default.Equals(carrier.ContainingAssembly,
                GetSpecialType(SpecialType.System_Object).ContainingAssembly) &&
            destination.SpecialType != SpecialType.System_Void &&
            destination.TypeKind is not (TypeKind.Error or TypeKind.Pointer) &&
            destination is not NamedTypeSymbol { IsRefLikeType: true })
            return Finalize(new Conversion(isUnboxing: true));

        if (source is IntersectionTypeSymbol or StructuralUnionTypeSymbol || destination is IntersectionTypeSymbol or StructuralUnionTypeSymbol)
            return Finalize(StructuralCompositionConversion.Classify(this, source, destination));

        if (TryGetExpressionTreeDelegateType(destination, out var expressionTreeDelegate) &&
            source is NamedTypeSymbol sourceDelegate &&
            (sourceDelegate.TypeKind == TypeKind.Delegate || sourceDelegate.GetDelegateInvokeMethod() is not null) &&
            SymbolEqualityComparer.Default.Equals(sourceDelegate, expressionTreeDelegate))
        {
            return Finalize(new Conversion(isImplicit: true, isReference: true));
        }

        if (source.ContainsErrorType() || destination.ContainsErrorType())
            return Finalize(new Conversion(isImplicit: true, isIdentity: true));

        if (source is LiteralTypeSymbol litSrc && destination is LiteralTypeSymbol litDest)
            return Equals(litSrc.ConstantValue, litDest.ConstantValue)
                ? Finalize(new Conversion(isImplicit: true, isIdentity: true))
                : Conversion.None;

        if (destination is LiteralTypeSymbol)
            return Conversion.None;

        // Implicit constant numeric conversions (C#-style):
        // An integral constant expression of type int can be implicitly converted to certain smaller integral types
        // (e.g. byte/char) if the value is within the target type's range.
        if (source is LiteralTypeSymbol literalSource)
        {
            // Unwrap literal sources to their underlying numeric type.
            var underlying = literalSource.UnderlyingType;
            // Integer constant zero has the standard implicit enumeration conversion.
            // Nullable destinations recurse through this rule when classifying their underlying type.
            if (destination.TypeKind == TypeKind.Enum &&
                (NumericConversion.IsFixedIntegral(underlying.SpecialType) || underlying.SpecialType is SpecialType.System_IntPtr or SpecialType.System_UIntPtr) &&
                literalSource.ConstantValue switch
                {
                    sbyte or byte or short or ushort or int or uint or long or ulong => System.Convert.ToDecimal(literalSource.ConstantValue) == 0,
                    nint value => value == 0,
                    nuint value => value == 0,
                    _ => false,
                })
            {
                return Finalize(new Conversion(isImplicit: true, isNumeric: true));
            }

            if (underlying.SpecialType == SpecialType.System_Int32 &&
                NumericConversion.FitsInt32Constant(literalSource.ConstantValue, destination.SpecialType))
                return Finalize(new Conversion(isImplicit: true, isNumeric: true));
        }

        if (source is NamedTypeSymbol { OriginalDefinition: { } taskSourceDefinition } taskSourceNamed &&
            taskSourceNamed.TypeKind != TypeKind.Error &&
            taskSourceDefinition.SpecialType == SpecialType.System_Threading_Tasks_Task_T &&
            taskSourceNamed.TypeArguments.Length == 1 &&
            taskSourceNamed.TypeArguments[0] is { } taskSourceArgument &&
            taskSourceArgument.SpecialType == SpecialType.System_Unit &&
            destination.SpecialType == SpecialType.System_Threading_Tasks_Task)
        {
            return Finalize(new Conversion(isImplicit: true, isIdentity: true));
        }

        if (destination is NamedTypeSymbol { OriginalDefinition: { } taskDestinationDefinition } taskDestinationNamed &&
            taskDestinationNamed.TypeKind != TypeKind.Error &&
            taskDestinationDefinition.SpecialType == SpecialType.System_Threading_Tasks_Task_T &&
            taskDestinationNamed.TypeArguments.Length == 1 &&
            taskDestinationNamed.TypeArguments[0] is { } taskDestinationArgument &&
            taskDestinationArgument.SpecialType == SpecialType.System_Unit &&
            source.SpecialType == SpecialType.System_Threading_Tasks_Task)
        {
            return Finalize(new Conversion(isImplicit: true, isIdentity: true));
        }

        if (UnionFacts.IsStandardCarrierWidening(source, destination))
            return Finalize(new Conversion(isImplicit: true, isDiscriminatedUnion: true));

        var sourceUnionCase = source.TryGetUnionCase();
        var destinationUnion = destination.TryGetUnion();
        var sourceUnionForCase = ResolveSourceUnionForCase(source, sourceUnionCase);
        if (sourceUnionCase is not null &&
            sourceUnionForCase is not null &&
            destinationUnion is not null &&
            (SymbolEqualityComparer.Default.Equals(sourceUnionForCase, destinationUnion) ||
             (SymbolEqualityComparer.Default.Equals(sourceUnionForCase.OriginalDefinition, destinationUnion.OriginalDefinition) &&
              // For same-family unions, only allow when concrete type args at each position are
              // compatible. A type parameter at either position is freely compatible; two concrete
              // args must be equal. This prevents Ok<int> → Result<(), E> while still allowing
              // Error<E> → Result<T[], E> (type params) and Ok<int> → Result<int, string> (E open).
              TypeArgumentsAreCompatible(sourceUnionForCase, (TypeSymbol)destinationUnion))))
        {
            var unionConstructor = FindUnionCarrierConstructor(source, destination);
            if (unionConstructor is not null)
            {
                return Finalize(new Conversion(
                    isImplicit: true,
                    isDiscriminatedUnion: true,
                    isUserDefined: false,
                    methodSymbol: null,
                    constructorSymbol: unionConstructor));
            }
        }

        if (sourceUnionCase is not null &&
            sourceUnionForCase is not null &&
            destinationUnion is not null &&
            SymbolEqualityComparer.Default.Equals(sourceUnionForCase.OriginalDefinition, destinationUnion.OriginalDefinition) &&
            !TypeArgumentsAreCompatible(sourceUnionForCase, (TypeSymbol)destinationUnion))
        {
            return Conversion.None;
        }

        if (destinationUnion is NamedTypeSymbol providerUnion &&
            UnionFacts.GetMemberProvider(providerUnion) is not null &&
            (source.TypeKind != TypeKind.Null || providerUnion.IsValueType))
        {
            var factories = UnionFacts.GetProviderFactories(providerUnion);
            var exact = factories.Where(factory => SymbolEqualityComparer.Default.Equals(
                factory.Parameters[0].GetByRefElementType(), source)).ToArray();
            var applicable = exact.Length > 0 ? exact : factories.Where(factory =>
                ClassifyConversion(source, factory.Parameters[0].GetByRefElementType(), includeUserDefined: false)
                    is { Exists: true, IsImplicit: true }).ToArray();
            if (applicable.Length == 1)
                return Finalize(new Conversion(isImplicit: true, isDiscriminatedUnion: true, methodSymbol: applicable[0]));
        }

        if (source.TypeKind != TypeKind.Null &&
            destinationUnion is not null &&
            (sourceUnionCase is null || sourceUnionForCase is null))
        {
            var fallbackUnionConstructor = FindUnionCarrierConstructor(source, destination);
            if (fallbackUnionConstructor is not null)
            {
                return Finalize(new Conversion(
                    isImplicit: true,
                    isDiscriminatedUnion: true,
                    isUserDefined: false,
                    methodSymbol: null,
                    constructorSymbol: fallbackUnionConstructor));
            }
        }

        if (source is NamedTypeSymbol sourceNamedUnion &&
            sourceNamedUnion.TryGetUnion() is not null &&
            destination is TypeSymbol destinationMemberType &&
            FindUnionTryGetValueMethod(sourceNamedUnion, destinationMemberType) is not null)
        {
            return Finalize(new Conversion(
                isImplicit: false,
                isDiscriminatedUnion: true,
                isUserDefined: false,
                methodSymbol: null,
                constructorSymbol: null));
        }

        bool ElementTypesAreCompatible(TypeSymbol sourceElement, TypeSymbol destinationElement)
        {
            if (!StandardConversion.Unalias(sourceElement).MetadataIdentityEquals(StandardConversion.Unalias(destinationElement)))
                return false;

            aliasInvolved |= sourceElement.IsAlias || destinationElement.IsAlias;
            return true;
        }

        static bool IsPointerInteger(TypeSymbol type)
            => type.SpecialType is SpecialType.System_SByte or SpecialType.System_Byte or
                SpecialType.System_Int16 or SpecialType.System_UInt16 or SpecialType.System_Int32 or
                SpecialType.System_UInt32 or SpecialType.System_Int64 or SpecialType.System_UInt64 or
                SpecialType.System_IntPtr or SpecialType.System_UIntPtr;

        if (source is PointerTypeSymbol && IsPointerInteger(destination) ||
            destination is PointerTypeSymbol && IsPointerInteger(source))
            return Finalize(new Conversion(isImplicit: false, isPointer: true));

        // A native address may be reinterpreted explicitly without changing its bits.
        // Erasing the pointee to void is the one implicit non-identity pointer conversion.
        if (source is PointerTypeSymbol && destination is PointerTypeSymbol pointerTarget)
            return Finalize(new Conversion(
                isImplicit: pointerTarget.PointedAtType.SpecialType == SpecialType.System_Void,
                isPointer: true));

        if (source is AddressTypeSymbol addressSource)
        {
            if (destination is RefTypeSymbol refTypeDestination &&
                ElementTypesAreCompatible(addressSource.ReferencedType, refTypeDestination.ElementType))
            {
                return Finalize(new Conversion(isImplicit: true));
            }

            if (destination is PointerTypeSymbol addressPointerDestination &&
                ElementTypesAreCompatible(addressSource.ReferencedType, addressPointerDestination.PointedAtType))
            {
                return Finalize(new Conversion(isImplicit: true, isPointer: true));
            }
        }

        if (source is RefTypeSymbol refTypeSource &&
            destination is PointerTypeSymbol pointerDestination &&
            ElementTypesAreCompatible(refTypeSource.ElementType, pointerDestination.PointedAtType))
        {
            return Finalize(new Conversion(isImplicit: true, isPointer: true));
        }

        if (source is ArrayTypeSymbol sourceArray && destination is ArrayTypeSymbol destinationArray)
            return Finalize(ArrayConversion.Classify(this, sourceArray, destinationArray, Options.AllowArrayCovariance));

        if (source.MetadataIdentityEquals(destination) &&
            !Conversion.IsNullable(source) &&
            !Conversion.IsNullable(destination))
        {
            return Finalize(new Conversion(isImplicit: true, isIdentity: true));
        }

        if (source.TypeKind == TypeKind.Null)
        {
            if (destination.TypeKind == TypeKind.Nullable)
                return Finalize(new Conversion(isImplicit: true, isReference: true));

            return Conversion.None;
        }

        if (source is NullableTypeSymbol || destination is NullableTypeSymbol)
        {
            var nullable = NullableConversion.Classify(this, source, destination, includeUserDefined);
            if (nullable.Exists)
                return Finalize(nullable);
        }

        if (source.SpecialType == SpecialType.System_Void)
            return Conversion.None;

        if (SemanticFacts.MayBeRefLike(source) && destination.IsReferenceType)
            return Conversion.None;

        var boxing = BoxingConversion.Classify(source, destination, SupportsFunctionReturnTypeProjection);
        if (boxing.Exists)
            return Finalize(boxing);

        var objType = GetSpecialType(SpecialType.System_Object);

        if (destination.MetadataIdentityEquals(objType))
        {
            if (source.MetadataIdentityEquals(objType))
            {
                return Conversion.None;
            }

            return Finalize(new Conversion(
                isImplicit: true,
                isReference: !source.IsValueType,
                isBoxing: source.IsValueType));
        }

        if (source is LiteralTypeSymbol litSrc2)
            return Finalize(ClassifyConversion(litSrc2.UnderlyingType, destination, includeUserDefined));

        if (ImplicitReferenceConversion.Exists(this, source, destination))
        {
            return Finalize(new Conversion(isImplicit: true, isReference: true));
        }

        if (ExplicitReferenceConversion.Exists(source, destination))
        {
            return Finalize(new Conversion(isImplicit: false, isReference: true));
        }

        // C#-style explicit enum conversions:
        // - enum -> any integral type
        // - any integral type -> enum
        // - enum -> enum
        // Treat them as explicit numeric conversions for ranking and diagnostics.
        if (source is NamedTypeSymbol sourceNamedEnum &&
            sourceNamedEnum.TypeKind == TypeKind.Enum &&
            (NumericConversion.IsFixedIntegral(destination.SpecialType) ||
             destination is NamedTypeSymbol { TypeKind: TypeKind.Enum }))
        {
            return Finalize(new Conversion(isImplicit: false, isNumeric: true));
        }

        if (destination is NamedTypeSymbol destNamedEnum &&
            destNamedEnum.TypeKind == TypeKind.Enum &&
            NumericConversion.IsFixedIntegral(source.SpecialType))
        {
            return Finalize(new Conversion(isImplicit: false, isNumeric: true));
        }

        var numeric = NumericConversion.Classify(source.SpecialType, destination.SpecialType);
        if (numeric.Exists)
            return Finalize(numeric);

        if (includeUserDefined &&
            TryClassifyCovariantReadOnlySpanConversion(source, destination, out var covariantReadOnlySpanConversion))
        {
            return Finalize(covariantReadOnlySpanConversion);
        }

        if (includeUserDefined)
        {
            var userDefined = UserDefinedConversion.Classify(this, source, destination, isChecked);
            if (userDefined.Exists)
                return Finalize(userDefined);
        }

        if (source.TryGetUnionCase() is { } unionCase &&
            !SymbolEqualityComparer.Default.Equals(source, unionCase.Union))
        {
            var unionConversion = ClassifyConversion(unionCase.Union, destination, includeUserDefined);
            if (unionConversion.Exists)
                return unionConversion;
        }

        return Conversion.None;
    }

    bool UserDefinedConversionServices.MatchesUnionCase(TypeSymbol sourceType, TypeSymbol parameterType)
    {
        var sourceCase = sourceType.TryGetUnionCase();
        var parameterUnion = parameterType.TryGetUnion();
        var sourceUnion = ResolveSourceUnionForCase(sourceType, sourceCase);

        if (sourceCase is null || sourceUnion is null || parameterUnion is null)
            return false;

        if (SymbolEqualityComparer.Default.Equals(sourceUnion, parameterUnion))
            return true;

        if (!SymbolEqualityComparer.Default.Equals(sourceUnion.OriginalDefinition, parameterUnion.OriginalDefinition))
            return false;

        return TypeArgumentsAreCompatible(sourceUnion, (TypeSymbol)parameterUnion);
    }

    private static TypeSymbol? ResolveSourceUnionForCase(TypeSymbol sourceType, UnionCaseTypeSymbol? sourceCase)
    {
        if (sourceCase is null || sourceCase.Union is not NamedTypeSymbol sourceUnion)
            return null;

        if (sourceType is NamedTypeSymbol sourceNamed &&
            UnionCarrierInference.Project(sourceNamed, sourceCase) is { } projectedUnion)
        {
            return projectedUnion;
        }

        return sourceUnion;
    }

    private bool TryClassifyCovariantReadOnlySpanConversion(
        TypeSymbol source,
        TypeSymbol destination,
        out Conversion conversion)
    {
        conversion = Conversion.None;

        if (!TryGetReadOnlySpanElementType(destination, out var destinationElementType) ||
            !TryGetSpanConversionSourceElementType(source, out var sourceElementType) ||
            SymbolEqualityComparer.Default.Equals(sourceElementType, destinationElementType))
        {
            return false;
        }

        var elementConversion = ClassifyConversion(
            sourceElementType,
            destinationElementType,
            includeUserDefined: false);

        if (!elementConversion.IsImplicit || !elementConversion.IsReference)
            return false;

        var destinationNamed = (NamedTypeSymbol)destination;
        var castUp = destinationNamed
            .GetMembers("CastUp")
            .OfType<MethodSymbol>()
            .FirstOrDefault(static method =>
                method.IsStatic &&
                method.Arity == 1 &&
                method.Parameters.Length == 1);

        if (castUp is null)
            return false;

        var constructedCastUp = castUp.Construct(sourceElementType);
        conversion = new Conversion(
            isImplicit: true,
            isUserDefined: true,
            methodSymbol: constructedCastUp);
        return true;
    }

    private static bool TryGetReadOnlySpanElementType(
        TypeSymbol type,
        out TypeSymbol elementType)
    {
        elementType = null!;

        if (type is not NamedTypeSymbol named ||
            named.TypeArguments.Length != 1 ||
            named.Name != "ReadOnlySpan" ||
            named.ContainingNamespace?.ToDisplayString() != "System")
        {
            return false;
        }

        elementType = named.TypeArguments[0];
        return true;
    }

    private static bool TryGetSpanConversionSourceElementType(
        TypeSymbol type,
        out TypeSymbol elementType)
    {
        if (type is ArrayTypeSymbol { Rank: 1 } array)
        {
            elementType = array.ElementType;
            return true;
        }

        elementType = null!;
        if (type is not NamedTypeSymbol named ||
            named.TypeArguments.Length != 1 ||
            named.ContainingNamespace?.ToDisplayString() != "System" ||
            named.Name is not ("Span" or "ReadOnlySpan"))
        {
            return false;
        }

        elementType = named.TypeArguments[0];
        return true;
    }

    private readonly record struct ConversionCacheKey(
        TypeSymbol Source,
        TypeSymbol Destination,
        bool IncludeUserDefined);

    private sealed class ConversionCacheKeyComparer : IEqualityComparer<ConversionCacheKey>
    {
        public bool Equals(ConversionCacheKey x, ConversionCacheKey y)
        {
            return x.IncludeUserDefined == y.IncludeUserDefined &&
                x.Source.GetNullableAbiProjection() == y.Source.GetNullableAbiProjection() &&
                x.Destination.GetNullableAbiProjection() == y.Destination.GetNullableAbiProjection() &&
                SymbolEqualityComparer.Default.Equals(x.Source, y.Source) &&
                SymbolEqualityComparer.Default.Equals(x.Destination, y.Destination);
        }

        public int GetHashCode(ConversionCacheKey obj)
        {
            return HashCode.Combine(
                SymbolEqualityComparer.Default.GetHashCode(obj.Source),
                SymbolEqualityComparer.Default.GetHashCode(obj.Destination),
                obj.IncludeUserDefined,
                obj.Source.GetNullableAbiProjection(),
                obj.Destination.GetNullableAbiProjection());
        }
    }

    IEnumerable<MethodSymbol> UserDefinedConversionServices.Extensions(TypeSymbol source, TypeSymbol destination)
    {
        var extensionOperators = GetExtensionConversionOperators();
        if (extensionOperators.IsDefaultOrEmpty)
            yield break;

        var seen = new HashSet<MethodSymbol>(SymbolEqualityComparer.Default);
        var receiverTypes = ImmutableArray.CreateBuilder<TypeSymbol>(4);
        receiverTypes.Add(source);
        receiverTypes.Add(destination);

        if (source.TryGetUnionCase() is { } sourceUnionCase)
            receiverTypes.Add(sourceUnionCase.Union);
        if (destination.TryGetUnionCase() is { } destinationUnionCase)
            receiverTypes.Add(destinationUnionCase.Union);

        foreach (var method in extensionOperators)
        {
            MethodSymbol? constructed = null;

            foreach (var receiverType in receiverTypes)
            {
                constructed = TryConstructExtensionConversion(method, receiverType);
                if (constructed is not null)
                    break;
            }
            if (constructed is null && !IsOpenGenericConversionMethod(method))
                constructed = method;

            if (constructed is not null && seen.Add(constructed))
                yield return constructed;
        }

        static bool IsOpenGenericConversionMethod(MethodSymbol method)
        {
            if (!method.TypeParameters.IsDefaultOrEmpty && method.TypeParameters.Length > 0)
                return true;

            if (method.ContainingType is not NamedTypeSymbol containingType || !containingType.IsGenericType)
                return false;

            var typeArguments = containingType.TypeArguments;
            if (!typeArguments.IsDefaultOrEmpty && typeArguments.Length > 0)
                return typeArguments.Any(static argument => argument is TypeParameterSymbol);

            return !containingType.TypeParameters.IsDefaultOrEmpty && containingType.TypeParameters.Length > 0;
        }
    }

    private ImmutableArray<MethodSymbol> GetExtensionConversionOperators()
    {
        if (_extensionConversionOperatorsInitialized)
            return _extensionConversionOperators;

        _extensionConversionOperatorsInitialized = true;

        var builder = ImmutableArray.CreateBuilder<MethodSymbol>();
        var members = SymbolLookup.GetExtensionConversionContainers();

        foreach (var type in members)
        {
            foreach (var member in type.GetMembers("op_Implicit").Concat(type.GetMembers("op_Explicit")))
            {
                if (member is not MethodSymbol method)
                    continue;

                if (method.MethodKind is not MethodKind.Conversion)
                    continue;

                if (!TryGetExtensionConversionReceiverType(method, out _))
                    continue;

                builder.Add(method);
            }
        }

        _extensionConversionOperators = builder.ToImmutable();
        return _extensionConversionOperators;

        static bool TryGetExtensionConversionReceiverType(MethodSymbol method, out TypeSymbol? receiverType)
        {
            try
            {
                receiverType = method.GetExtensionReceiverType();
                return receiverType is not null;
            }
            catch (InvalidOperationException)
            {
                receiverType = null;
                return false;
            }
        }
    }

    private MethodSymbol? TryConstructExtensionConversion(MethodSymbol method, TypeSymbol receiverType)
    {
        var extensionReceiverType = method.GetExtensionReceiverType();
        if (extensionReceiverType is null)
            return null;

        if (receiverType is null || receiverType.TypeKind == TypeKind.Error)
            return null;

        var methodDefinition = method.OriginalDefinition ?? method;
        var substitutions = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);

        if (!new ExtensionReceiverInference(this, includeUserDefined: false).TryUnify(extensionReceiverType, receiverType, substitutions))
            return null;

        if (!methodDefinition.TypeParameters.IsDefaultOrEmpty && methodDefinition.TypeParameters.Length > 0)
        {
            var methodTypeArguments = new TypeSymbol[methodDefinition.TypeParameters.Length];

            for (int i = 0; i < methodDefinition.TypeParameters.Length; i++)
            {
                var typeParameter = methodDefinition.TypeParameters[i];
                if (!TryGetMethodSubstitution(substitutions, typeParameter, out var typeArgument))
                    return null;

                methodTypeArguments[i] = typeArgument;
            }

            if (!SatisfiesTypeParameterConstraints(methodDefinition.TypeParameters, methodTypeArguments))
                return null;

            if (!SatisfiesContainingTypeConstraints(methodDefinition, substitutions))
                return null;

            return methodDefinition.Construct(methodTypeArguments);
        }

        if (methodDefinition.ContainingType is not NamedTypeSymbol container)
            return null;

        var containerDefinition = container.ConstructedFrom as NamedTypeSymbol ?? container;
        if (!containerDefinition.IsGenericType ||
            containerDefinition.TypeParameters.IsDefaultOrEmpty ||
            containerDefinition.TypeParameters.Length == 0)
        {
            return method;
        }

        var typeArguments = new TypeSymbol[containerDefinition.TypeParameters.Length];

        for (int i = 0; i < containerDefinition.TypeParameters.Length; i++)
        {
            var typeParameter = containerDefinition.TypeParameters[i];
            if (!substitutions.TryGetValue(typeParameter, out var typeArgument))
                return null;

            typeArguments[i] = typeArgument;
        }

        if (!SatisfiesTypeParameterConstraints(containerDefinition.TypeParameters, typeArguments))
            return null;

        if (containerDefinition.Construct(typeArguments) is not NamedTypeSymbol constructedContainer)
            return null;

        var originalDefinition = methodDefinition;

        foreach (var candidate in constructedContainer.GetMembers(method.Name).OfType<MethodSymbol>())
        {
            var candidateOriginal = candidate.OriginalDefinition ?? candidate;
            if (SymbolEqualityComparer.Default.Equals(candidateOriginal, originalDefinition))
                return candidate;
        }

        return null;

        static bool TryGetMethodSubstitution(
            Dictionary<TypeParameterSymbol, TypeSymbol> substitutions,
            TypeParameterSymbol methodParameter,
            out TypeSymbol typeArgument)
        {
            if (substitutions.TryGetValue(methodParameter, out typeArgument))
                return true;

            foreach (var (parameter, argument) in substitutions)
            {
                if (string.Equals(parameter.Name, methodParameter.Name, StringComparison.Ordinal) &&
                    parameter.Ordinal == methodParameter.Ordinal)
                {
                    typeArgument = argument;
                    return true;
                }
            }

            typeArgument = null!;
            return false;
        }
    }

    private static bool SatisfiesTypeParameterConstraints(
        ImmutableArray<TypeParameterSymbol> typeParameters,
        TypeSymbol[] typeArguments)
    {
        if (typeParameters.Length != typeArguments.Length)
            return false;

        for (int i = 0; i < typeParameters.Length; i++)
        {
            if (!typeArguments[i].SatisfiesConstraints(typeParameters[i]))
                return false;
        }

        return true;
    }

    private static bool SatisfiesContainingTypeConstraints(
        MethodSymbol methodDefinition,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        if (methodDefinition.ContainingType is not NamedTypeSymbol containingType)
            return true;

        var containerDefinition = containingType.ConstructedFrom as NamedTypeSymbol ?? containingType;
        if (!containerDefinition.IsGenericType || containerDefinition.TypeParameters.IsDefaultOrEmpty)
            return true;

        var typeArguments = new TypeSymbol[containerDefinition.TypeParameters.Length];

        for (int i = 0; i < containerDefinition.TypeParameters.Length; i++)
        {
            var typeParameter = containerDefinition.TypeParameters[i];
            if (!substitutions.TryGetValue(typeParameter, out var typeArgument))
                return false;

            typeArguments[i] = typeArgument;
        }

        return SatisfiesTypeParameterConstraints(containerDefinition.TypeParameters, typeArguments);
    }

    private static MethodSymbol? FindDiscriminatedUnionConversionMethod(TypeSymbol source, TypeSymbol destination)
    {
        if (destination is NamedTypeSymbol destinationNamed)
        {
            var method = FindMatchingConversion(destinationNamed, source, destination);
            if (method is not null)
                return method;
        }

        if (source is NamedTypeSymbol sourceNamed)
        {
            var method = FindMatchingConversion(sourceNamed, source, destination);
            if (method is not null)
                return method;
        }

        return null;

        static MethodSymbol? FindMatchingConversion(
            NamedTypeSymbol owner,
            TypeSymbol sourceType,
            TypeSymbol destinationType)
        {
            foreach (var member in owner.GetMembers("op_Implicit"))
            {
                if (member is not MethodSymbol method)
                    continue;

                if (method.MethodKind is not MethodKind.Conversion)
                    continue;

                if (method.Parameters.Length != 1)
                    continue;

                var parameterType = method.Parameters[0].Type;
                if (parameterType is null || method.ReturnType is null)
                    continue;

                if (!SymbolEqualityComparer.Default.Equals(parameterType, sourceType) &&
                    !SymbolEqualityComparer.Default.Equals(
                        parameterType.OriginalDefinition ?? parameterType,
                        sourceType.OriginalDefinition ?? sourceType))
                    continue;

                if (!SymbolEqualityComparer.Default.Equals(method.ReturnType, destinationType) &&
                    !SymbolEqualityComparer.Default.Equals(
                        method.ReturnType.OriginalDefinition ?? method.ReturnType,
                        destinationType.OriginalDefinition ?? destinationType))
                    continue;

                return method;
            }

            return null;
        }
    }

    private MethodSymbol? FindUnionCarrierConstructor(TypeSymbol source, TypeSymbol destination)
    {
        if (destination is not NamedTypeSymbol destinationNamed)
            return null;

        if (UnionFacts.GetMemberProvider(destinationNamed) is not null)
            return null;

        var sourceCase = source.TryGetUnionCase();
        var sourceDefinition = source.OriginalDefinition ?? source;
        var sourceCaseDefinition = (sourceCase as TypeSymbol)?.OriginalDefinition ?? sourceCase as TypeSymbol;

        foreach (var candidate in destinationNamed.Constructors)
        {
            if (candidate.IsStatic || candidate.Parameters.Length != 1)
                continue;

            var parameterType = candidate.Parameters[0].Type;
            if (SymbolEqualityComparer.Default.Equals(parameterType, source))
                return EnsureConstructedConstructor(candidate, destinationNamed);

            var parameterDefinition = parameterType.OriginalDefinition ?? parameterType;
            if (SymbolEqualityComparer.Default.Equals(parameterDefinition, sourceDefinition) &&
                TypeArgumentsAreCompatible(source, parameterType))
            {
                return EnsureConstructedConstructor(candidate, destinationNamed);
            }

            if (sourceCaseDefinition is not null &&
                SymbolEqualityComparer.Default.Equals(parameterDefinition, sourceCaseDefinition) &&
                TypeArgumentsAreCompatible(source, parameterType))
            {
                return EnsureConstructedConstructor(candidate, destinationNamed);
            }

            var parameterConversion = ClassifyConversion(source, parameterType, includeUserDefined: false);
            if (parameterConversion is { Exists: true, IsImplicit: true })
                return EnsureConstructedConstructor(candidate, destinationNamed);
        }

        return null;

        static MethodSymbol EnsureConstructedConstructor(MethodSymbol constructorSymbol, NamedTypeSymbol targetUnionType)
        {
            if (constructorSymbol is SubstitutedMethodSymbol or ConstructedMethodSymbol)
                return constructorSymbol;

            if (targetUnionType is not ConstructedNamedTypeSymbol constructedType)
                return constructorSymbol;

            if (constructedType.ConstructedFrom is not NamedTypeSymbol constructedDefinition)
                return constructorSymbol;

            if (constructorSymbol.ContainingType is not NamedTypeSymbol constructorContainingType)
                return constructorSymbol;

            var constructorContainingDefinition = constructorContainingType.OriginalDefinition as NamedTypeSymbol ?? constructorContainingType;
            if (!SymbolEqualityComparer.Default.Equals(constructorContainingDefinition, constructedDefinition))
                return constructorSymbol;

            return new SubstitutedMethodSymbol(constructorSymbol, constructedType);
        }
    }

    // Returns true when, for each type argument position, at least one side is a type parameter
    // (freely compatible) or both concrete args are equal. This allows Error<E> → Result<T,E>
    // (type params) and Ok<int> → Result<int,string> (E open on source side) while blocking
    // Ok<int> → Result<(),string> (int ≠ () in the same position).
    private static bool TypeArgumentsAreCompatible(TypeSymbol sourceType, TypeSymbol destinationType)
    {
        if (sourceType is not NamedTypeSymbol sourceNamed ||
            destinationType is not NamedTypeSymbol destinationNamed)
        {
            return true;
        }

        var sourceArguments = sourceNamed.TypeArguments;
        var destinationArguments = destinationNamed.TypeArguments;

        if (sourceArguments.Length != destinationArguments.Length)
            return false;

        for (var i = 0; i < sourceArguments.Length; i++)
        {
            if (sourceArguments[i] is TypeParameterSymbol ||
                destinationArguments[i] is TypeParameterSymbol)
            {
                continue;
            }

            if (!SymbolEqualityComparer.Default.Equals(sourceArguments[i], destinationArguments[i]))
                return false;
        }

        return true;
    }

    private static MethodSymbol? FindUnionTryGetValueMethod(NamedTypeSymbol unionType, TypeSymbol memberType)
    {
        foreach (var method in (UnionFacts.GetMemberProvider(unionType) ?? unionType).GetMembers("TryGetValue").OfType<MethodSymbol>())
        {
            if (method.IsStatic || method.DeclaredAccessibility != Accessibility.Public ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean || method.Parameters.Length != 1)
                continue;

            var parameter = method.Parameters[0];
            if (parameter.RefKind != RefKind.Out)
                continue;

            if (SymbolEqualityComparer.Default.Equals(parameter.GetByRefElementType(), memberType))
                return method;

            var parameterDefinition = parameter.GetByRefElementType().OriginalDefinition ?? parameter.GetByRefElementType();
            var memberDefinition = memberType.OriginalDefinition ?? memberType;
            if (SymbolEqualityComparer.Default.Equals(parameterDefinition, memberDefinition))
                return method;
        }

        return null;
    }
}
