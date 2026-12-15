using System;
using System.Collections.Immutable;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis;

namespace Raven.CodeAnalysis.Symbols;

internal sealed partial class SynthesizedIteratorTypeSymbol : SourceNamedTypeSymbol
{
    private static readonly Location[] s_emptyLocations = Array.Empty<Location>();
    private static readonly SyntaxReference[] s_emptySyntax = Array.Empty<SyntaxReference>();

    private readonly Dictionary<TypeParameterSymbol, TypeParameterSymbol> _methodToStateTypeParameters = new(SymbolEqualityComparer.Default);
    private ConstructedNamedTypeSymbol? _substitutionContext;
    private readonly List<SourceFieldSymbol> _hoistedLocals = [];
    private readonly Dictionary<LocalSymbol, SourceFieldSymbol> _hoistedLocalMap = new(SymbolEqualityComparer.Default);
    private readonly ImmutableDictionary<ParameterSymbol, SourceFieldSymbol> _parameterFieldMap;
    private readonly ParameterSymbol? _enumeratorCancellationParameter;

    public SynthesizedIteratorTypeSymbol(
        StateMachineServices compilation,
        MethodSymbol iteratorMethod,
        string name,
        IteratorMethodKind iteratorKind,
        TypeSymbol elementType,
        TypeSymbol? selfType = null)
        : base(
            name,
            compilation.GetSpecialType(SpecialType.System_Object),
            TypeKind.Class,
            iteratorMethod.ContainingSymbol ?? iteratorMethod,
            iteratorMethod.ContainingType,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isSealed: true,
            declaredAccessibility: Accessibility.Private)
    {
        if (compilation is null)
            throw new ArgumentNullException(nameof(compilation));
        if (iteratorMethod is null)
            throw new ArgumentNullException(nameof(iteratorMethod));
        if (elementType is null)
            throw new ArgumentNullException(nameof(elementType));

        Services = compilation;
        IteratorMethod = iteratorMethod;
        IteratorKind = iteratorKind;
        InitializeTypeParameters(iteratorMethod);
        elementType = SubstituteMethodTypeParameters(elementType);
        ElementType = elementType;

        StateField = CreateField("_state", compilation.GetSpecialType(SpecialType.System_Int32));
        CurrentField = CreateField("_current", elementType);

        // Shared closure selection happens during emission, after iterator layout.
        if (iteratorMethod is SourceLambdaSymbol { HasCaptures: true })
            ClosureField = CreateField("<>closure", compilation.GetSpecialType(SpecialType.System_Object));
        else if (!iteratorMethod.IsStatic && iteratorMethod is not SourceLambdaSymbol)
        {
            var thisType = selfType ??
                           iteratorMethod.ContainingType ??
                           compilation.GetSpecialType(SpecialType.System_Object);
            ThisField = CreateField("_this", thisType);
        }

        _enumeratorCancellationParameter = AsyncIteratorCancellationUtilities.GetEffectiveEnumeratorCancellationParameter(
            compilation,
            iteratorMethod,
            iteratorKind);

        ParameterFields = CreateParameterFields(iteratorMethod, out _parameterFieldMap);
        if (_enumeratorCancellationParameter is not null)
        {
            EnumeratorCancellationOriginalParameterField = CreateField($"_{_enumeratorCancellationParameter.Name}Original", _enumeratorCancellationParameter.Type);

            var cancellationTokenSourceType = compilation.GetTypeByMetadataName("System.Threading.CancellationTokenSource");
            if (cancellationTokenSourceType is not null)
                CombinedTokensField = CreateField("_combinedTokens", cancellationTokenSourceType);
        }

        Constructor = CreateConstructor(compilation, iteratorMethod);
        MoveNextMethod = CreateMoveNextMethod(compilation, iteratorMethod);

        CurrentProperty = CreateCurrentProperty(compilation, iteratorMethod, elementType);
        if (IsAsyncIteratorKind(iteratorKind))
        {
            AsyncMoveNextMethod = CreateAsyncMoveNextMethod(compilation, iteratorMethod);
            AsyncDisposeMethod = CreateAsyncDisposeMethod(compilation, iteratorMethod);
        }
        else
        {
            NonGenericCurrentProperty = CreateNonGenericCurrentProperty(compilation, iteratorMethod);
            DisposeMethod = CreateDisposeMethod(compilation, iteratorMethod);
            ResetMethod = CreateResetMethod(compilation, iteratorMethod);
        }

        if (iteratorKind == IteratorMethodKind.Enumerable)
        {
            GenericGetEnumeratorMethod = CreateGetEnumeratorMethod(compilation, iteratorMethod, elementType);
            NonGenericGetEnumeratorMethod = CreateNonGenericGetEnumeratorMethod(compilation, iteratorMethod);
        }
        else if (iteratorKind == IteratorMethodKind.AsyncEnumerable)
        {
            AsyncGetEnumeratorMethod = CreateAsyncGetEnumeratorMethod(compilation, iteratorMethod, elementType);
        }

        SetInterfaces(CreateInterfaceList(compilation, iteratorKind, elementType));
    }

    private void InitializeTypeParameters(MethodSymbol method)
    {
        if (method.TypeParameters.IsDefaultOrEmpty)
            return;

        var parameters = ImmutableArray.CreateBuilder<TypeParameterSymbol>(method.TypeParameters.Length);
        foreach (var parameter in method.TypeParameters)
        {
            var source = parameter as SourceTypeParameterSymbol;
            var synthesized = new SourceTypeParameterSymbol(
                parameter.Name, this, this, ContainingNamespace, s_emptyLocations, s_emptySyntax,
                parameter.Ordinal, source?.ConstraintKind ?? TypeParameterConstraintKind.None,
                source?.ConstraintTypeReferences ?? ImmutableArray<SyntaxReference>.Empty, parameter.Variance);
            parameters.Add(synthesized);
            _methodToStateTypeParameters.Add(parameter, synthesized);
        }
        SetTypeParameters(parameters.MoveToImmutable());
        _substitutionContext = new ConstructedNamedTypeSymbol(this, TypeParameters.Cast<TypeSymbol>().ToImmutableArray());
        foreach (var parameter in method.TypeParameters)
        {
            if (parameter is SourceTypeParameterSymbol { HasResolvedConstraintTypes: true } source)
                ((SourceTypeParameterSymbol)_methodToStateTypeParameters[parameter]).SetConstraintTypes(
                    source.ConstraintTypes.Select(SubstituteMethodTypeParameters).ToImmutableArray());
        }
    }

    private TypeSymbol SubstituteMethodTypeParameters(TypeSymbol type)
        => _substitutionContext?.Substitute(type, _methodToStateTypeParameters) ?? type;

    internal NamedTypeSymbol GetConstructedStateMachine(MethodSymbol method)
    {
        if (!StateMachineIdentity.Matches(IteratorMethod, method))
            throw new ArgumentException("State machine constructed for different method.", nameof(method));
        if (!TypeParameters.IsDefaultOrEmpty)
            return new ConstructedNamedTypeSymbol(this, method.TypeParameters.Cast<TypeSymbol>().ToImmutableArray());
        for (var owner = ContainingType; owner is not null; owner = owner.ContainingType)
            if (!owner.TypeParameters.IsDefaultOrEmpty)
                return new ConstructedNamedTypeSymbol(this, ImmutableArray<TypeSymbol>.Empty);
        return this;
    }

    public StateMachineServices Services { get; }

    public MethodSymbol IteratorMethod { get; }

    public IteratorMethodKind IteratorKind { get; }

    public TypeSymbol ElementType { get; }

    public SourceFieldSymbol StateField { get; }

    public SourceFieldSymbol CurrentField { get; }

    public SourceFieldSymbol? ThisField { get; }

    internal SourceFieldSymbol? ClosureField { get; }

    public ImmutableArray<SourceFieldSymbol> ParameterFields { get; }

    public ImmutableDictionary<ParameterSymbol, SourceFieldSymbol> ParameterFieldMap => _parameterFieldMap;

    public ParameterSymbol? EnumeratorCancellationParameter => _enumeratorCancellationParameter;

    public SourceFieldSymbol? EnumeratorCancellationOriginalParameterField { get; }

    public SourceFieldSymbol? CombinedTokensField { get; }

    public ImmutableArray<SourceFieldSymbol> HoistedLocals => _hoistedLocals.ToImmutableArray();

    internal int HoistedLocalCount => _hoistedLocals.Count;

    public SourceMethodSymbol Constructor { get; }

    public SourceMethodSymbol MoveNextMethod { get; }

    public BoundBlockStatement? OriginalBody { get; private set; }

    public BoundBlockStatement? MoveNextBody { get; private set; }

    public BoundBlockStatement? CurrentGetterBody { get; private set; }

    public BoundBlockStatement? NonGenericCurrentGetterBody { get; private set; }

    public BoundBlockStatement? DisposeBody { get; private set; }

    public BoundBlockStatement? AsyncDisposeBody { get; private set; }

    public BoundBlockStatement? ResetBody { get; private set; }

    public BoundBlockStatement? GenericGetEnumeratorBody { get; private set; }

    public BoundBlockStatement? NonGenericGetEnumeratorBody { get; private set; }

    public BoundBlockStatement? AsyncMoveNextBody { get; private set; }

    public BoundBlockStatement? AsyncGetEnumeratorBody { get; private set; }

    public SourcePropertySymbol CurrentProperty { get; }

    public SourcePropertySymbol? NonGenericCurrentProperty { get; }

    public SourceMethodSymbol? DisposeMethod { get; }

    public SourceMethodSymbol? ResetMethod { get; }

    public SourceMethodSymbol? GenericGetEnumeratorMethod { get; }

    public SourceMethodSymbol? NonGenericGetEnumeratorMethod { get; }

    public SourceMethodSymbol? AsyncMoveNextMethod { get; }

    public SourceMethodSymbol? AsyncDisposeMethod { get; }

    public SourceMethodSymbol? AsyncGetEnumeratorMethod { get; }

    public SourceFieldSymbol AddHoistedLocal(string name, TypeSymbol type, LocalSymbol? local = null)
    {
        if (string.IsNullOrEmpty(name))
            throw new ArgumentException("Field name cannot be null or empty.", nameof(name));
        if (type is null)
            throw new ArgumentNullException(nameof(type));

        var field = CreateField(name, type);
        if (local is not null)
            _hoistedLocalMap[local] = field;
        _hoistedLocals.Add(field);
        return field;
    }

    internal bool TryGetHoistedLocalField(LocalSymbol local, out SourceFieldSymbol field)
        => _hoistedLocalMap.TryGetValue(local, out field!);

    public void SetOriginalBody(BoundBlockStatement body)
    {
        ArgumentNullException.ThrowIfNull(body);
        if (OriginalBody is not null && !ReferenceEquals(OriginalBody, body))
            throw new InvalidOperationException("Original body already assigned.");
        OriginalBody = body;
    }

    public void SetMoveNextBody(BoundBlockStatement body)
    {
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        if (MoveNextBody is not null && !ReferenceEquals(MoveNextBody, body))
            throw new InvalidOperationException("MoveNext body already assigned.");

        MoveNextBody = body;
    }

    public void SetCurrentGetterBody(BoundBlockStatement body)
    {
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        if (CurrentGetterBody is not null && !ReferenceEquals(CurrentGetterBody, body))
            throw new InvalidOperationException("Current getter body already assigned.");

        CurrentGetterBody = body;
    }

    public void SetNonGenericCurrentGetterBody(BoundBlockStatement body)
    {
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        if (NonGenericCurrentGetterBody is not null && !ReferenceEquals(NonGenericCurrentGetterBody, body))
            throw new InvalidOperationException("Non-generic Current getter body already assigned.");

        NonGenericCurrentGetterBody = body;
    }

    public void SetDisposeBody(BoundBlockStatement body)
    {
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        if (DisposeBody is not null && !ReferenceEquals(DisposeBody, body))
            throw new InvalidOperationException("Dispose body already assigned.");

        DisposeBody = body;
    }

    public void SetAsyncDisposeBody(BoundBlockStatement body)
    {
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        if (AsyncDisposeBody is not null && !ReferenceEquals(AsyncDisposeBody, body))
            throw new InvalidOperationException("Async dispose body already assigned.");

        AsyncDisposeBody = body;
    }

    public void SetResetBody(BoundBlockStatement body)
    {
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        if (ResetBody is not null && !ReferenceEquals(ResetBody, body))
            throw new InvalidOperationException("Reset body already assigned.");

        ResetBody = body;
    }

    public void SetGenericGetEnumeratorBody(BoundBlockStatement body)
    {
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        if (GenericGetEnumeratorBody is not null && !ReferenceEquals(GenericGetEnumeratorBody, body))
            throw new InvalidOperationException("Generic GetEnumerator body already assigned.");

        GenericGetEnumeratorBody = body;
    }

    public void SetNonGenericGetEnumeratorBody(BoundBlockStatement body)
    {
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        if (NonGenericGetEnumeratorBody is not null && !ReferenceEquals(NonGenericGetEnumeratorBody, body))
            throw new InvalidOperationException("Non-generic GetEnumerator body already assigned.");

        NonGenericGetEnumeratorBody = body;
    }

    public void SetAsyncMoveNextBody(BoundBlockStatement body)
    {
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        if (AsyncMoveNextBody is not null && !ReferenceEquals(AsyncMoveNextBody, body))
            throw new InvalidOperationException("Async MoveNext body already assigned.");

        AsyncMoveNextBody = body;
    }

    public void SetAsyncGetEnumeratorBody(BoundBlockStatement body)
    {
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        if (AsyncGetEnumeratorBody is not null && !ReferenceEquals(AsyncGetEnumeratorBody, body))
            throw new InvalidOperationException("Async GetAsyncEnumerator body already assigned.");

        AsyncGetEnumeratorBody = body;
    }

    private ImmutableArray<SourceFieldSymbol> CreateParameterFields(
        MethodSymbol iteratorMethod,
        out ImmutableDictionary<ParameterSymbol, SourceFieldSymbol> parameterFieldMap)
    {
        var parameters = iteratorMethod.Parameters;
        if (parameters.IsDefaultOrEmpty)
        {
            parameterFieldMap = ImmutableDictionary<ParameterSymbol, SourceFieldSymbol>.Empty;
            return ImmutableArray<SourceFieldSymbol>.Empty;
        }

        var orderedFields = ImmutableArray.CreateBuilder<SourceFieldSymbol>(parameters.Length);
        var mapBuilder = ImmutableDictionary.CreateBuilder<ParameterSymbol, SourceFieldSymbol>(SymbolEqualityComparer.Default);

        foreach (var parameter in parameters)
        {
            var field = CreateField($"<>param_{parameter.Name}", parameter.Type);
            orderedFields.Add(field);
            mapBuilder.Add(parameter, field);
        }

        parameterFieldMap = mapBuilder.ToImmutable();
        return orderedFields.MoveToImmutable();
    }

    private SourceFieldSymbol CreateField(string name, TypeSymbol type)
    {
        return new SourceFieldSymbol(
            name,
            SubstituteMethodTypeParameters(type),
            isStatic: false,
            isMutable: true,
            isConst: false,
            constantValue: null,
            this,
            this,
            ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            declaredAccessibility: Accessibility.Internal);
    }

    private SourceMethodSymbol CreateConstructor(StateMachineServices compilation, MethodSymbol iteratorMethod)
    {
        return new SourceMethodSymbol(
            ".ctor",
            compilation.GetSpecialType(SpecialType.System_Void),
            ImmutableArray<SourceParameterSymbol>.Empty,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            methodKind: MethodKind.Constructor,
            declaredAccessibility: Accessibility.Public);
    }

    private SourceMethodSymbol CreateMoveNextMethod(StateMachineServices compilation, MethodSymbol iteratorMethod)
    {
        var boolType = compilation.GetSpecialType(SpecialType.System_Boolean);

        return new SourceMethodSymbol(
            "MoveNext",
            boolType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            methodKind: MethodKind.Ordinary,
            declaredAccessibility: Accessibility.Public);
    }

    private SourceMethodSymbol CreateAsyncMoveNextMethod(StateMachineServices compilation, MethodSymbol iteratorMethod)
    {
        var valueTaskBool = compilation.GetTypeByMetadataName("System.Threading.Tasks.ValueTask`1") as NamedTypeSymbol
            ?? compilation.ErrorTypeSymbol;
        var boolType = compilation.GetSpecialType(SpecialType.System_Boolean);
        var returnType = valueTaskBool is NamedTypeSymbol valueTaskBoolNamed
            ? valueTaskBoolNamed.Construct(boolType)
            : compilation.ErrorTypeSymbol;

        var method = new SourceMethodSymbol(
            "MoveNextAsync",
            returnType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            methodKind: MethodKind.ExplicitInterfaceImplementation,
            isAsync: true,
            declaredAccessibility: Accessibility.Private);

        var asyncEnumerator = compilation.GetTypeByMetadataName("System.Collections.Generic.IAsyncEnumerator`1") as NamedTypeSymbol;
        var interfaceMethod = asyncEnumerator?
            .Construct(ElementType)
            .GetMembers("MoveNextAsync")
            .OfType<MethodSymbol>()
            .SingleOrDefault(m => !m.IsStatic && m.Parameters.Length == 0);

        if (interfaceMethod is not null)
            method.SetExplicitInterfaceImplementations(ImmutableArray.Create(interfaceMethod));

        return method;
    }

    private SourceMethodSymbol CreateAsyncDisposeMethod(StateMachineServices compilation, MethodSymbol iteratorMethod)
    {
        var valueTaskType = compilation.GetTypeByMetadataName("System.Threading.Tasks.ValueTask") as NamedTypeSymbol
            ?? compilation.ErrorTypeSymbol;

        var method = new SourceMethodSymbol(
            "DisposeAsync",
            valueTaskType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            isAsync: true,
            methodKind: MethodKind.ExplicitInterfaceImplementation,
            declaredAccessibility: Accessibility.Private);

        var asyncDisposable = compilation.GetTypeByMetadataName("System.IAsyncDisposable") as NamedTypeSymbol;
        var interfaceMethod = asyncDisposable?
            .GetMembers("DisposeAsync")
            .OfType<MethodSymbol>()
            .SingleOrDefault(m => !m.IsStatic && m.Parameters.Length == 0);

        if (interfaceMethod is not null)
            method.SetExplicitInterfaceImplementations(ImmutableArray.Create(interfaceMethod));

        return method;
    }

    private SourcePropertySymbol CreateCurrentProperty(
        StateMachineServices compilation,
        MethodSymbol iteratorMethod,
        TypeSymbol elementType)
    {
        var property = new SourcePropertySymbol(
            "Current",
            elementType,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            declaredAccessibility: Accessibility.Public);

        var getter = new SourceMethodSymbol(
            "get_Current",
            elementType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            property,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            methodKind: MethodKind.PropertyGet,
            declaredAccessibility: Accessibility.Public);

        property.SetAccessors(getter, null);
        return property;
    }

    private SourcePropertySymbol CreateNonGenericCurrentProperty(
        StateMachineServices compilation,
        MethodSymbol iteratorMethod)
    {
        var objectType = compilation.GetSpecialType(SpecialType.System_Object);

        var property = new SourcePropertySymbol(
            "System.Collections.IEnumerator.Current",
            objectType,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            metadataName: "System.Collections.IEnumerator.Current",
            declaredAccessibility: Accessibility.Private);

        var getter = new SourceMethodSymbol(
            "System.Collections.IEnumerator.get_Current",
            objectType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            property,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            methodKind: MethodKind.PropertyGet,
            declaredAccessibility: Accessibility.Private);

        var enumerator = compilation.GetSpecialType(SpecialType.System_Collections_IEnumerator);
        var interfaceGetter = enumerator
            .GetMembers("Current")
            .OfType<PropertySymbol>()
            .Single()
            .GetMethod;

        if (interfaceGetter is not null)
            getter.SetExplicitInterfaceImplementations(ImmutableArray.Create(interfaceGetter));

        property.SetAccessors(getter, null);
        return property;
    }

    private SourceMethodSymbol CreateDisposeMethod(StateMachineServices compilation, MethodSymbol iteratorMethod)
    {
        var method = new SourceMethodSymbol(
            "Dispose",
            compilation.GetSpecialType(SpecialType.System_Void),
            ImmutableArray<SourceParameterSymbol>.Empty,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            methodKind: MethodKind.Ordinary,
            declaredAccessibility: Accessibility.Public);

        return method;
    }

    private SourceMethodSymbol CreateResetMethod(StateMachineServices compilation, MethodSymbol iteratorMethod)
    {
        var method = new SourceMethodSymbol(
            "Reset",
            compilation.GetSpecialType(SpecialType.System_Void),
            ImmutableArray<SourceParameterSymbol>.Empty,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            methodKind: MethodKind.Ordinary,
            declaredAccessibility: Accessibility.Public);

        return method;
    }

    private SourceMethodSymbol CreateGetEnumeratorMethod(
        StateMachineServices compilation,
        MethodSymbol iteratorMethod,
        TypeSymbol elementType)
    {
        var enumerator = (NamedTypeSymbol)compilation
            .GetSpecialType(SpecialType.System_Collections_Generic_IEnumerator_T)
            .Construct(elementType);

        var method = new SourceMethodSymbol(
            "GetEnumerator",
            enumerator,
            ImmutableArray<SourceParameterSymbol>.Empty,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            methodKind: MethodKind.Ordinary,
            declaredAccessibility: Accessibility.Public);

        return method;
    }

    private SourceMethodSymbol CreateNonGenericGetEnumeratorMethod(
        StateMachineServices compilation,
        MethodSymbol iteratorMethod)
    {
        var method = new SourceMethodSymbol(
            "System.Collections.IEnumerable.GetEnumerator",
            compilation.GetSpecialType(SpecialType.System_Collections_IEnumerator),
            ImmutableArray<SourceParameterSymbol>.Empty,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            methodKind: MethodKind.ExplicitInterfaceImplementation,
            declaredAccessibility: Accessibility.Private);

        var enumerable = compilation.GetSpecialType(SpecialType.System_Collections_IEnumerable);
        var interfaceMethod = enumerable
            .GetMembers("GetEnumerator")
            .OfType<MethodSymbol>()
            .SingleOrDefault();

        if (interfaceMethod is not null)
            method.SetExplicitInterfaceImplementations(ImmutableArray.Create(interfaceMethod));

        return method;
    }

    private SourceMethodSymbol CreateAsyncGetEnumeratorMethod(
        StateMachineServices compilation,
        MethodSymbol iteratorMethod,
        TypeSymbol elementType)
    {
        var asyncEnumeratorDefinition = compilation.GetTypeByMetadataName("System.Collections.Generic.IAsyncEnumerator`1") as NamedTypeSymbol
            ?? compilation.ErrorTypeSymbol;
        var asyncEnumeratorType = asyncEnumeratorDefinition is NamedTypeSymbol asyncEnumeratorNamed
            ? asyncEnumeratorNamed.Construct(elementType)
            : compilation.ErrorTypeSymbol;

        var cancellationTokenType = compilation.GetTypeByMetadataName("System.Threading.CancellationToken") as NamedTypeSymbol
            ?? compilation.ErrorTypeSymbol;

        var method = new SourceMethodSymbol(
            "GetAsyncEnumerator",
            asyncEnumeratorType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            this,
            this,
            iteratorMethod.ContainingNamespace,
            s_emptyLocations,
            s_emptySyntax,
            isStatic: false,
            methodKind: MethodKind.ExplicitInterfaceImplementation,
            declaredAccessibility: Accessibility.Private);

        var cancellationTokenParameter = new SourceParameterSymbol(
            "cancellationToken",
            cancellationTokenType,
            containingSymbol: method,
            containingType: this,
            containingNamespace: iteratorMethod.ContainingNamespace,
            locations: s_emptyLocations,
            declaringSyntaxReferences: s_emptySyntax,
            hasExplicitDefaultValue: true,
            explicitDefaultValue: null);
        method.SetParameters([cancellationTokenParameter]);

        var asyncEnumerable = compilation.GetTypeByMetadataName("System.Collections.Generic.IAsyncEnumerable`1") as NamedTypeSymbol;
        var interfaceMethod = asyncEnumerable?
            .Construct(elementType)
            .GetMembers("GetAsyncEnumerator")
            .OfType<MethodSymbol>()
            .SingleOrDefault(m => !m.IsStatic && m.Parameters.Length == 1);

        if (interfaceMethod is not null)
            method.SetExplicitInterfaceImplementations(ImmutableArray.Create(interfaceMethod));

        return method;
    }

    private static ImmutableArray<NamedTypeSymbol> CreateInterfaceList(
        StateMachineServices compilation,
        IteratorMethodKind iteratorKind,
        TypeSymbol elementType)
    {
        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();

        if (iteratorKind is IteratorMethodKind.Enumerable or IteratorMethodKind.Enumerator)
        {
            var enumerator = compilation.GetSpecialType(SpecialType.System_Collections_IEnumerator);
            builder.Add(enumerator);

            var enumeratorGeneric = (NamedTypeSymbol)compilation
                .GetSpecialType(SpecialType.System_Collections_Generic_IEnumerator_T)
                .Construct(elementType);
            builder.Add(enumeratorGeneric);

            if (iteratorKind == IteratorMethodKind.Enumerable)
            {
                var enumerable = compilation.GetSpecialType(SpecialType.System_Collections_IEnumerable);
                builder.Add(enumerable);

                var enumerableGeneric = (NamedTypeSymbol)compilation
                    .GetSpecialType(SpecialType.System_Collections_Generic_IEnumerable_T)
                    .Construct(elementType);
                builder.Add(enumerableGeneric);
            }
        }
        else if (iteratorKind is IteratorMethodKind.AsyncEnumerable or IteratorMethodKind.AsyncEnumerator)
        {
            var asyncEnumeratorDefinition = compilation.GetTypeByMetadataName("System.Collections.Generic.IAsyncEnumerator`1") as NamedTypeSymbol;
            if (asyncEnumeratorDefinition is not null)
                builder.Add((NamedTypeSymbol)asyncEnumeratorDefinition.Construct(elementType));

            var asyncDisposable = compilation.GetTypeByMetadataName("System.IAsyncDisposable") as NamedTypeSymbol;
            if (asyncDisposable is not null)
                builder.Add(asyncDisposable);

            if (iteratorKind == IteratorMethodKind.AsyncEnumerable)
            {
                var asyncEnumerableDefinition = compilation.GetTypeByMetadataName("System.Collections.Generic.IAsyncEnumerable`1") as NamedTypeSymbol;
                if (asyncEnumerableDefinition is not null)
                    builder.Add((NamedTypeSymbol)asyncEnumerableDefinition.Construct(elementType));
            }
        }

        return builder.ToImmutable();
    }

    private static bool IsAsyncIteratorKind(IteratorMethodKind kind)
        => kind is IteratorMethodKind.AsyncEnumerable or IteratorMethodKind.AsyncEnumerator;
}
