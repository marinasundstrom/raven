using System.Collections.Immutable;

using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

public sealed class RuntimeTargetContractTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNet_ResultChainsKeepDistinctErrorsNested()
    {
        var contract = new DotNetRuntimeContract(CompilationOptions.DotNet);
        var services = ResultTypes(out var result, out var error);
        var specific = ErrorInterface("Specific", error);

        Assert.Null(contract.CommonResultError(services, result, error, specific));
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(true, true)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    public void NeoCLR_ResultChainsRequireNativeMetadataAndTheCanonicalCarrier(bool native, bool canonical)
    {
        var imports = new MetadataImportOptions("Runtime").WithNativeMetadata(native);
        var contract = new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));
        var services = ResultTypes(out var result, out var error);
        var shared = ErrorInterface("Shared", error);
        var specific = ErrorInterface("Specific", shared, error);
        var carrier = canonical ? result : Named("Other", "System.Result`2");

        var common = contract.CommonResultError(services, carrier, shared, specific);
        Assert.Same(native && canonical ? shared : null, common);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void NeoCLR_ResultChainsRequireOneMostSpecificSharedError(bool reverse)
    {
        var imports = new MetadataImportOptions("Runtime").WithNativeMetadata();
        var contract = new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));
        var services = ResultTypes(out var result, out var error);
        var first = ErrorInterface("First", error);
        var second = ErrorInterface("Second", error);
        var unrelated = ErrorInterface("Unrelated");
        var left = Type("Left");
        var right = Type("Right");
        Set(left, "get_AllInterfaces", ImmutableArray.Create(first, second, unrelated, error));
        Set(right, "get_AllInterfaces", ImmutableArray.Create(error, unrelated, second, first));
        Assert.Null(contract.CommonResultError(services, result, reverse ? right : left, reverse ? left : right));

        var both = ErrorInterface("Both", first, second, error);
        Set(left, "get_AllInterfaces", ImmutableArray.Create(first, second, unrelated, error, both));
        Set(right, "get_AllInterfaces", ImmutableArray.Create(both, error, unrelated, second, first));
        Assert.Same(both, contract.CommonResultError(services, result, reverse ? right : left, reverse ? left : right));
    }

    private static Services ResultTypes(out NamedTypeSymbol result, out NamedTypeSymbol error)
    {
        var services = new Services();
        services.Types["System.Result`2"] = result = Type("Result");
        services.Types["System.Error"] = error = ErrorInterface("Error");
        return services;
    }

    private static NamedTypeSymbol ErrorInterface(string name, params NamedTypeSymbol[] parents)
    {
        var type = Type(name, kind: TypeKind.Interface);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_AllInterfaces", parents.ToImmutableArray());
        return type;
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData("System.Collections.Generic.List`1", true)]
    [InlineData("System.Collections.Immutable.ImmutableList`1", true)]
    [InlineData("System.Collections.Immutable.ImmutableArray`1", true)]
    [InlineData("System.Collections.Generic.IReadOnlyList`1", false)]
    [InlineData("Example.List`1", false)]
    public void DotNet_PreservesOnlyMaterializableSequenceSlices(string name, bool preserved)
    {
        var contract = new DotNetRuntimeContract(CompilationOptions.DotNet);
        Assert.Equal(preserved, contract.PreservesSequenceSlice(Named("Collections", name)));
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("System.Collections.List`1")]
    [InlineData("System.Collections.Sequence`1")]
    [InlineData("System.Collections.Generic.List`1")]
    public void NeoCLR_SequenceSlicesUseElementArrays(string name)
    {
        var contract = new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR);
        Assert.False(contract.PreservesSequenceSlice(Named("Collections", name)));
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("Runtime", "Runtime", "System.Text.FormattableText", true)]
    [InlineData("Runtime", "Runtime", "System.Text.InterpolatedText", false)]
    [InlineData("Runtime", "Runtime", "System.Text.TaggedTemplate", true)]
    [InlineData("Runtime", "Other", "System.Text.FormattableText", false)]
    [InlineData("Runtime", "Runtime", "Other.FormattableText", false)]
    [InlineData("Runtime", null, "System.Text.FormattableText", false)]
    [InlineData(null, null, "System.Text.FormattableText", false)]
    public void NeoCLR_InterpolationCaptureRequiresSelectedObjectProvider(
        string? provider, string? assemblyName, string fullName, bool expected)
    {
        var type = Named("Runtime", fullName);
        Set(type, "get_ContainingAssembly", assemblyName is null ? null : Make<AssemblySymbol>(SymbolKind.Assembly, assemblyName));
        var imports = new MetadataImportOptions("Core").WithObjectAssemblyName(provider);
        var options = CompilationOptions.NeoCLR.WithMetadataImportOptions(imports);
        var contract = new NeoClrCliRuntimeContract(options);

        Assert.Equal(expected, contract.IsInterpolationCapture(type));
        Assert.False(contract.IsInterpolationCapture(null));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_DoesNotCaptureNeoClrFormattableText()
    {
        var type = Named("Runtime", "System.Text.FormattableText");
        Set(type, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Runtime"));
        var imports = new MetadataImportOptions("Core").WithObjectAssemblyName("Runtime");
        var contract = new DotNetRuntimeContract(CompilationOptions.DotNet.WithMetadataImportOptions(imports));

        Assert.False(contract.IsInterpolationCapture(type));
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("Runtime", true)]
    [InlineData("Other", false)]
    [InlineData(null, false)]
    public void NeoCLR_InterpolationWriterRequiresSelectedObjectProvider(string? assemblyName, bool selected)
    {
        const string name = "System.Runtime.CompilerServices.InterpolationWriter";
        var writer = Named("Runtime", name);
        Set(writer, "get_ContainingAssembly", assemblyName is null ? null : Make<AssemblySymbol>(SymbolKind.Assembly, assemblyName));
        var services = new Services();
        services.Types.Add(name, writer);
        var imports = new MetadataImportOptions("Core").WithObjectAssemblyName("Runtime");
        var contract = new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));

        Assert.Same(selected ? writer : null, contract.InterpolationWriter(services));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_DoesNotUseNeoClrInterpolationWriter()
    {
        const string name = "System.Runtime.CompilerServices.InterpolationWriter";
        var services = new Services();
        services.Types.Add(name, Named("Runtime", name));
        Assert.Null(new DotNetRuntimeContract(CompilationOptions.DotNet).InterpolationWriter(services));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetDefaultsKeepClrRepresentationsAndCapabilities()
    {
        var contract = new DotNetRuntimeContract(CompilationOptions.DotNet);
        Assert.True(contract.UsesDictionaryFactory(Named("System.Collections.Immutable", "System.Collections.Immutable.ImmutableDictionary`2")));
        Assert.False(contract.UsesDictionaryFactory(Named("A", "Example.ImmutableDictionary`2")));
        Assert.Equal(("System.Collections.Generic.List`1", "System.Collections.Generic.List`1"), contract.DefaultItemCollectionTypes);
        Assert.Equal(("System.Collections.Generic.Dictionary`2", "System.Collections.Generic.Dictionary`2"), contract.DefaultKeyedCollectionTypes);
        Assert.Null(contract.GetConfigurationError());
        Assert.Equal("System.ValueTuple", contract.TupleTypeName);
        Assert.Equal("System.IEquatable`1", contract.RecordEquatableTypeName);
        Assert.Equal("System.Runtime.CompilerServices.IUnion", contract.UnionInterfaceTypeName);
        Assert.False(contract.UsesStructuralCompositions);
        Assert.False(contract.UsesStructuralTuples);
        Assert.False(contract.UsesStructuralFunctions);
        Assert.False(contract.UsesInhabitedDelegateResults);
        Assert.False(contract.SupportsIntersectionTypes);
        Assert.False(contract.SupportsFunctionTypeMethods);
        Assert.False(contract.SupportsFunctionReturnTypeProjection);
        Assert.Null(contract.ErasedValueCarrierMetadataName);
        Assert.True(contract.SupportsCharKeyword);
        Assert.False(contract.HasNativeSelfContract);
        Assert.Equal("System.Char", contract.GetSpecialTypeMetadataName(SpecialType.System_Char));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrProfileKeepsExplicitStructuralPolicyAndSelfSelection()
    {
        var contract = new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR);
        Assert.False(contract.UsesDictionaryFactory(Named("System.Collections.Immutable", "System.Collections.Immutable.ImmutableDictionary`2")));
        Assert.Equal(("System.Collections.List`1", "System.Collections.ArrayList`1"), contract.DefaultItemCollectionTypes);
        Assert.Equal(("System.Collections.Map`2", "System.Collections.HashMap`2"), contract.DefaultKeyedCollectionTypes);
        Assert.Null(contract.GetConfigurationError());
        Assert.Equal("System.Tuple", contract.TupleTypeName);
        Assert.Equal("System.EquatableTo`1", contract.RecordEquatableTypeName);
        Assert.True(contract.UsesStructuralCompositions);
        Assert.True(contract.UsesStructuralTuples);
        Assert.True(contract.UsesStructuralFunctions);
        Assert.True(contract.UsesInhabitedDelegateResults);
        Assert.True(contract.SupportsIntersectionTypes);
        Assert.True(contract.SupportsFunctionTypeMethods);
        Assert.True(contract.SupportsFunctionReturnTypeProjection);
        Assert.Equal("System.Runtime.Value", contract.ErasedValueCarrierMetadataName);
        Assert.False(contract.SupportsCharKeyword);
        Assert.False(contract.HasNativeSelfContract);
        Assert.True(new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR.WithRuntimeSelfTypeContract(new("Runtime", "Self"))).HasNativeSelfContract);
        Assert.Equal("System.Character", contract.GetSpecialTypeMetadataName(SpecialType.System_Char));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void LegacyProbeEncodingDoesNotEnableNeoClrLanguageFeatures()
    {
        var options = CompilationOptions.DotNet.WithTargetCoreAssemblyName("NeoCLR.CoreProbe");
        var contract = new DotNetRuntimeContract(options);
        Assert.True(NeoClrCliCompatibility.UsesLegacyContract(options));
        Assert.Equal("System.Tuple", contract.TupleTypeName);
        Assert.Equal("System.Runtime.CompilerServices.UnionValue", contract.UnionInterfaceTypeName);
        Assert.Equal("System.Runtime.CompilerServices.AsyncStateMachine", contract.AsyncStateMachineTypeName);
        Assert.True(contract.UsesInhabitedDelegateResults);
        Assert.False(contract.SupportsIntersectionTypes);
        Assert.False(contract.UsesStructuralFunctions);
        Assert.False(contract.HasNativeSelfContract);
        Assert.Equal("System.ValueTuple`2", NeoClrCliCompatibility.GetSpecialTypeMetadataName(options, "NeoCLR.CoreProbe", true, "System.Tuple`2"));
        Assert.Equal("System.Tuple`2", NeoClrCliCompatibility.GetSpecialTypeMetadataName(options, "Other", true, "System.Tuple`2"));
        Assert.Equal("System.Tuple`2", NeoClrCliCompatibility.GetSpecialTypeMetadataName(options, "NeoCLR.CoreProbe", false, "System.Tuple`2"));
        Assert.Null(NeoClrCliCompatibility.GetSpecialTypeMetadataName(options, "NeoCLR.CoreProbe", true, null));
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("Characters", true, "System.Character", "System.Char")]
    [InlineData("Other", true, "System.Character", "System.Character")]
    [InlineData("Core", true, "System.Character", "System.Character")]
    [InlineData("Characters", false, "System.Character", "System.Character")]
    [InlineData("Characters", true, "Other.Character", "Other.Character")]
    [InlineData("Characters", true, null, null)]
    public void NeoClrCharacterMappingRequiresSelectedValueProvider(string assembly, bool isValueType, string? name, string? expected)
    {
        var imports = new MetadataImportOptions("Core", new Dictionary<SpecialType, string> { [SpecialType.System_Char] = "Characters" });
        var options = CompilationOptions.NeoCLR.WithMetadataImportOptions(imports);
        Assert.Equal(expected, NeoClrCliCompatibility.GetSpecialTypeMetadataName(options, assembly, isValueType, name));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetDoesNotAdoptNeoClrCharacterMapping()
    {
        var options = CompilationOptions.DotNet.WithTargetCoreAssemblyName("Core");
        Assert.Equal("System.Character", NeoClrCliCompatibility.GetSpecialTypeMetadataName(options, "Core", true, "System.Character"));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrCharacterMappingFallsBackToSelectedCore()
    {
        var options = CompilationOptions.NeoCLR.WithMetadataImportOptions(null).WithTargetCoreAssemblyName("TargetCore");
        Assert.Equal("System.Char", NeoClrCliCompatibility.GetSpecialTypeMetadataName(options, "TargetCore", true, "System.Character"));
        options = options.WithMetadataImportOptions(new MetadataImportOptions("ImportCore"));
        Assert.Equal("System.Char", NeoClrCliCompatibility.GetSpecialTypeMetadataName(options, "ImportCore", true, "System.Character"));
        Assert.Equal("System.Character", NeoClrCliCompatibility.GetSpecialTypeMetadataName(options, "TargetCore", true, "System.Character"));
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(true, true, "System.Character", true)]
    [InlineData(false, true, "System.Character", false)]
    [InlineData(true, false, "System.Character", false)]
    [InlineData(true, true, "Other.Character", false)]
    public void NeoClrSourceCharacterNormalizationRequiresSelectionAndOwnership(bool enabled, bool owned, string name, bool expected)
    {
        var sourceAssembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Source");
        var services = new Services { SourceAssembly = sourceAssembly };
        var declaration = Type(name, kind: TypeKind.Struct);
        Set(declaration, "get_ContainingAssembly", owned ? sourceAssembly : Make<AssemblySymbol>(SymbolKind.Assembly, "Other"));
        var canonical = Type("System.Char", SpecialType.System_Char, TypeKind.Struct);
        services.SpecialTypes.Add(SpecialType.System_Char, canonical);
        var imports = new MetadataImportOptions("Core", null, enabled ? [SpecialType.System_Char] : []);
        var options = CompilationOptions.NeoCLR.WithMetadataImportOptions(imports);
        var result = new NeoClrCliRuntimeContract(options).NormalizeResolvedType(services, declaration, declaration);
        Assert.Same(expected ? canonical : declaration, result.Type);
        Assert.Same(expected ? canonical : declaration, result.Definition);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(SpecialType.System_ValueTuple_T1, 1)]
    [InlineData(SpecialType.System_ValueTuple_T2, 2)]
    [InlineData(SpecialType.System_ValueTuple_T3, 3)]
    [InlineData(SpecialType.System_ValueTuple_T4, 4)]
    [InlineData(SpecialType.System_ValueTuple_T5, 5)]
    [InlineData(SpecialType.System_ValueTuple_T6, 6)]
    [InlineData(SpecialType.System_ValueTuple_T7, 7)]
    [InlineData(SpecialType.System_ValueTuple_TRest, 8)]
    public void TupleMetadataNamesRetainTargetArity(SpecialType special, int arity)
    {
        Assert.Equal($"System.ValueTuple`{arity}", new DotNetRuntimeContract(CompilationOptions.DotNet).GetSpecialTypeMetadataName(special));
        Assert.Equal($"System.Tuple`{arity}", new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR).GetSpecialTypeMetadataName(special));
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void TaskMappingRequiresBothHeapPolicyAndCoreSelection()
    {
        var options = CompilationOptions.DotNet.WithHeapAsyncStateMachines(true);
        Assert.Equal("System.Threading.Tasks.Task`1", new DotNetRuntimeContract(options).GetSpecialTypeMetadataName(SpecialType.System_Threading_Tasks_Task_T));
        Assert.Equal("System.Concurrency.Tasks.Task`1", new DotNetRuntimeContract(options.WithTargetCoreAssemblyName("Core")).GetSpecialTypeMetadataName(SpecialType.System_Threading_Tasks_Task_T));
        Assert.Throws<InvalidOperationException>(() => new DotNetRuntimeContract(options).GetSpecialTypeMetadataName(SpecialType.None));
    }

    public static IEnumerable<object[]> InvalidOptions()
    {
        yield return [CompilationOptions.DotNet.WithRuntimeSelfTypeContract(new("Runtime", "Self")), false, "native Self requires"];
        yield return [CompilationOptions.DotNet.WithRuntimeFailureContract(new("Runtime")), false, "failure contract requires"];
        yield return [CompilationOptions.DotNet.WithRuntimeDisposalContract(new("", "Disposable")), false, "disposal contract requires"];
        yield return [CompilationOptions.DotNet.WithRuntimeTypeOfContract(new("Runtime", "", "Context")), false, "typeof contract requires"];
        yield return [CompilationOptions.DotNet.WithRuntimeUnitContract(new("Runtime", "Unit")), false, "unit contract requires"];
        yield return [CompilationOptions.DotNet.WithMetadataImportOptions(new MetadataImportOptions("Core").WithNativeMetadata()), false, "native metadata loading requires"];
        yield return [CompilationOptions.NeoCLR.WithRuntimeUnitContract(null), true, "neoCLR CLI profile requires"];
    }

    [Theory]
    [Trait("Target", "Shared")]
    [MemberData(nameof(InvalidOptions))]
    public void ConfigurationFailurePrecedesSemanticServiceAccess(CompilationOptions options, bool neoClr, string message)
    {
        CliRuntimeContract contract = neoClr ? new NeoClrCliRuntimeContract(options) : new DotNetRuntimeContract(options);
        var services = new Services { RejectAccess = true };
        Assert.Contains(message, contract.GetResolvedConfigurationError(services, null));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void CovariantReturnCapabilityUsesSelectedRuntimeDeclarations()
    {
        var services = new Services();
        var contract = new DotNetRuntimeContract(CompilationOptions.DotNet);
        Assert.False(contract.SupportsCovariantMethodReturns(services));
        var feature = Type("System.Runtime.CompilerServices.RuntimeFeature");
        SetMembers(feature, Make<FieldSymbol>(SymbolKind.Field, "CovariantReturnsOfClasses"));
        services.Types.Add("System.Runtime.CompilerServices.RuntimeFeature", feature);
        Assert.False(contract.SupportsCovariantMethodReturns(services));
        var marker = Type("System.Runtime.CompilerServices.PreserveBaseOverridesAttribute");
        var constructor = Method(".ctor", marker);
        Set(marker, "get_Constructors", ImmutableArray.Create(constructor));
        services.Types.Add("System.Runtime.CompilerServices.PreserveBaseOverridesAttribute", marker);
        Assert.True(contract.SupportsCovariantMethodReturns(services));
        Set(constructor, "get_IsStatic", true);
        Assert.False(contract.SupportsCovariantMethodReturns(services));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void VoidNormalizationRequiresExplicitBootstrapUnitPolicy()
    {
        var services = new Services();
        var voidType = Type("System.Void", SpecialType.System_Void);
        var unit = Type("Unit", SpecialType.System_Unit);
        services.SpecialTypes.Add(SpecialType.System_Unit, unit);
        var plain = new DotNetRuntimeContract(CompilationOptions.DotNet).NormalizeResolvedType(services, voidType, voidType);
        Assert.Same(voidType, plain.Type);
        Assert.Same(voidType, plain.Definition);
        var mapped = new DotNetRuntimeContract(CompilationOptions.DotNet.WithRuntimeUnitContract(new("Runtime", "Unit", MapClrVoidToUnit: true)))
            .NormalizeResolvedType(services, voidType, voidType);
        Assert.Same(unit, mapped.Type);
        Assert.Same(voidType, mapped.Definition);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void UnitPointerUsesVoidEncodingOnlyForSelectedNativeVoidContract()
    {
        var services = new Services();
        var selectedUnit = Type("System.Void", SpecialType.System_Unit);
        var voidType = Type("System.Void", SpecialType.System_Void);
        services.SelectedUnit = selectedUnit;
        services.SpecialTypes.Add(SpecialType.System_Void, voidType);
        var contract = new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR);
        Assert.Same(voidType, contract.GetPointerElementType(services, selectedUnit));
        var other = Type("Other");
        Assert.Same(other, contract.GetPointerElementType(services, other));
        Assert.Same(selectedUnit, new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR.WithRuntimeUnitContract(null)).GetPointerElementType(services, selectedUnit));
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void TypeOfResolutionRequiresUniqueOwnedPublicMembers()
    {
        var services = new Services();
        var info = Type("Info", kind: TypeKind.Interface);
        var context = Type("Context");
        var current = Make<PropertySymbol>(SymbolKind.Property, "Current");
        var getter = Method("get_Current", context);
        Set(getter, "get_ContainingType", context);
        Set(getter, "get_IsStatic", true);
        Set(current, "get_IsStatic", true);
        Set(current, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(current, "get_Type", context);
        Set(current, "get_GetMethod", getter);
        var handle = Type("System.RuntimeTypeHandle", SpecialType.System_RuntimeTypeHandle);
        var resolve = Method("GetTypeInfoFromHandle", info, Parameter(handle));
        SetMembers(context, current, resolve);
        services.Types.Add("Info", info);
        services.Types.Add("Context", context);
        var contract = new DotNetRuntimeContract(CompilationOptions.DotNet.WithRuntimeTypeOfContract(new("Runtime", "Info", "Context")));
        var binding = Assert.IsType<RuntimeTypeOfBinding>(contract.ResolveTypeOf(services));
        Assert.Same(info, binding.Type);
        Assert.Same(getter, binding.CurrentGetter);
        Assert.Same(resolve, binding.Resolver);
        Assert.Null(contract.ResolveFunctionInfo(services));
        SetMembers(context, current, resolve, Method("GetTypeInfoFromHandle", info, Parameter(handle)));
        Assert.Null(contract.ResolveTypeOf(services));
        SetMembers(context, current, resolve);
        Set(getter, "get_DeclaredAccessibility", Accessibility.Private);
        Assert.Null(contract.ResolveTypeOf(services));
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void ArraySliceResolutionUsesTargetHelperAndResultPolicy(bool neoClr)
    {
        var services = new Services();
        var element = Type("Element");
        var range = Type("System.Range");
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Element[]", TypeKind.Array);
        Set(array, "get_Rank", 1);
        Set(array, "get_ElementType", element);
        var slice = Type("System.Span`1", kind: TypeKind.Struct);
        Set(slice, "get_Arity", 1);
        Set(slice, "get_IsRefLikeType", true);
        Set(slice, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(element));
        var helperName = neoClr ? "GetSlice" : "GetSubArray";
        var constructed = Method(helperName, slice);
        var candidate = Method(helperName, slice, Parameter(array), Parameter(range));
        Set(candidate, "get_IsStatic", true);
        Set(candidate, "get_IsGenericMethod", true);
        Set(candidate, "get_TypeParameters", ImmutableArray.Create(Make<TypeParameterSymbol>(SymbolKind.Type, "T")));
        Set(candidate, "Construct", constructed);
        var helpers = Type("System.Runtime.CompilerServices.RuntimeHelpers");
        SetMembers(helpers, candidate);
        services.Types.Add("System.Runtime.CompilerServices.RuntimeHelpers", helpers);
        CliRuntimeContract contract = neoClr ? new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR) : new DotNetRuntimeContract(CompilationOptions.DotNet);
        Assert.Same(constructed, contract.ResolveArraySliceMethod(services, array, range));
        Assert.Null(contract.ResolveArraySliceMethod(services, array, Type("OtherRange")));
        Set(slice, "get_IsRefLikeType", false);
        Assert.Equal(!neoClr, contract.ResolveArraySliceMethod(services, array, range) is not null);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void StringSliceResolutionRequiresPublicInstanceShape()
    {
        var services = new Services();
        var text = Type("System.String", SpecialType.System_String);
        var integer = Type("System.Int32", SpecialType.System_Int32);
        var range = Type("System.Range");
        var pair = Type("Offsets");
        var offset = Make<FieldSymbol>(SymbolKind.Field, "Item1");
        var length = Make<FieldSymbol>(SymbolKind.Field, "Item2");
        foreach (var field in new[] { offset, length })
        {
            Set(field, "get_IsStatic", false);
            Set(field, "get_DeclaredAccessibility", Accessibility.Public);
            Set(field, "get_Type", integer);
        }
        SetMembers(pair, offset, length);
        var offsets = Method("GetOffsetAndLength", pair, Parameter(integer));
        SetMembers(range, offsets);
        var getter = Method("get_Length", integer);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Length");
        Set(property, "get_Type", integer);
        Set(property, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(property, "get_GetMethod", getter);
        var slice = Method("Substring", text, Parameter(integer), Parameter(integer));
        SetMembers(text, property, slice);
        services.SpecialTypes.Add(SpecialType.System_String, text);
        services.SpecialTypes.Add(SpecialType.System_Int32, integer);
        var contract = new DotNetRuntimeContract(CompilationOptions.DotNet);
        var result = Assert.IsType<RuntimeRangeSliceMembers>(contract.ResolveStringSliceMembers(services, range));
        Assert.Same(getter, result.GetLength);
        Assert.Same(offsets, result.GetOffsetAndLength);
        Assert.Same(offset, result.Offset);
        Assert.Same(length, result.Length);
        Assert.Same(slice, result.Slice);
        Assert.Equal(result, new RuntimeRangeSliceMembers(getter, offsets, offset, length, slice));
        Set(slice, "get_IsStatic", true);
        Assert.Null(contract.ResolveStringSliceMembers(services, range));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NativeStringAndSpanSlicingDoNotBorrowDotNetHelpers()
    {
        var contract = new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR);
        var services = new Services { RejectAccess = true };
        Assert.Null(contract.ResolveStringSliceMembers(services, Type("Range")));
        Assert.Null(contract.ResolveSpanSliceMembers(services, Type("Span"), Type("Range")));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void ResolvedBootstrapUnitMustBePublicEmptyAndNonVoid()
    {
        var options = CompilationOptions.DotNet.WithRuntimeUnitContract(new("Runtime", "Unit", MapClrVoidToUnit: true));
        var contract = new DotNetRuntimeContract(options);
        var unit = Type("Unit", kind: TypeKind.Struct);
        Set(unit, "get_IsValueType", true);
        var services = new Services { SelectedUnit = unit };
        Assert.Null(contract.GetResolvedConfigurationError(services, null));
        Set(unit, "get_DeclaredAccessibility", Accessibility.Private);
        Assert.Contains("public empty non-void", contract.GetResolvedConfigurationError(services, null));
        Set(unit, "get_DeclaredAccessibility", Accessibility.Public);
        Set(unit, "get_SpecialType", SpecialType.System_Void);
        Assert.Contains("public empty non-void", contract.GetResolvedConfigurationError(services, null));
        Set(unit, "get_SpecialType", SpecialType.None);
        var field = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(field, "get_IsStatic", false);
        SetMembers(unit, field);
        Assert.Contains("public empty non-void", contract.GetResolvedConfigurationError(services, null));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetRuntimeAsyncRequiresCoreEntryPoint()
        => CheckRuntimeAsync(new DotNetRuntimeContract(CompilationOptions.DotNet));

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrCliRuntimeAsyncRequiresCoreEntryPoint()
        => CheckRuntimeAsync(new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR));

    private static void CheckRuntimeAsync(CliRuntimeContract contract)
    {
        var services = new Services();
        var root = Type("Object", SpecialType.System_Object);
        services.SpecialTypes[SpecialType.System_Object] = root;
        Assert.False(contract.SupportsRuntimeAsync(services));

        var helpers = Type("AsyncHelpers");
        services.Types["System.Runtime.CompilerServices.AsyncHelpers"] = helpers;
        Set(helpers, "get_ContainingAssembly", root.ContainingAssembly);
        var entry = Method("HandleAsyncEntryPoint", root, Parameter(root));
        SetMembers(helpers, entry);
        Set(helpers, "get_IsStatic", true);
        Assert.False(contract.SupportsRuntimeAsync(services));

        Set(entry, "get_IsStatic", true);
        Assert.True(contract.SupportsRuntimeAsync(services));
        Set(entry, "get_Arity", 1);
        Assert.False(contract.SupportsRuntimeAsync(services));
        Set(entry, "get_Arity", 0);
        Set(entry, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Assert.False(contract.SupportsRuntimeAsync(services));
        Set(entry, "get_Parameters", ImmutableArray.Create(Parameter(root)));
        Set(helpers, "get_IsStatic", false);
        Assert.False(contract.SupportsRuntimeAsync(services));
        Set(helpers, "get_IsStatic", true);
        Set(helpers, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Other"));
        Assert.False(contract.SupportsRuntimeAsync(services));
    }

    private static NamedTypeSymbol Type(string name, SpecialType special = SpecialType.None, TypeKind kind = TypeKind.Class)
    {
        var type = Named("Runtime", name);
        Set(type, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Runtime"));
        Set(type, "get_Arity", 0);
        Set(type, "get_TypeKind", kind);
        Set(type, "get_SpecialType", special);
        Set(type, "get_IsStatic", false);
        Set(type, "get_DeclaredAccessibility", Accessibility.Public);
        SetMembers(type);
        return type;
    }

    private static void SetMembers(NamedTypeSymbol type, params Symbol[] members)
        => Set(type, "GetMembers", (Func<object?[]?, object?>)(args => members.Where(m => args!.Length == 0 || m.Name == (string)args[0]!).ToImmutableArray()));

    private static ParameterSymbol Parameter(TypeSymbol type)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", RefKind.None);
        return parameter;
    }

    private static MethodSymbol Method(string name, TypeSymbol result, params ParameterSymbol[] parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_ReturnType", result);
        Set(method, "get_IsStatic", false);
        Set(method, "get_IsVirtual", false);
        Set(method, "get_IsOverride", false);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_Arity", 0);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        Set(method, "get_Parameters", parameters.ToImmutableArray());
        return method;
    }

    private sealed class Services : RuntimeContractServices
    {
        public Dictionary<string, NamedTypeSymbol> Types { get; } = new();
        public Dictionary<SpecialType, NamedTypeSymbol> SpecialTypes { get; } = new();
        public NamedTypeSymbol? SelectedUnit { get; set; }
        public bool RejectAccess { get; init; }
        public string AssemblyName => throw new InvalidOperationException("Unexpected assembly lookup");
        public AssemblySymbol? SourceAssembly { get; init; }
        public AssemblySymbol Assembly => SourceAssembly ?? throw new InvalidOperationException("Unexpected assembly lookup");
        public NamespaceSymbol GlobalNamespace => throw new InvalidOperationException("Unexpected namespace lookup");
        public IEnumerable<AssemblySymbol> ReferencedAssemblySymbols => throw new InvalidOperationException("Unexpected reference lookup");
        public RuntimeUnitContract? RuntimeUnitContract => null;
        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => SpecialTypes[specialType];
        public NamedTypeSymbol? GetTypeByMetadataName(string metadataName) => Types.GetValueOrDefault(metadataName);
        public NamedTypeSymbol? ResolveRuntimeUnitType() => SelectedUnit;
        public NamedTypeSymbol? ResolveRuntimeSelfType() => throw new InvalidOperationException("Unexpected Self lookup");
        public string? GetSourceObjectRootError() => RejectAccess ? throw new InvalidOperationException("Unexpected root lookup") : null;
        public void EnsureSourceDeclarationsComplete() => throw new InvalidOperationException("Unexpected source completion");
    }
}
