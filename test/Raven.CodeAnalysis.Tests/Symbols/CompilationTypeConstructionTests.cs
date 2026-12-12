using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class CompilationTypeConstructionTests
{
    [Theory]
    [InlineData(0, true, false, false, "System.Action")]
    [InlineData(1, true, false, true, "System.Action`1")]
    [InlineData(0, false, false, true, "System.Func`1")]
    [InlineData(2, false, false, true, "System.Func`3")]
    [InlineData(1, true, true, true, "System.Func`2")]
    [InlineData(1, true, true, false, "System.Action`1")]
    public void MetadataFallbackUsesExactDelegateNameAndArguments(
        int count, bool noResult, bool inhabited, bool applyPolicy, string expectedName)
    {
        var services = Services();
        Set(services, "get_UsesInhabitedDelegateResults", inhabited);
        var input = Named("Types", "Example.Input");
        var result = Named("Types", "Example.Result");
        Set(result, "get_SpecialType", noResult ? SpecialType.System_Void : SpecialType.None);
        var unit = Named("Types", "Example.Unit");
        Set(services, "GetSpecialType", unit);
        var definition = Named("Types", expectedName);
        var parameters = Enumerable.Repeat<TypeSymbol>(input, count).ToArray();
        Set(services, "GetTypeByMetadataName", (Func<object?[]?, object?>)(args =>
        {
            Assert.Equal(expectedName, args![0]);
            return definition;
        }));
        if (expectedName != "System.Action")
        {
            Set(definition, "Construct", (Func<object?[]?, object?>)(args =>
            {
                var arguments = Assert.IsType<TypeSymbol[]>(args![0]);
                Assert.NotSame(parameters, arguments);
                Assert.Equal(parameters, arguments.Take(count));
                Assert.Equal(count + (expectedName.StartsWith("System.Func") ? 1 : 0), arguments.Length);
                if (arguments.Length > count)
                    Assert.Same(noResult ? unit : result, arguments[^1]);
                return definition;
            }));
        }

        Assert.Same(definition, Compilation.Create("Factory").CreateFunctionTypeSymbol(services, parameters, result, applyPolicy));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void StructuralFunctionKeepsMetadataVoidSeparateFromSourceUnit(bool applyPolicy)
    {
        var services = Services();
        Set(services, "get_UsesStructuralFunctions", true);
        Set(services, "get_UsesInhabitedDelegateResults", true);
        Set(services, "get_SystemNamespace", (Func<object?[]?, object?>)(_ => throw new InvalidOperationException()));
        var root = Named("Core", "System.Object");
        var unit = Named("Core", "System.Unit");
        var result = Named("Core", "System.Void");
        Set(result, "get_SpecialType", SpecialType.System_Void);
        Set(services, "GetSpecialType", (Func<object?[]?, object?>)(args =>
            (SpecialType)args![0]! == SpecialType.System_Unit ? unit : root));
        TypeSymbol[] parameters = [root];
        var function = Assert.IsType<StructuralFunctionTypeSymbol>(
            Compilation.Create("Factory").CreateFunctionTypeSymbol(services, parameters, result, applyPolicy));
        parameters[0] = unit;
        Assert.Same(root, Assert.Single(function.ParameterTypes));
        Assert.Equal(RefKind.None, Assert.Single(function.ParameterRefKinds));
        Assert.Same(applyPolicy ? unit : result, function.ReturnType);
    }

    [Fact]
    public void DelegateLookupUsesTheMatchingNamespaceArityBeforeMetadata()
    {
        var services = Services();
        var system = Make<NamespaceSymbol>(SymbolKind.Namespace, "System");
        var wrong = Named("Core", "System.Func");
        var definition = Named("Core", "System.Func");
        Set(wrong, "get_Arity", 2);
        Set(definition, "get_Arity", 1);
        Set(definition, "Construct", (Func<object?[]?, object?>)(args => Assert.Single((TypeSymbol[])args![0]!)));
        Set(system, "GetMembers", ImmutableArray.Create<Symbol>(wrong, definition));
        Set(services, "get_SystemNamespace", system);
        var result = Named("Types", "Result");
        Assert.Same(result, Compilation.Create("Factory").CreateFunctionTypeSymbol(services, [], result, true));
    }

    [Fact]
    public void MissingNominalDelegatePreservesSignatureForSynthesis()
    {
        var compilation = Compilation.Create("Factory");
        var services = DelegateServices();
        var result = Primitive(SpecialType.System_Int32);
        var parameters = new TypeSymbol[] { result };
        var first = Assert.IsType<SynthesizedDelegateTypeSymbol>(
            compilation.CreateFunctionTypeSymbol(services, parameters, result, true));
        parameters[0] = Primitive(SpecialType.System_String);
        Assert.Same(result, Assert.Single(first.ParameterTypes));
        Assert.Equal(RefKind.None, Assert.Single(first.ParameterRefKinds));
        Assert.Same(result, first.ReturnType);
        Assert.Same(first, compilation.GetMethodReferenceDelegate(services, Method(result, (result, RefKind.None))));
        Assert.Same(first, Assert.Single(compilation.GetSynthesizedDelegateTypes()));
    }

    [Fact]
    public void DelegateCacheUsesSymbolEqualityOrderedTypesRefKindsAndResult()
    {
        var services = DelegateServices();
        var compilation = Compilation.Create("Factory");
        var integer = Primitive(SpecialType.System_Int32);
        var text = Primitive(SpecialType.System_String);
        var otherInteger = Primitive(SpecialType.System_Int32);
        var first = Resolve(integer, integer, text, RefKind.Ref);
        Assert.Same(first, Resolve(otherInteger, otherInteger, text, RefKind.Ref));
        Assert.NotSame(first, Resolve(integer, text, integer, RefKind.Ref));
        Assert.NotSame(first, Resolve(integer, integer, text, RefKind.Out));
        Assert.NotSame(first, Resolve(text, integer, text, RefKind.Ref));
        Assert.Equal(4, compilation.GetSynthesizedDelegateTypes().Select(type => type.Name).Distinct().Count());
        Assert.NotSame(first, Compilation.Create("Factory").GetMethodReferenceDelegate(services,
            Method(integer, (integer, RefKind.None), (text, RefKind.Ref))));

        NamedTypeSymbol Resolve(TypeSymbol result, TypeSymbol left, TypeSymbol right, RefKind kind)
            => compilation.GetMethodReferenceDelegate(services, Method(result, (left, RefKind.None), (right, kind)));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MethodReferenceReadsParametersOnceAndPreservesMixedModes(bool structural)
    {
        var services = DelegateServices();
        Set(services, "get_UsesStructuralFunctions", structural);
        var compilation = Compilation.Create("Factory");
        var integer = Primitive(SpecialType.System_Int32);
        var method = Method(integer, (integer, RefKind.Ref), (integer, RefKind.None), (integer, RefKind.Out));
        var type = compilation.GetMethodReferenceDelegate(services, method);
        if (structural)
        {
            Assert.IsType<StructuralFunctionTypeSymbol>(type);
            Assert.Empty(compilation.GetSynthesizedDelegateTypes());
        }
        else
        {
            Assert.Same(type, Assert.Single(compilation.GetSynthesizedDelegateTypes()));
        }

        var invoke = Assert.IsAssignableFrom<MethodSymbol>(Assert.Single(type.GetMembers("Invoke")));
        Assert.Equal(new[] { RefKind.Ref, RefKind.None, RefKind.Out }, invoke.Parameters.Select(parameter => parameter.RefKind));
        Assert.Same(integer, invoke.ReturnType);
    }

    [Fact]
    public void ParameterlessMethodReferenceReusesNominalAction()
    {
        var services = Services();
        var compilation = Compilation.Create("Factory");
        var action = Make<NamedTypeSymbol>(SymbolKind.Type, "Action", TypeKind.Delegate);
        Set(services, "GetTypeByMetadataName", action);
        Assert.Same(action, compilation.GetMethodReferenceDelegate(services, Method(Primitive(SpecialType.System_Void))));
        Assert.Empty(compilation.GetSynthesizedDelegateTypes());
    }

    private static MethodSymbol Method(TypeSymbol result, params (TypeSymbol Type, RefKind Kind)[] inputs)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Call");
        Set(method, "get_ReturnType", result);
        Set(method, "get_Parameters", inputs.Select(input =>
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "arg");
            Set(parameter, "get_Type", input.Type);
            Set(parameter, "get_RefKind", input.Kind);
            return parameter;
        }).ToImmutableArray());
        ((IdentityProxy)(object)method).ReadOnce.Add("get_Parameters");
        return method;
    }

    private static NamedTypeSymbol Primitive(SpecialType special)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, special.ToString(),
            special == SpecialType.System_String ? TypeKind.Class : TypeKind.Struct);
        Set(type, "get_SpecialType", special);
        Set(type, "get_IsRefLikeType", false);
        return type;
    }

    private static TypeConstructionServices DelegateServices()
    {
        var services = Services();
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Factory");
        var module = Make<ModuleSymbol>(SymbolKind.Module, "Factory");
        Set(assembly, "get_ContainingModule", module);
        Set(module, "get_ContainingAssembly", assembly);
        Set(services, "get_SourceGlobalNamespace", new SourceNamespaceSymbol("", assembly, null, [], []));
        Set(services, "GetSpecialType", (Func<object?[]?, object?>)(args => Primitive((SpecialType)args![0]!)));
        Set(services, "GetTypeByMetadataName", null);
        return services;
    }

    [Fact]
    public void TupleConstructionHandlesEmptyStructuralAndMissingStorage()
    {
        var services = Services();
        var element = Named("Types", "Example.Element");
        var error = Named("Types", "Example.Error");
        Set(services, "GetSpecialType", element);
        Assert.Same(element, Compilation.CreateTupleTypeSymbol(services, []));
        Set(services, "get_UsesStructuralTuples", true);
        var tuple = Assert.IsType<StructuralTupleTypeSymbol>(
            Compilation.CreateTupleTypeSymbol(services, [("x", element), (null, element)]));
        Assert.Equal(new[] { "x", "Item2" }, tuple.TupleElements.Select(field => field.Name));
        Set(services, "get_UsesStructuralTuples", false);
        Set(services, "ResolveTupleDefinition", null);
        Set(services, "get_ErrorTypeSymbol", error);
        Assert.Same(error, Compilation.CreateTupleTypeSymbol(services, [("x", element)]));
    }

    [Fact]
    public void CompositeFactoriesPreserveElementIdentityAndNormalizeSingletons()
    {
        var compilation = Compilation.Create("Shapes");
        var services = Services();
        var element = Named("Types", "Example.Element");
        Set(element, "get_TypeKind", TypeKind.Interface);
        Set(element, "get_IsUnboundGenericType", false);
        Set(services, "GetSpecialType", Named("Core", "System.Array"));
        var array = Assert.IsAssignableFrom<ArrayTypeSymbol>(Compilation.CreateArrayTypeSymbol(services, element, 1, 7));
        Assert.Same(element, array.ElementType);
        Assert.Equal(7, array.FixedLength);
        Assert.Same(element, Assert.IsAssignableFrom<PointerTypeSymbol>(compilation.CreatePointerTypeSymbol(element)).PointedAtType);
        Assert.Same(element, compilation.CreateIntersectionTypeSymbol(element));
        Assert.Same(element, compilation.CreateStructuralUnionTypeSymbol(element));
        Set(element, "Construct", (Func<object?[]?, object?>)(args => Assert.Single((TypeSymbol[])args![0]!)));
        Assert.Same(array, compilation.ConstructGenericType(element, [array]));
    }

    internal static TypeConstructionServices Services()
    {
        var services = Make<TypeConstructionServices>(SymbolKind.Assembly, "Services");
        Set(services, "get_SystemNamespace", null);
        Set(services, "get_UsesStructuralFunctions", false);
        Set(services, "get_UsesInhabitedDelegateResults", false);
        return services;
    }
}
