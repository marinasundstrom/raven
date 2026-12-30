using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class RuntimeResolverContractTests
{
    [Fact]
    public void RuntimeTypeLookupFindsLaterBuildersByMetadataNameAndPreservesArgumentOrder()
    {
        static Compilation Source(string name) => Compilation.Create(name,
            [SyntaxTree.ParseText("public class Pair<A, B> { }")], [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var compilation = Source("Emitted");
        var definition = compilation.GetTypeByMetadataName("Pair`2")!;
        var alternate = Source("Recreated").GetTypeByMetadataName("Pair`2")!;
        Assert.False(SymbolEqualityComparer.Default.Equals(definition, alternate));
        var generator = new CodeGenerator(compilation);
        Assert.False(generator.TryGetRuntimeTypeForSymbol(alternate, out var missing));
        Assert.Null(missing);

        using var image = new MemoryStream();
        generator.Emit(image, null);
        var owner = generator.GetOrCreateTypeGenerator(definition);
        Assert.NotNull(owner.TypeBuilder);
        Assert.NotNull(owner.Type);
        Assert.Same(owner.Type, generator.GetTypeBuilder(definition));
        Assert.True(generator.TryGetRuntimeTypeForSymbol(alternate, out var open));
        Assert.Same(owner.TypeBuilder, open);

        var late = generator.GetOrCreateTypeGenerator(alternate);
        var pair = (NamedTypeSymbol)alternate.Construct(compilation.GetSpecialType(SpecialType.System_String),
            compilation.GetSpecialType(SpecialType.System_Int32));
        Assert.True(generator.TryEnsureRuntimeTypeForSymbol(pair, out var closed));
        Assert.Same(open, closed.GetGenericTypeDefinition());
        Assert.Equal(new[] { "System.String", "System.Int32" }, closed.GetGenericArguments().Select(type => type.FullName));
        Assert.Null(late.TypeBuilder);
    }

    [Fact]
    public void RuntimeTypeMissDoesNotRecomputeRegisteredMetadataNames()
    {
        var generator = CreateGenerator();
        var pending = MetadataSymbolFixture.Named("Source", "Example.Pending");
        MetadataSymbolFixture.Set(pending, "get_TypeParameters", System.Collections.Immutable.ImmutableArray<TypeParameterSymbol>.Empty);
        MetadataSymbolFixture.Set(pending, "get_Arity", 0);
        ((MetadataSymbolFixture.IdentityProxy)(object)pending).ReadOnce.Add("ToFullyQualifiedMetadataName");
        generator.GetOrCreateTypeGenerator(pending);

        var missing = generator.Compilation.GetTypeByMetadataName("System.String")!;
        Assert.False(generator.TryGetRuntimeTypeForSymbol(missing, out _));
        Assert.False(generator.TryEnsureRuntimeTypeForSymbol(missing, out _));
    }

    private sealed class ValueBound<T> where T : struct
    {
        public static void Check<U>() where U : struct { }
    }

    public static void WideTupleReference(
        (int a, int b, int c, int d, int e, int f, int g, string? h, string i) value)
    { }

    [Theory]
    [InlineData(127)]
    [InlineData(128)]
    [InlineData(16383)]
    [InlineData(16384)]
    public void UnionAttributeStringsRoundTripAcrossUtf8LengthBoundaries(int byteCount)
    {
        var name = new string('x', byteCount - 2) + "é";
        var assembly = System.Reflection.Emit.AssemblyBuilder.DefineDynamicAssembly(
            new System.Reflection.AssemblyName("UnionAttributeTest"), System.Reflection.Emit.AssemblyBuilderAccess.RunAndCollect);
        assembly.SetCustomAttribute(typeof(UnionCaseProbeAttribute).GetConstructors().Single(),
            AttributeBlob.UnionCase(name, "Étape", 258));
        var data = Assert.Single(assembly.GetCustomAttributesData(), item => item.AttributeType == typeof(UnionCaseProbeAttribute));
        Assert.Equal(name, data.ConstructorArguments[0].Value);
        Assert.Equal("Étape", data.ConstructorArguments[1].Value);
        Assert.Equal(258, data.ConstructorArguments[2].Value);
    }

    [Fact]
    public void EmbeddedFixedLengthAttributeExposesReadOnlyLengthOnParameterAndReturn()
    {
        var tree = SyntaxTree.ParseText("""
            public class Reader {
                public static func Echo(values: int[3]) -> int[3] => values
            }
            """);
        var compilation = Compilation.Create("FixedLengthMetadata", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = System.Reflection.Assembly.Load(image.ToArray());
        var method = assembly.GetType("Reader")!.GetMethod("Echo")!;
        foreach (var parameter in new[] { Assert.Single(method.GetParameters()), method.ReturnParameter })
        {
            var attribute = Assert.Single(parameter.GetCustomAttributes(false),
                a => a.GetType().FullName == "System.Runtime.CompilerServices.FixedLengthArrayAttribute");
            Assert.Same(assembly, attribute.GetType().Assembly);
            var length = attribute.GetType().GetProperty("Length")!;
            Assert.Equal(3, length.GetValue(attribute));
            Assert.False(length.CanWrite);
            Assert.Equal("get_Length", length.GetMethod!.Name);
        }
    }

    [Fact]
    public void IteratorMetadataReferencesTheGeneratedGenericTypeDefinition()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Collections.Generic.*

            public class Reader {
                public static func Values<T>(value: T) -> IEnumerable<T> {
                    yield value
                }
            }
            """);
        var compilation = Compilation.Create("IteratorMetadata", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = System.Reflection.Assembly.Load(image.ToArray());
        var method = assembly.GetType("Reader")!.GetMethod("Values")!;
        var attribute = Assert.Single(method.GetCustomAttributes(false).OfType<System.Runtime.CompilerServices.IteratorStateMachineAttribute>());
        var values = method.MakeGenericMethod(typeof(int)).Invoke(null, [42])!;
        Assert.Equal(values.GetType().GetGenericTypeDefinition(), attribute.StateMachineType);
        Assert.Equal([42], Assert.IsAssignableFrom<IEnumerable<int>>(values).ToArray());
    }

    [Fact]
    public void WideTupleAnnotationsMatchCSharpAcrossRestBoundary()
    {
        var tree = SyntaxTree.ParseText("""
            public class Reader {
                public static func Read(value: (a: int, b: int, c: int, d: int, e: int, f: int, g: int, h: string?, i: string)) -> unit { }
            }
            """);
        var compilation = Compilation.Create("WideAnnotations", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var emitted = System.Reflection.Assembly.Load(image.ToArray()).GetType("Reader")!;
        var actual = Assert.Single(emitted.GetMethod("Read")!.GetParameters());
        var expected = Assert.Single(typeof(RuntimeResolverContractTests).GetMethod(nameof(WideTupleReference))!.GetParameters());
        Assert.Equal(expected.ParameterType, actual.ParameterType);
        Assert.Equal(Names(expected), Names(actual));
        var context = new System.Reflection.NullabilityInfoContext();
        Assert.Equal(RestStates(context.Create(expected)), RestStates(context.Create(actual)));

        static string?[] Names(System.Reflection.ParameterInfo parameter)
            => Assert.Single(parameter.GetCustomAttributes(false).OfType<System.Runtime.CompilerServices.TupleElementNamesAttribute>())
                .TransformNames.ToArray();

        static System.Reflection.NullabilityState[] RestStates(System.Reflection.NullabilityInfo info)
            => info.GenericTypeArguments[7].GenericTypeArguments.Select(item => item.ReadState).ToArray();
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ObjectAttributeArgumentsPreserveEnumAndArrayTypes(bool empty)
    {
        var compilation = Compilation.Create("AttributeArguments", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(MetadataReference.CreateFromFile(typeof(object).Assembly.Location),
                MetadataReference.CreateFromFile(typeof(BoxedArgumentsAttribute).Assembly.Location));
        var owner = compilation.GetTypeByMetadataName(typeof(BoxedArgumentsAttribute).FullName!)!;
        var constructor = Assert.Single(owner.InstanceConstructors);
        var number = compilation.GetSpecialType(SpecialType.System_Int32);
        var day = compilation.GetTypeByMetadataName("System.DayOfWeek")!;
        var arrayType = compilation.CreateArrayTypeSymbol(number);
        var array = Box(empty ? new BoundEmptyCollectionExpression(arrayType)
            : new BoundCollectionExpression(arrayType, [new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, number)]));
        var weekday = Box(new BoundFieldAccess(Assert.Single(day.GetMembers("Friday").OfType<FieldSymbol>())));
        TypedConstant Box(BoundExpression expression) => AttributeDataFactory.CreateTypedConstant(
            new BoundConversionExpression(expression, compilation.GetSpecialType(SpecialType.System_Object), new Conversion(isImplicit: true)));

        var data = new AttributeData(owner, constructor, [array],
            [new("Day", weekday), new("Numbers", array)], null);
        var generator = new CodeGenerator(compilation);
        var assembly = System.Reflection.Emit.AssemblyBuilder.DefineDynamicAssembly(
            new System.Reflection.AssemblyName("BoxedAttributeTest"), System.Reflection.Emit.AssemblyBuilderAccess.RunAndCollect);
        generator.ApplyCustomAttributes([data], assembly.SetCustomAttribute);

        var attribute = Assert.IsType<BoxedArgumentsAttribute>(Assert.Single(assembly.GetCustomAttributes(typeof(BoxedArgumentsAttribute), false)));
        int[] expected = empty ? [] : [42];
        Assert.Equal(expected, Assert.IsType<int[]>(attribute.Value));
        Assert.Equal(expected, Assert.IsType<int[]>(attribute.Numbers));
        Assert.Equal(DayOfWeek.Friday, Assert.IsType<DayOfWeek>(attribute.Day));
    }

    [Theory]
    [InlineData(64)]
    [InlineData(65)]
    public void GenericConstraintCanReferenceLastParameterOfWideOwner(int count)
    {
        var parameters = string.Join(", ", Enumerable.Range(0, count).Select(i => $"T{i}"));
        var source = $"public class Wide<{parameters}> where T0: System.IComparable<T{count - 1}> {{ }}";
        var compilation = Compilation.Create("WideConstraints", [SyntaxTree.ParseText(source)],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var owner = System.Reflection.Assembly.Load(image.ToArray()).GetType($"Wide`{count}", throwOnError: true)!;
        var arguments = owner.GetGenericArguments();
        var constraint = Assert.Single(arguments[0].GetGenericParameterConstraints());
        Assert.Equal(typeof(IComparable<>), constraint.GetGenericTypeDefinition());
        Assert.Same(arguments[^1], Assert.Single(constraint.GetGenericArguments()));
    }

    [Fact]
    public void RegisteringAnAliasKeepsTheOriginalBuildersConstraints()
    {
        var tree = SyntaxTree.ParseText("""
            public class Original<T> where T: class { }
            public class Alias<U> { }
            """);
        var compilation = Compilation.Create("AliasConstraints", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var original = compilation.GetTypeByMetadataName("Original`1")!.TypeParameters;
        var alias = compilation.GetTypeByMetadataName("Alias`1")!.TypeParameters;
        var assembly = System.Reflection.Emit.AssemblyBuilder.DefineDynamicAssembly(
            new System.Reflection.AssemblyName("AliasOwner"), System.Reflection.Emit.AssemblyBuilderAccess.RunAndCollect);
        var owner = assembly.DefineDynamicModule("AliasOwner").DefineType("Owner");
        var builders = owner.DefineGenericParameters("T");
        var generator = new CodeGenerator(compilation);

        generator.RegisterGenericParameters(original, builders);
        generator.RegisterGenericParameters(alias, builders);

        Assert.True(generator.TryGetRuntimeTypeForTypeParameter(alias[0], out var resolved));
        Assert.Same(builders[0], resolved);
        var parameter = Assert.Single(owner.CreateType()!.GetGenericArguments());
        Assert.True(parameter.GenericParameterAttributes.HasFlag(System.Reflection.GenericParameterAttributes.ReferenceTypeConstraint));
    }

    [Fact]
    public void ValueTypeBoundsMatchCSharpOnOwnersAndMethods()
    {
        var tree = SyntaxTree.ParseText("""
            public class ValueBound<T> where T: struct {
                public static func Check<U>() -> unit where U: struct { }
            }
            """);
        var compilation = Compilation.Create("ValueBounds", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("; ", result.Diagnostics));
        var emitted = System.Reflection.Assembly.Load(image.ToArray()).GetType("ValueBound`1")!;
        var reference = typeof(ValueBound<>);
        Compare(reference.GetGenericArguments(), emitted.GetGenericArguments());
        Compare(reference.GetMethod("Check")!.GetGenericArguments(), emitted.GetMethod("Check")!.GetGenericArguments());

        static void Compare(Type[] expected, Type[] actual)
        {
            var csharp = Assert.Single(expected);
            var raven = Assert.Single(actual);
            Assert.Equal(csharp.GenericParameterAttributes, raven.GenericParameterAttributes);
            Assert.Equal(csharp.GetGenericParameterConstraints(), raven.GetGenericParameterConstraints());
        }
    }

    [Fact]
    public void MetadataParameterUsesTheCachedRuntimeMethodDefinition()
    {
        var generator = CreateGenerator();
        var method = Assert.Single(generator.Compilation.GetTypeByMetadataName("System.Array")!
            .GetMembers("Empty").OfType<MethodSymbol>());
        var parameter = Assert.Single(method.TypeParameters);
        Assert.False(generator.TryGetRuntimeMethod(method, out var missing));
        Assert.Null(missing);

        // A distinct runtime owner makes fallback to Array.Empty observable.
        var definition = typeof(Enumerable).GetMethod(nameof(Enumerable.Empty))!;
        var constructed = definition.MakeGenericMethod(typeof(string));
        generator.CacheRuntimeMethod(method, constructed);
        Assert.True(generator.TryGetRuntimeMethod(method, out var cached));
        Assert.Same(constructed, cached);
        Assert.True(generator.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out var resolved));
        Assert.Same(Assert.Single(definition.GetGenericArguments()), resolved);
    }

    [Fact]
    public void BodyResolutionSkipsSignaturePlaceholdersWithoutReplacingConcreteAliases()
    {
        var generator = CreateGenerator();
        var parameter = Assert.Single(Assert.Single(generator.Compilation.GetTypeByMetadataName("System.Array")!
            .GetMembers("Empty").OfType<MethodSymbol>()).TypeParameters);
        generator.CacheRuntimeTypeParameter(parameter, typeof(string));
        var placeholder = Type.MakeGenericMethodParameter(0);
        using (generator.PushGenericParameterAliases([parameter], [placeholder]))
        {
            Assert.True(generator.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out var body));
            Assert.Equal(typeof(string), body);
            Assert.True(generator.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.Signature, out var signature));
            Assert.Same(placeholder, signature);
        }

        Assert.True(generator.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out var restored));
        Assert.Equal(typeof(string), restored);
    }

    [Fact]
    public void CurrentMethodFallbackDoesNotEscapeItsEmissionScope()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var owner = compilation.GetTypeByMetadataName("System.Array")!;
        var source = new SourceMethodSymbol("Source", compilation.GetSpecialType(SpecialType.System_Void),
            [], owner, owner, owner.ContainingNamespace, [], [], isStatic: true);
        var parameter = new SourceTypeParameterSymbol("T", source, null, null, [], [], 0,
            TypeParameterConstraintKind.None, [], VarianceKind.None);
        source.SetTypeParameters([parameter]);
        var current = Assert.Single(owner.GetMembers("Empty").OfType<MethodSymbol>());
        generator.CurrentEmittingMethod = current;
        foreach (var runtimeType in new[] { typeof(string), typeof(int) })
        {
            generator.CacheRuntimeTypeParameter(Assert.Single(current.TypeParameters), runtimeType);
            Assert.True(generator.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out var resolved));
            Assert.Equal(runtimeType, resolved);
        }

        generator.CurrentEmittingMethod = null;
        Assert.False(generator.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out _));
        Assert.True(generator.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.Signature, out var placeholder));
        Assert.True(placeholder.IsSignatureType);
        Assert.False(generator.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out _));
    }

    [Fact]
    public void RepeatedClosureAliasRestoresTheEnclosingRuntimeBinding()
    {
        var generator = CreateGenerator();
        var parameter = Assert.Single(generator.Compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!.TypeParameters);
        generator.CacheRuntimeTypeParameter(parameter, typeof(int));
        generator.RegisterGenericParameterAliases([parameter], [typeof(string)]);
        generator.RegisterGenericParameterAliases([parameter], [typeof(string)]);
        generator.UnregisterGenericParameters([parameter]);

        Assert.True(generator.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out var outer));
        Assert.Equal(typeof(string), outer);
        generator.UnregisterGenericParameters([parameter]);
        Assert.True(generator.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out var original));
        Assert.Equal(typeof(int), original);
    }

    [Fact]
    public void NestedAliasScopesPreserveMetadataSnapshotsAndDisposeOnce()
    {
        var compilation = CreateGenerator().Compilation;
        var parameter = Assert.Single(Assert.Single(compilation.GetTypeByMetadataName("System.Array")!
            .GetMembers("Empty").OfType<MethodSymbol>()).TypeParameters);
        var bindings = new RuntimeGenericBindings();
        var key = RuntimeTypeParameterKey.Create(parameter);
        var alias = typeof(Dictionary<,>).GetGenericArguments()[1];
        bindings.Set(parameter, typeof(int));
        var outer = bindings.PushAliases([parameter], [alias]);
        var snapshot = bindings.Aliases;
        using (bindings.PushAliases([parameter], [typeof(string)]))
        {
            Assert.Empty(bindings.Aliases);
            Assert.Equal(typeof(string), bindings.GetStack(parameter)!.Peek());
        }

        Assert.Equal(new GenericSlot(false, 1), bindings.Aliases[key]);
        Assert.Equal(alias, bindings.GetStack(parameter)!.Peek());
        outer.Dispose();
        outer.Dispose();
        Assert.Empty(bindings.Aliases);
        Assert.Equal(typeof(int), Assert.Single(bindings.GetStack(parameter)!));
        Assert.Equal(new GenericSlot(false, 1), snapshot[key]);
        Assert.Throws<ArgumentException>(() => bindings.PushAliases([parameter], []));
        Assert.Equal(typeof(int), Assert.Single(bindings.GetStack(parameter)!));
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(7)]
    [InlineData(8)]
    [InlineData(14)]
    [InlineData(15)]
    [InlineData(21)]
    [InlineData(22)]
    [InlineData(57)]
    public void RuntimeTuplePreservesElementOrderAcrossRestBoundaries(int count)
    {
        var compilation = CreateGenerator().Compilation;
        Type[] choices = [typeof(int), typeof(string), typeof(bool), typeof(double), typeof(Guid)];
        var elements = Enumerable.Range(0, count).Select(i => choices[i % choices.Length]).ToArray();
        var original = elements.ToArray();

        var tuple = TypeSymbolExtensionsForCodeGen.GetValueTupleClrType(elements, compilation);

        Assert.Equal(original, elements);
        var value = Assert.IsAssignableFrom<System.Runtime.CompilerServices.ITuple>(Activator.CreateInstance(tuple));
        Assert.Equal(count, value.Length);
        for (var i = 0; i < count; i++)
        {
            if (original[i] == typeof(string))
                Assert.Null(value[i]);
            else
                Assert.Equal(original[i], value[i]!.GetType());
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MemberResolutionTracksTheActiveMethodSlotWithinOneEmission(bool array)
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var list = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var slot = Assert.Single(Assert.Single(compilation.GetTypeByMetadataName("System.Array")!
            .GetMembers("Empty").OfType<MethodSymbol>()).TypeParameters);
        TypeSymbol argument = array ? compilation.CreateArrayTypeSymbol(slot) : slot;
        var owner = Assert.IsType<ConstructedNamedTypeSymbol>(list.Construct(argument));
        var constructor = Assert.Single(owner.InstanceConstructors.Where(ctor => ctor.Parameters.IsEmpty));
        var clear = Assert.Single(owner.GetMembers("Clear").OfType<MethodSymbol>()
            .Where(method => method.DeclaredAccessibility == Accessibility.Public));

        foreach (var active in new[] { typeof(string), typeof(int), typeof(string) })
        {
            generator.CacheRuntimeTypeParameter(slot, active);
            var expected = typeof(List<>).MakeGenericType(array ? active.MakeArrayType() : active);
            var create = generator.RuntimeSymbolResolver.GetConstructorInfo(constructor);
            var reset = generator.RuntimeSymbolResolver.GetMethodInfo(clear);

            Assert.Equal(expected, create.DeclaringType);
            Assert.Equal(expected, reset.DeclaringType);
            var instance = Assert.IsAssignableFrom<System.Collections.IList>(create.Invoke(null));
            Assert.Equal(expected, instance.GetType());
            reset.Invoke(instance, null);
        }
    }

    [Fact]
    public void BuilderCacheSeparatesDefinitionsAndOrderedSubstitutions()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var owner = compilation.GetTypeByMetadataName("System.Collections.Generic.Dictionary`2")!;
        var source = new SourceMethodSymbol("Clear", compilation.GetSpecialType(SpecialType.System_Void),
            [], owner, owner, owner.ContainingNamespace, [], [], isStatic: false);
        var integer = compilation.GetSpecialType(SpecialType.System_Int32);
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var definition = typeof(Dictionary<,>).GetMethod("Clear")!;
        var forward = typeof(Dictionary<int, string>).GetMethod("Clear")!;
        var reverse = typeof(Dictionary<string, int>).GetMethod("Clear")!;

        generator.AddMemberBuilder(source, forward, [integer, text]);
        Assert.False(generator.HasMemberBuilder(source));
        generator.AddMemberBuilder(source, definition);
        Assert.True(generator.HasMemberBuilder(source));
        Assert.False(generator.TryGetMemberBuilder(source, [text, integer], out var missing));
        Assert.Null(missing);
        generator.AddMemberBuilder(source, reverse, [text, integer]);

        Assert.True(generator.TryGetMemberBuilder(source, [], out var open));
        Assert.Same(definition, open);
        Assert.True(generator.TryGetMemberBuilder(source, [integer, text], out var first));
        Assert.Same(forward, first);
        Assert.True(generator.TryGetMemberBuilder(source, [text, integer], out var second));
        Assert.Same(reverse, second);

        var empty = new MemberBuilderCacheKey(source, default);
        Assert.Equal(empty, new MemberBuilderCacheKey(source, []));
        Assert.NotEqual(empty, new MemberBuilderCacheKey(source, [integer, text]));
    }

    [Fact]
    public void BuilderCacheRetainsClosedArgumentsAndSkipsNestedMethodSlots()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var owner = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var slot = Assert.Single(Assert.Single(compilation.GetTypeByMetadataName("System.Array")!
            .GetMembers("Empty").OfType<MethodSymbol>()).TypeParameters);
        var source = new SourceMethodSymbol("Clear", compilation.GetSpecialType(SpecialType.System_Void),
            [], owner, owner, owner.ContainingNamespace, [], [], isStatic: false);
        var dependent = owner.Construct(compilation.CreateArrayTypeSymbol(slot));
        var closed = owner.Construct(compilation.GetSpecialType(SpecialType.System_Int32));
        var method = typeof(List<int>).GetMethod("Clear")!;

        generator.AddMemberBuilder(source, method, [dependent]);
        generator.AddMemberBuilder(source, method, [closed]);

        Assert.False(generator.TryGetMemberBuilder(source, [dependent], out _));
        Assert.True(generator.TryGetMemberBuilder(source, [closed], out var cached));
        Assert.Same(method, cached);
    }

    [Fact]
    public void MemberLookupProjectsOpenAndSubstitutedSignaturesOntoClosedOwner()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var definition = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var list = Assert.IsType<ConstructedNamedTypeSymbol>(
            definition.Construct(compilation.GetSpecialType(SpecialType.System_String)));
        var owner = typeof(List<string>);
        var capacity = Assert.Single(list.InstanceConstructors.Where(ctor =>
            ctor.Parameters.Length == 1 && ctor.Parameters[0].Type.SpecialType == SpecialType.System_Int32));
        var collection = Assert.Single(list.InstanceConstructors.Where(ctor =>
            ctor.Parameters.Length == 1 && ctor.Parameters[0].Type.SpecialType != SpecialType.System_Int32));
        var add = Assert.Single(list.GetMembers("Add").OfType<MethodSymbol>().Where(method =>
            method.DeclaredAccessibility == Accessibility.Public && method.Parameters.Length == 1));

        var constructor = RuntimeMemberLookup.TryResolveConstructor(collection, owner, generator);
        var method = RuntimeMemberLookup.TryResolveMethod(add, owner, generator);

        Assert.Equal(owner.GetConstructor([typeof(int)]),
            RuntimeMemberLookup.TryResolveConstructor(capacity, owner, generator));
        Assert.Equal(owner.GetConstructor([typeof(IEnumerable<string>)]), constructor);
        Assert.Equal(owner.GetMethod("Add"), method);
        Assert.NotNull(constructor);
        Assert.NotNull(method);
        var instance = Assert.IsType<List<string>>(constructor.Invoke([new[] { "first" }]));
        method.Invoke(instance, ["second"]);
        Assert.Equal(new[] { "first", "second" }, instance);
        Assert.Null(RuntimeMemberLookup.TryResolveMethod(add, typeof(Dictionary<string, int>), generator));
        Assert.Null(RuntimeMemberLookup.TryResolveConstructor(collection, typeof(Dictionary<string, int>), generator));
    }

    [Fact]
    public void ConstructedConstructorUsesOwnerEvenWithoutMethodArguments()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var definition = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var constructor = Assert.Single(definition.InstanceConstructors.Where(ctor => ctor.Parameters.IsEmpty));
        var strings = new ConstructedMethodSymbol(constructor, [],
            Assert.IsType<ConstructedNamedTypeSymbol>(definition.Construct(compilation.GetSpecialType(SpecialType.System_String))));
        var numbers = new ConstructedMethodSymbol(constructor, [],
            Assert.IsType<ConstructedNamedTypeSymbol>(definition.Construct(compilation.GetSpecialType(SpecialType.System_Int32))));

        var first = generator.RuntimeSymbolResolver.GetConstructorInfo(strings);
        Assert.IsType<List<string>>(first.Invoke(null));
        Assert.IsType<List<int>>(generator.RuntimeSymbolResolver.GetConstructorInfo(numbers).Invoke(null));
        Assert.Same(first, generator.RuntimeSymbolResolver.GetConstructorInfo(strings));
        Assert.Equal(typeof(List<>), generator.RuntimeSymbolResolver.GetConstructorInfo(constructor).DeclaringType);
    }

    [Theory]
    [InlineData(RefKind.Ref)]
    [InlineData(RefKind.Out)]
    [InlineData(RefKind.In)]
    [InlineData(RefKind.RefReadOnlyParameter)]
    public void ConstructorLookupPreservesByRefAfterSlotSubstitution(RefKind kind)
    {
        var generator = CreateGenerator();
        var definition = generator.Compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var constructor = Assert.Single(definition.InstanceConstructors.Where(ctor => ctor.Parameters.IsEmpty));
        var slot = Assert.Single(definition.TypeParameters);
        var parameter = new SourceParameterSymbol("value", slot, constructor, definition,
            definition.ContainingNamespace, [], [], kind);
        generator.CacheRuntimeTypeParameter(slot, typeof(int));

        Assert.Equal(typeof(int).MakeByRefType(), RuntimeMemberLookup.ConstructorParameterType(parameter, generator));
    }

    [Fact]
    public void MemberMappingPreservesByRefOverloadsOnConstructedOwners()
    {
        var source = typeof(Overloads<string>);
        var owner = typeof(Overloads<int>);
        var byRef = typeof(long).MakeByRefType();
        var constructor = RuntimeMemberMapping.TryMapConstructor(owner, source.GetConstructor([byRef])!);
        var method = RuntimeMemberMapping.TryMapMethod(owner, source.GetMethod("Set", [byRef])!);

        Assert.NotNull(constructor);
        Assert.NotNull(method);
        Assert.Equal(owner.GetConstructor([byRef]), constructor);
        Assert.Equal(owner.GetMethod("Set", [byRef]), method);
        object?[] arguments = [12L];
        var instance = constructor.Invoke(arguments);
        Assert.Equal(13L, arguments[0]);
        method.Invoke(instance, arguments);
        Assert.Equal(14L, arguments[0]);
    }

    [Fact]
    public void MemberMappingChangesOwnerSlotsAndPreservesMethodArguments()
    {
        var source = typeof(Overloads<string>);
        var owner = typeof(Overloads<int>);
        var selected = source.GetMethod("Project")!.MakeGenericMethod(typeof(double));
        var projected = RuntimeMemberMapping.TryMapMethod(owner, selected);

        Assert.NotNull(projected);
        Assert.Equal(owner, projected.DeclaringType);
        Assert.Equal(typeof(double), Assert.Single(projected.GetGenericArguments()));
        Assert.Equal(3.5, projected.Invoke(null, [42, 3.5]));
        Assert.Same(projected, RuntimeMemberMapping.TryMapMethod(owner, projected));
        Assert.Null(RuntimeMemberMapping.TryMapMethod(null, selected));
        Assert.Null(RuntimeMemberMapping.TryMapMethod(typeof(List<int>), selected));
    }

    [Fact]
    public void MemberMappingProjectsOpenMembersOntoUnfinishedTypes()
    {
        var assembly = new System.Reflection.Emit.PersistedAssemblyBuilder(
            new System.Reflection.AssemblyName("MemberMapping"), typeof(object).Assembly);
        var module = assembly.DefineDynamicModule("MemberMapping");
        var builder = module.DefineType("Owner");
        var slot = Assert.Single(builder.DefineGenericParameters("T"));
        var owner = typeof(List<>).MakeGenericType(slot);

        var method = RuntimeMemberMapping.TryMapMethod(owner, typeof(List<>).GetMethod("Add")!);
        var constructor = RuntimeMemberMapping.TryMapConstructor(owner, typeof(List<>).GetConstructor(Type.EmptyTypes)!);

        Assert.NotNull(method);
        Assert.NotNull(constructor);
        Assert.Equal(owner, method.DeclaringType);
        Assert.Equal(owner, constructor.DeclaringType);
    }

    [Fact]
    public void MemberMappingMatchesDefinitionsAcrossMetadataContexts()
    {
        var generator = CreateGenerator();
        var symbol = generator.Compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var assembly = Assert.IsType<PEAssemblySymbol>(symbol.ContainingAssembly).GetAssemblyInfo();
        var definition = assembly.GetType("System.Collections.Generic.List`1")!;
        var owner = typeof(List<int>);

        var add = RuntimeMemberMapping.TryMapMethod(owner, definition.GetMethod("Add")!);
        var constructor = RuntimeMemberMapping.TryMapConstructor(owner,
            definition.GetConstructor([assembly.GetType("System.Int32")!])!);

        Assert.Equal(owner.GetMethod("Add"), add);
        Assert.Equal(owner.GetConstructor([typeof(int)]), constructor);
    }

    private sealed class Overloads<T>
    {
        public Overloads(ref int value) => value--;

        public Overloads(ref long value) => value++;

        public void Set(ref int value) => value--;

        public void Set(ref long value) => value++;

        public static U Project<U>(T input, U value) => value;
    }

    [Fact]
    public void CarrierProjectionLeavesMethodPlaceholdersAndUnchangedConstructionsIntact()
    {
        var owner = typeof(List<int>);
        var placeholder = Type.MakeGenericMethodParameter(0).MakeArrayType().MakeByRefType();

        Assert.Same(placeholder, RuntimeCarrierProjection.CloseTypeFromMethodContext(placeholder, owner));
        Assert.Same(placeholder, RuntimeCarrierProjection.CloseTypeFromMethodContext(placeholder, null));
        var slot = typeof(List<>).GetGenericArguments()[0];
        var open = typeof(List<>).MakeGenericType(slot.MakeArrayType(1)).MakeByRefType();
        Assert.Same(open, RuntimeCarrierProjection.CloseTypeFromMethodContext(open, typeof(List<>)));
        Assert.Equal(typeof(List<>).MakeGenericType(typeof(int).MakeArrayType(1)).MakeByRefType(),
            RuntimeCarrierProjection.CloseTypeFromMethodContext(open, owner));
    }

    [Fact]
    public void CarrierProjectionSubstitutesUnfinishedBuilderSlotsInsideCases()
    {
        var assembly = new System.Reflection.Emit.PersistedAssemblyBuilder(
            new System.Reflection.AssemblyName("CarrierProjection"), typeof(object).Assembly);
        var module = assembly.DefineDynamicModule("CarrierProjection");
        var owner = module.DefineType("Result");
        var slots = owner.DefineGenericParameters("T", "E");
        var failure = owner.DefineNestedType("Failure");
        failure.DefineGenericParameters("E");
        var open = failure.MakeGenericType(slots[1]);
        var closed = owner.MakeGenericType(typeof(int), typeof(string));

        var projected = RuntimeCarrierProjection.CloseTypeFromMethodContext(open, closed);

        Assert.Equal(failure, projected.GetGenericTypeDefinition());
        Assert.Equal(typeof(string), Assert.Single(projected.GetGenericArguments()));
    }

    [Fact]
    public void CarrierProjectionClosesExtractorOnRuntimeType()
    {
        var open = typeof(Carrier<>).GetMethod(nameof(Carrier<int>.TryGet))!;
        var method = RuntimeCarrierProjection.CloseMethod(typeof(Carrier<int>), open);

        Assert.Equal(typeof(Carrier<int>), method.DeclaringType);
        Assert.False(method.ContainsGenericParameters);
        object?[] arguments = [null];
        Assert.True(Assert.IsType<bool>(method.Invoke(new Carrier<int>(), arguments)));
        Assert.IsType<Carrier<int>.Case>(arguments[0]);
        Assert.Same(method, RuntimeCarrierProjection.CloseMethod(typeof(Carrier<int>), method));
        Assert.Same(open, RuntimeCarrierProjection.CloseMethod(typeof(Extra<int>), open));
    }

    [Fact]
    public void CarrierProjectionClosesOutputCaseFromOpenMethod()
    {
        var method = typeof(Carrier<>).GetMethod(nameof(Carrier<int>.TryGet))!;

        var open = RuntimeCarrierProjection.TryGetOutLocalElementType(method);
        Assert.NotNull(open);
        Assert.Equal(typeof(Carrier<>.Case), open.GetGenericTypeDefinition());
        Assert.Equal(typeof(Carrier<>).GetGenericArguments(), open.GetGenericArguments());
        Assert.Equal(typeof(Carrier<string>.Case),
            RuntimeCarrierProjection.TryGetOutLocalElementType(method, typeof(Carrier<string>)));
        Assert.Equal(typeof(Carrier<int>.Case), RuntimeCarrierProjection.TryGetOutLocalElementType(
            typeof(Carrier<int>).GetMethod(nameof(Carrier<int>.TryGet))!));
        Assert.Null(RuntimeCarrierProjection.TryGetOutLocalElementType(typeof(List<int>).GetMethod("Add")!));
        Assert.Null(RuntimeCarrierProjection.TryGetOutLocalElementType(typeof(List<int>).GetMethod("Clear")!));
    }

    [Fact]
    public void CarrierProjectionMatchesWholeCaseNameAndRequiresCompatibleArity()
    {
        var original = typeof(Carrier<>.Case);
        Assert.Same(original, RuntimeCarrierProjection.CloseNestedCarrierCaseType(original, typeof(Extra<int>)));
        Assert.Same(original, RuntimeCarrierProjection.CloseNestedCarrierCaseType(original, typeof(Prefix<int>)));
        Assert.Equal(typeof(Carrier<int>.Case),
            RuntimeCarrierProjection.CloseNestedCarrierCaseType(typeof(Extra<>.Case<>), typeof(Carrier<int>)));
    }

    private sealed class Carrier<T>
    {
        public sealed class Case;

        public bool TryGet(out Case value)
        {
            value = new Case();
            return true;
        }
    }

    private sealed class Extra<T>
    {
        public sealed class Case<U>;
    }

    private sealed class Prefix<T>
    {
        public sealed class CaseExtended;
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void GenericScopeChecksNestedOwnerEvenForParameterlessMembers(bool methodOwned)
    {
        var slot = methodOwned
            ? typeof(Left).GetMethod(nameof(Left.Identity))!.GetGenericArguments()[0]
            : typeof(List<>).GetGenericArguments()[0];
        var nested = typeof(Dictionary<,>).MakeGenericType(typeof(string), slot.MakeArrayType());
        var owner = typeof(List<>).MakeGenericType(nested);

        Assert.Equal(methodOwned, RuntimeGenericScope.NeedsClosureFix(owner.GetConstructor(Type.EmptyTypes)!));
        Assert.Equal(methodOwned, RuntimeGenericScope.NeedsClosureFix(owner.GetMethod(nameof(List<int>.Clear))!));
    }

    [Fact]
    public void GenericScopeRecognizesWrappedSignaturePlaceholdersWithoutDeclaringMethod()
    {
        var slot = Type.MakeGenericMethodParameter(0);

        Assert.True(RuntimeGenericScope.ContainsMethodSlot(slot));
        Assert.True(RuntimeGenericScope.ContainsMethodSlot(slot.MakeArrayType(2).MakeByRefType()));
        Assert.True(RuntimeGenericScope.ContainsMethodSlot(slot.MakePointerType()));
        Assert.False(RuntimeGenericScope.ContainsMethodSlot(typeof(List<int[]>).MakeByRefType()));
    }

    [Fact]
    public void GenericScopeAllowsMethodSlotsInGenericSignatures()
    {
        var identity = typeof(Left).GetMethod(nameof(Left.Identity))!;

        Assert.False(RuntimeGenericScope.NeedsClosureFix(identity));
        Assert.False(RuntimeGenericScope.NeedsClosureFix(identity.MakeGenericMethod(typeof(int))));
    }

    [Fact]
    public void ImportedParameterlessMembersKeepClosedMetadataOwner()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var definition = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var closed = typeof(List<string>);
        var constructor = new PEMethodSymbol(compilation.ReflectionTypeLoader, closed.GetConstructor(Type.EmptyTypes)!,
            definition, [], addAsMember: false);
        var clear = new PEMethodSymbol(compilation.ReflectionTypeLoader, closed.GetMethod(nameof(List<string>.Clear))!,
            definition, [], addAsMember: false);

        var runtimeConstructor = generator.RuntimeSymbolResolver.GetConstructorInfo(constructor);
        var runtimeMethod = generator.RuntimeSymbolResolver.GetMethodInfo(clear);

        Assert.Equal(closed, runtimeConstructor.DeclaringType);
        Assert.Equal(closed, runtimeMethod.DeclaringType);
        var list = Assert.IsType<List<string>>(runtimeConstructor.Invoke(null));
        list.Add("item");
        runtimeMethod.Invoke(list, null);
        Assert.Empty(list);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ImportedMethodKeepsOwnerArgumentsAbsentFromSignature(bool metadataContext)
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var definition = compilation.GetTypeByMetadataName("System.Collections.Generic.Dictionary`2")!;
        var closed = typeof(Dictionary<string, int[]>);
        var assembly = Assert.IsType<PEAssemblySymbol>(definition.ContainingAssembly).GetAssemblyInfo();
        var declaring = metadataContext
            ? assembly.GetType("System.Collections.Generic.Dictionary`2")!.MakeGenericType(
                assembly.GetType("System.String")!, assembly.GetType("System.Int32")!.MakeArrayType())
            : closed;
        var method = new PEMethodSymbol(compilation.ReflectionTypeLoader, declaring.GetMethod("ContainsKey")!,
            definition, [], addAsMember: false);

        var runtime = generator.RuntimeSymbolResolver.GetMethodInfo(method);

        Assert.Equal(closed, runtime.DeclaringType);
        Assert.True(Assert.IsType<bool>(runtime.Invoke(new Dictionary<string, int[]> { ["key"] = [42] }, ["key"])));
    }

    [Fact]
    public void ImportedMethodResolvesOverloadedGenericOwnerAndByRefArgument()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var definition = compilation.GetTypeByMetadataName("System.Collections.Generic.Dictionary`2")!;
        var closed = typeof(Dictionary<string, int>);
        var remove = closed.GetMethod("Remove", [typeof(string), typeof(int).MakeByRefType()])!;
        var method = new PEMethodSymbol(compilation.ReflectionTypeLoader, remove, definition, [], addAsMember: false);

        var runtime = generator.RuntimeSymbolResolver.GetMethodInfo(method);
        var values = new Dictionary<string, int> { ["key"] = 42 };
        object?[] arguments = ["key", null];

        Assert.True(Assert.IsType<bool>(runtime.Invoke(values, arguments)));
        Assert.Equal(42, arguments[1]);
        Assert.Empty(values);
    }

    [Fact]
    public void MemberSignaturesUseSlotPositionAndOwnerInsteadOfParameterNames()
    {
        var generator = CreateGenerator();
        var owner = generator.Compilation.GetTypeByMetadataName("System.Array")!;
        var slot = Assert.Single(Assert.Single(owner.GetMembers("Empty").OfType<MethodSymbol>()).TypeParameters);
        var renamed = Assert.Single(typeof(Right).GetMethod(nameof(Right.Identity))!.GetGenericArguments());

        Assert.NotEqual(slot.Name, renamed.Name);
        Assert.True(RuntimeMemberSignature.TypesEquivalent(renamed, slot, generator));
        Assert.True(RuntimeMemberSignature.TypesEquivalent(Type.MakeGenericMethodParameter(0), slot, generator));
        Assert.False(RuntimeMemberSignature.TypesEquivalent(Type.MakeGenericMethodParameter(1), slot, generator));
        Assert.False(RuntimeMemberSignature.TypesEquivalent(typeof(List<>).GetGenericArguments()[0], slot, generator));
    }

    [Fact]
    public void MemberSignaturesRejectUnrelatedOpenDefinitionsWithoutConstructingThem()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var list = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!.Construct(text);

        Assert.True(RuntimeMemberSignature.TypesEquivalent(typeof(List<>), list, generator));
        Assert.False(RuntimeMemberSignature.TypesEquivalent(typeof(Dictionary<,>), list, generator));
        Assert.False(RuntimeMemberSignature.TypesEquivalent(typeof(Nullable<>), list, generator));
        Assert.False(RuntimeMemberSignature.TypesEquivalent(typeof(List<int>), list, generator));
    }

    [Fact]
    public void MemberSignaturesCheckTupleElementsAcrossRestBoundary()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var number = compilation.GetSpecialType(SpecialType.System_Int32);
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var tuple = compilation.CreateTupleTypeSymbol(Enumerable.Range(0, 9)
            .Select(i => (name: (string?)null, type: (TypeSymbol)(i == 7 ? text : number))));

        Assert.True(RuntimeMemberSignature.TypesEquivalent(typeof((int, int, int, int, int, int, int, string, int)), tuple, generator));
        Assert.False(RuntimeMemberSignature.TypesEquivalent(typeof((int, int, int, int, int, int, int, int, string)), tuple, generator));
        Assert.False(RuntimeMemberSignature.TypesEquivalent(typeof((int, int, int, int, int, int, int, string)), tuple, generator));
        Assert.False(RuntimeMemberSignature.TypesEquivalent(typeof(ValueTuple<int, int, int, int, int, int, int, int>), tuple, generator));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ConstructedMethodSelectsDefinitionBeforeApplyingConstraints(bool array)
    {
        var compilation = Compilation.Create("OverloadedMethod", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(MetadataReference.CreateFromFile(typeof(object).Assembly.Location),
                MetadataReference.CreateFromFile(typeof(ConstructedOverloads).Assembly.Location));
        var owner = compilation.GetTypeByMetadataName(typeof(ConstructedOverloads).FullName!)!;
        var definition = Assert.Single(owner.GetMembers(nameof(ConstructedOverloads.Select)).OfType<MethodSymbol>(),
            method => (method.Parameters[0].Type is ArrayTypeSymbol) == array);
        var argument = compilation.GetSpecialType(array ? SpecialType.System_Int32 : SpecialType.System_String);
        var construction = new ConstructedMethodSymbol(definition, [argument]);

        var method = ConstructedMethodCodeGenResolver.GetMethodInfo(construction, new CodeGenerator(compilation));

        Assert.Equal(array ? typeof(int[]) : typeof(string), Assert.Single(method.GetParameters()).ParameterType);
        Assert.Equal(array ? "array" : "scalar", method.Invoke(null, [array ? new[] { 1 } : "text"]));
    }

    [Fact]
    public void ConstructedMethodInvokesImportedByRefOverload()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var owner = compilation.GetTypeByMetadataName("System.Array")!;
        var definition = Assert.Single(owner.GetMembers("Resize").OfType<MethodSymbol>());
        var construction = new ConstructedMethodSymbol(definition, [compilation.GetSpecialType(SpecialType.System_Int32)]);

        var method = ConstructedMethodCodeGenResolver.GetMethodInfo(construction, generator);
        object?[] values = [new[] { 42 }, 3];
        method.Invoke(null, values);

        Assert.Equal(new[] { 42, 0, 0 }, Assert.IsType<int[]>(values[0]));
    }

    [Fact]
    public void ConstructedMethodProjectsRepeatedSlotsAndArrayShapes()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var definition = Assert.Single(compilation.GetTypeByMetadataName("System.Array")!
            .GetMembers("Empty").OfType<MethodSymbol>());
        var parameter = Assert.Single(definition.TypeParameters);
        var ranked = compilation.GetType(typeof(int).MakeArrayType(1))!;
        var construction = new ConstructedMethodSymbol(definition, [ranked]);
        var tuple = compilation.CreateTupleTypeSymbol([(null, parameter), (null, compilation.CreateArrayTypeSymbol(parameter))]);

        var runtime = ConstructedMethodProjection.Project(construction, tuple, generator);

        var argument = typeof(int).MakeArrayType(1);
        Assert.Equal(typeof(ValueTuple<,>).MakeGenericType(argument, argument.MakeArrayType()), runtime);
        Assert.Equal(argument, Assert.Single(ConstructedMethodProjection.Arguments(construction, generator)));
    }

    [Fact]
    public void ConstructedMethodProjectsNullableValuesAndAnnotatedReferences()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var number = new NullableTypeSymbol(compilation.GetSpecialType(SpecialType.System_Int32), null, null, null, [],
            NullableAbiProjection.NullableValueType);
        var text = new NullableTypeSymbol(compilation.GetSpecialType(SpecialType.System_String), null, null, null, [],
            NullableAbiProjection.AnnotatedUnderlyingType);
        var pair = compilation.GetTypeByMetadataName("System.Collections.Generic.KeyValuePair`2")!.Construct(number, text);

        Assert.Equal(typeof(KeyValuePair<int?, string>), ConstructedMethodProjection.Project(null, pair, generator));
    }

    [Fact]
    public void ConstructedMethodArgumentsResolveCallerSlotsPerEmission()
    {
        var first = CreateGenerator();
        var compilation = first.Compilation;
        var second = new CodeGenerator(compilation);
        var method = Assert.Single(compilation.GetTypeByMetadataName("System.Array")!
            .GetMembers("Empty").OfType<MethodSymbol>());
        var slot = Assert.Single(compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!.TypeParameters);
        var construction = new ConstructedMethodSymbol(method, [compilation.CreateArrayTypeSymbol(slot)]);
        first.CacheRuntimeTypeParameter(slot, typeof(string));
        second.CacheRuntimeTypeParameter(slot, typeof(int));

        Assert.Equal(typeof(string[]), Assert.Single(ConstructedMethodProjection.Arguments(construction, first)));
        Assert.Equal(typeof(int[]), Assert.Single(ConstructedMethodProjection.Arguments(construction, second)));
        Assert.Equal(typeof(string[]), Assert.Single(ConstructedMethodProjection.Arguments(construction, first)));
    }

    [Fact]
    public void ImportedFieldResolvesToItsDeclaredRuntimeType()
    {
        var generator = CreateGenerator();
        var text = generator.Compilation.GetTypeByMetadataName("System.String")!;
        var symbol = Assert.Single(text.GetMembers("Empty").OfType<FieldSymbol>());

        var field = generator.RuntimeSymbolResolver.GetFieldInfo(symbol);

        Assert.Equal(typeof(string), field.DeclaringType);
        Assert.Equal(typeof(string), field.FieldType);
        Assert.True(field.IsStatic);
        Assert.Same(string.Empty, field.GetValue(null));
    }

    [Fact]
    public void ConstructedFieldUsesTheClosedOwnerAndFieldType()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var definition = compilation.GetTypeByMetadataName("System.ValueTuple`2")!;
        var pair = definition.Construct(compilation.GetSpecialType(SpecialType.System_Int32),
            compilation.GetSpecialType(SpecialType.System_String));
        var symbol = Assert.Single(pair.GetMembers("Item2").OfType<FieldSymbol>());

        var field = generator.RuntimeSymbolResolver.GetFieldInfo(symbol);

        Assert.Equal(typeof((int, string)), field.DeclaringType);
        Assert.Equal(typeof(string), field.FieldType);
        Assert.False(field.IsStatic);
        Assert.Equal("two", field.GetValue((1, "two")));
    }

    [Fact]
    public void ConstructedTypeUsesArgumentOrderAndTheCurrentEmission()
    {
        var first = CreateGenerator();
        var second = new CodeGenerator(first.Compilation);
        var pair = first.Compilation.GetTypeByMetadataName("System.ValueTuple`2")!;
        var parameters = pair.TypeParameters;
        var reversed = Assert.IsType<ConstructedNamedTypeSymbol>(pair.Construct(parameters[1], parameters[0]));
        first.CacheRuntimeTypeParameter(parameters[0], typeof(int));
        first.CacheRuntimeTypeParameter(parameters[1], typeof(string));
        second.CacheRuntimeTypeParameter(parameters[0], typeof(bool));
        second.CacheRuntimeTypeParameter(parameters[1], typeof(byte));

        Assert.Equal(typeof((string, int)), ConstructedTypeCodeGenResolver.GetTypeInfo(reversed, first).AsType());
        Assert.Equal(typeof((byte, bool)), ConstructedTypeCodeGenResolver.GetTypeInfo(reversed, second).AsType());
        Assert.Equal(typeof((string, int)), ConstructedTypeCodeGenResolver.GetTypeInfo(reversed, first).AsType());
    }

    [Fact]
    public void ImportedConstructorAndMethodUseTheSameClosedOwner()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var definition = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var list = Assert.IsType<ConstructedNamedTypeSymbol>(definition.Construct(text));
        var capacity = Assert.Single(list.InstanceConstructors.Where(ctor =>
            ctor.Parameters.Length == 1 && ctor.Parameters[0].Type.SpecialType == SpecialType.System_Int32));
        var add = Assert.Single(list.GetMembers("Add").OfType<MethodSymbol>().Where(method =>
            method.DeclaredAccessibility == Accessibility.Public && method.Parameters.Length == 1 &&
            method.Parameters[0].Type.SpecialType == SpecialType.System_String));

        var constructor = generator.RuntimeSymbolResolver.GetConstructorInfo(capacity);
        var method = generator.RuntimeSymbolResolver.GetMethodInfo(add);

        Assert.Equal(typeof(List<string>), constructor.DeclaringType);
        Assert.Equal(constructor.DeclaringType, method.DeclaringType);
        Assert.Equal(typeof(string), Assert.Single(method.GetParameters()).ParameterType);
        var values = Assert.IsType<List<string>>(constructor.Invoke([3]));
        Assert.Equal(3, values.Capacity);
        method.Invoke(values, ["first"]);
        Assert.Equal("first", Assert.Single(values));
    }

    [Fact]
    public void ResolverGuardsIdentifyInvalidInputs()
    {
        Assert.Throws<ArgumentNullException>("codeGen", () => new RuntimeTypeMap(null!));
        Assert.Throws<ArgumentNullException>("codeGenerator", () => new RuntimeSymbolResolver(null!));
        var generator = CreateGenerator();
        Assert.Throws<ArgumentNullException>("symbol", () =>
            generator.RuntimeTypeMap.TryResolveTypeParameter(null!, RuntimeTypeUsage.Signature, out _));
        Assert.Throws<ArgumentNullException>("fieldSymbol", () => generator.RuntimeSymbolResolver.GetFieldInfo(null!));
    }

    [Fact]
    public void MetadataSignaturesPreserveArrayShapeInsideGenericArguments()
    {
        var vector = typeof(int[]);
        var ranked = typeof(int).MakeArrayType(1);
        Assert.False(RuntimeMethodSignature.MatchesType(vector, ranked));
        Assert.False(RuntimeMethodSignature.MatchesType(typeof(List<int[]>), typeof(List<>).MakeGenericType(ranked)));
        Assert.False(RuntimeMethodSignature.MatchesType(ranked, typeof(int[,])));
        Assert.True(RuntimeMethodSignature.MatchesType(ranked, typeof(int).MakeArrayType(1)));
    }

    [Fact]
    public void MetadataSignaturesDistinguishNestedOwners()
    {
        Assert.False(RuntimeMethodSignature.MatchesType(typeof(Left.Item), typeof(Right.Item)));
        Assert.False(RuntimeMethodSignature.MatchesType(typeof(Left.Box<int>), typeof(Right.Box<int>)));
        var left = typeof(Left).GetMethod(nameof(Left.Select))!;
        var right = typeof(Right).GetMethod(nameof(Right.Select))!;
        Assert.False(RuntimeMethodSignature.Matches(left, right));
    }

    [Fact]
    public void MetadataSignaturesCompareGenericSlotsByPositionAndKind()
    {
        var first = typeof(Left).GetMethod(nameof(Left.Identity))!;
        var second = typeof(Right).GetMethod(nameof(Right.Identity))!;
        var slot = Assert.Single(first.GetGenericArguments());
        Assert.True(RuntimeMethodSignature.Matches(first, second));
        Assert.True(RuntimeMethodSignature.MatchesType(slot, Type.MakeGenericMethodParameter(0)));
        Assert.False(RuntimeMethodSignature.MatchesType(slot, Type.MakeGenericMethodParameter(1)));
        Assert.False(RuntimeMethodSignature.MatchesType(slot, typeof(List<>).GetGenericArguments()[0]));
        Assert.False(RuntimeMethodSignature.MatchesType(slot.MakeByRefType(), slot.MakePointerType()));
    }

    [Fact]
    public void MetadataSignaturesMatchArrayAndParameterSymbols()
    {
        var compilation = CreateGenerator().Compilation;
        var definition = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var parameter = definition.TypeParameters[0];
        var array = compilation.CreateArrayTypeSymbol(parameter, 1);
        var slot = typeof(List<>).GetGenericArguments()[0];
        Assert.True(RuntimeMethodSignature.MatchesSymbol(slot.MakeArrayType(), array));
        Assert.False(RuntimeMethodSignature.MatchesSymbol(slot.MakeArrayType(1), array));
        Assert.False(RuntimeMethodSignature.MatchesSymbol(Type.MakeGenericMethodParameter(0), parameter));
    }

    [Fact]
    public void RuntimeSubstitutionPreservesArrayShapeAndIndirection()
    {
        var slot = typeof(Left).GetMethod(nameof(Left.Identity))!.GetGenericArguments()[0];
        Type[] arguments = [typeof(int)];
        Assert.Equal(typeof(int[]), RuntimeTypeSubstitution.Apply(slot.MakeArrayType(), arguments, null));
        Assert.Equal(typeof(int).MakeArrayType(1), RuntimeTypeSubstitution.Apply(slot.MakeArrayType(1), arguments, null));
        Assert.Equal(typeof(int[,]).MakeByRefType(),
            RuntimeTypeSubstitution.Apply(slot.MakeArrayType(2).MakeByRefType(), arguments, null));
        Assert.Equal(typeof(int).MakePointerType(), RuntimeTypeSubstitution.Apply(slot.MakePointerType(), arguments, null));
    }

    [Fact]
    public void SignaturePlaceholdersResolveWithoutReadingDeclaringMethod()
    {
        var slot = Type.MakeGenericMethodParameter(0);
        Assert.Equal(typeof(string), RuntimeTypeSubstitution.Apply(slot, [typeof(string)], null));
        Assert.Same(slot, RuntimeTypeSubstitution.Apply(slot, [], null));
        Assert.Same(slot, RuntimeTypeSubstitution.ApplyStateMachine(slot, [null]));
    }

    [Fact]
    public void OwnerArgumentsAreSubstitutedSimultaneously()
    {
        var pair = typeof(ValueTuple<,>);
        var slots = pair.GetGenericArguments();
        Type[] reversed = [slots[1], slots[0]];
        Assert.Equal(pair.MakeGenericType(reversed), RuntimeTypeSubstitution.Apply(pair, [], reversed));
        Assert.Same(pair, RuntimeTypeSubstitution.Apply(pair, [], slots));
        var methodSlot = typeof(Left).GetMethod(nameof(Left.Identity))!.GetGenericArguments()[0];
        Assert.Equal(typeof((int[], string)), RuntimeTypeSubstitution.Apply(pair, [typeof(int)],
            [methodSlot.MakeArrayType(), typeof(string)]));
    }

    [Fact]
    public void DotNet_StateMachineSubstitutionKeepsUnrelatedOwnersDistinct()
    {
        var compilation = CreateGenerator().Compilation;
        var list = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var dictionary = compilation.GetTypeByMetadataName("System.Collections.Generic.Dictionary`2")!;
        var key = dictionary.TypeParameters[0];
        var value = dictionary.TypeParameters[1];
        var unrelated = Assert.Single(list.TypeParameters);
        var map = System.Collections.Immutable.ImmutableDictionary<TypeParameterSymbol, TypeParameterSymbol>.Empty.Add(key, value);

        Assert.Same(value, StateMachineTypeSubstitution.Apply(key, compilation, map));
        Assert.Same(unrelated, StateMachineTypeSubstitution.Apply(unrelated, compilation, map));
    }

    [Theory]
    [InlineData(false, 1, null)]
    [InlineData(true, 1, 5)]
    [InlineData(false, 2, null)]
    public void DotNet_AsyncSubstitutionPreservesArrayShape(bool vector, int rank, int? length)
    {
        var compilation = CreateGenerator().Compilation;
        var owner = compilation.GetTypeByMetadataName("System.Array")!;
        var source = new SourceMethodSymbol("Source", compilation.GetSpecialType(SpecialType.System_Void),
            [], owner, owner, owner.ContainingNamespace, [], [], isStatic: true, isAsync: true);
        var parameter = new SourceTypeParameterSymbol("T", source, null, null, [], [], 0,
            TypeParameterConstraintKind.None, [], VarianceKind.None);
        source.SetTypeParameters([parameter]);
        var machine = new SynthesizedAsyncStateMachineTypeSymbol(compilation, source, "State");
        var array = new ArrayTypeSymbolImplementation(owner, parameter, null, null, owner.ContainingNamespace,
            [], rank, length, vector);
        var mapped = Assert.IsAssignableFrom<ArrayTypeSymbol>(machine.SubstituteAsyncMethodTypeParameters(array));
        Assert.Same(Assert.Single(machine.TypeParameters), mapped.ElementType);
        AssertShape(mapped);
        var restored = Assert.IsAssignableFrom<ArrayTypeSymbol>(machine.SubstituteStateMachineTypeParameters(mapped));
        Assert.Same(parameter, restored.ElementType);
        AssertShape(restored);

        var body = Assert.IsAssignableFrom<ArrayTypeSymbol>(StateMachineEmission.MapBodyType(array, machine, compilation));
        Assert.Same(mapped.ElementType, body.ElementType);
        AssertShape(body);
        var argument = compilation.GetSpecialType(SpecialType.System_Int32);
        var closed = Assert.IsAssignableFrom<NamedTypeSymbol>(machine.Construct(argument));
        var list = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var nested = list.Construct(array);
        var projected = Assert.IsAssignableFrom<NamedTypeSymbol>(StateMachineEmission.MapBodyType(nested, closed, compilation));
        var item = Assert.IsAssignableFrom<ArrayTypeSymbol>(Assert.Single(projected.TypeArguments));
        AssertShape(item);
        Assert.Same(argument, item.ElementType);
        Assert.Same(projected, StateMachineEmission.MapBodyType(projected, closed, compilation));

        void AssertShape(ArrayTypeSymbol result)
        {
            Assert.Equal(vector, result.IsSZArray);
            Assert.Equal(rank, result.Rank);
            Assert.Equal(length, result.FixedLength);
        }
    }

    [Fact]
    public void StateMachineSubstitutionLeavesUnmappedSlotsIntact()
    {
        var pair = typeof(ValueTuple<,>);
        var slots = pair.GetGenericArguments();
        var open = pair.MakeGenericType(slots[0], slots[1].MakeArrayType(1));
        Assert.Same(open, RuntimeTypeSubstitution.ApplyStateMachine(open, [null, null]));
        var expected = pair.MakeGenericType(slots[0], typeof(bool).MakeArrayType(1));
        Assert.Equal(expected, RuntimeTypeSubstitution.ApplyStateMachine(open, [null, typeof(bool)]));
    }

    [Fact]
    public void ImportedRankOneArrayRetainsNonVectorShape()
    {
        var generator = CreateGenerator();
        var integer = generator.Compilation.GetSpecialType(SpecialType.System_Int32);
        var module = Assert.IsType<PEModuleSymbol>(integer.ContainingModule);
        var assembly = Assert.IsType<PEAssemblySymbol>(module.ContainingAssembly);
        var element = assembly.GetAssemblyInfo().GetType("System.Int32")!;
        var array = Assert.IsType<PEArrayTypeSymbol>(module.GetType(element.MakeArrayType(1)));
        var runtime = generator.RuntimeSymbolResolver.GetType(array);
        Assert.Equal(1, runtime.GetArrayRank());
        Assert.False(runtime.IsSZArray);
        Assert.True(RuntimeMethodSignature.MatchesSymbol(runtime, array));
    }

    [Fact]
    public void ReflectionImportDistinguishesRankOneArrayShapes()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var vector = Assert.IsAssignableFrom<ArrayTypeSymbol>(compilation.GetType(typeof(int[])));
        var ranked = Assert.IsAssignableFrom<ArrayTypeSymbol>(compilation.GetType(typeof(int).MakeArrayType(1)));

        Assert.True(vector.IsSZArray);
        Assert.False(ranked.IsSZArray);
        Assert.Equal(1, ranked.Rank);
        Assert.Equal("int[*]", ranked.ToDisplayString());
        Assert.False(SymbolEqualityComparer.Default.Equals(vector, ranked));
        Assert.False(vector.MetadataIdentityEquals(ranked));
        Assert.False(compilation.ClassifyConversion(vector, ranked).Exists);
        Assert.False(compilation.ClassifyConversion(ranked, vector).Exists);
        Assert.DoesNotContain(ranked.Interfaces, type => type.Name == "IList" && type.Arity == 1);
        Assert.Equal(typeof(int).MakeArrayType(1), generator.RuntimeSymbolResolver.GetType(ranked));
    }

    [Fact]
    public void ReflectionImportRetainsNestedArrayShapeAndModuleIdentity()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var shape = typeof(int).MakeArrayType(1);
        var nested = Assert.IsAssignableFrom<ArrayTypeSymbol>(compilation.GetType(shape.MakeArrayType()));
        Assert.True(nested.IsSZArray);
        var inner = Assert.IsAssignableFrom<ArrayTypeSymbol>(nested.ElementType);
        Assert.False(inner.IsSZArray);
        Assert.Equal("int[*][]", nested.ToDisplayString());
        Assert.Equal(shape.MakeArrayType(), generator.RuntimeSymbolResolver.GetType(nested));

        var module = Assert.IsType<PEModuleSymbol>(inner.ElementType.ContainingModule);
        var assembly = Assert.IsType<PEAssemblySymbol>(module.ContainingAssembly);
        var element = assembly.GetAssemblyInfo().GetType("System.Int32")!;
        var imported = Assert.IsType<PEArrayTypeSymbol>(module.GetType(element.MakeArrayType(1)));
        Assert.True(SymbolEqualityComparer.Default.Equals(imported, inner));
        Assert.Equal(SymbolEqualityComparer.Default.GetHashCode(imported), SymbolEqualityComparer.Default.GetHashCode(inner));
    }

    [Fact]
    public void NullableElementImportPreservesMultidimensionalArray()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        _ = compilation.GetSpecialType(SpecialType.System_String);
        var parameter = Assert.Single(typeof(Left).GetMethod(nameof(Left.Matrix))!.GetParameters());
        var array = Assert.IsAssignableFrom<ArrayTypeSymbol>(compilation.ReflectionTypeLoader.ResolveType(parameter));

        Assert.Equal(2, array.Rank);
        Assert.False(array.IsSZArray);
        Assert.IsAssignableFrom<NullableTypeSymbol>(array.ElementType);
        Assert.Equal(typeof(string[,]), generator.RuntimeSymbolResolver.GetType(array));
    }

    private static class Left
    {
        public sealed class Item;
        public sealed class Box<T>;
        public static int Matrix(string?[,] values) => values.Length;
        public static T Identity<T>(ref T value) => value;
        public static Box<T> Select<T>(Item item) => new();
    }

    private static class Right
    {
        public sealed class Item;
        public sealed class Box<T>;
        public static U Identity<U>(ref U value) => value;
        public static Box<U> Select<U>(Item item) => new();
    }

    private static CodeGenerator CreateGenerator()
    {
        var compilation = Compilation.Create("RuntimeResolverContracts",
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(MetadataReference.CreateFromFile(typeof(object).Assembly.Location));
        return new CodeGenerator(compilation);
    }
}

public static class ConstructedOverloads
{
    public static string Select<T>(T[] values) where T : struct => "array";

    public static string Select<T>(T value) where T : class => "scalar";
}

public sealed class BoxedArgumentsAttribute(object value) : Attribute
{
    public object Value { get; } = value;
    public object? Day { get; set; }
    public object? Numbers;
}

public sealed class UnionCaseProbeAttribute : Attribute
{
    public UnionCaseProbeAttribute(string metadataName, string name, int ordinal) { }
}
