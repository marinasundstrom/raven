using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.PortableExecutable;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public class NullableAttributeEmissionTests
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void GenericBase_PreservesNullableOverrideContractAcrossAssemblies()
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var library = Compilation.Create("Visitors", [SyntaxTree.ParseText("""
            open class Visitor<T> {
                virtual func Visit() -> T { throw System.Exception() }
            }
            open class Rewriter : Visitor<string?> { }
            """)], options).AddReferences(TestMetadataReferences.Default);
        using var stream = new MemoryStream();
        var result = library.Emit(stream);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        Assert.True(library.GetTypeByMetadataName("Rewriter")!.BaseType!.TypeArguments.Single().IsNullable);

        var consumer = Compilation.Create("Consumer", [SyntaxTree.ParseText("""
            class Concrete : Rewriter {
                override func Visit() -> string? => null
            }
            """)], options).AddReferences([.. TestMetadataReferences.Default, MetadataReference.CreateFromImage(stream.ToArray())]);
        Assert.True(consumer.GetTypeByMetadataName("Rewriter")!.BaseType!.TypeArguments.Single().IsNullable);
        Assert.Empty(consumer.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
    }

    [Fact]
    public void GeneratedRecordEquals_NullGuardsIgnoreCustomOperators()
    {
        var compilation = Compilation.Create("RecordNullGuard", [SyntaxTree.ParseText("""
            record class Key(Number: int) {
                static func ==(left: Key?, right: Key?) -> bool => true
                static func !=(left: Key?, right: Key?) -> bool => false
            }
            """)], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(new MemoryStream(stream.ToArray()), TestMetadataReferences.Default);
        var key = loaded.Assembly.GetType("Key", true)!;
        var first = Activator.CreateInstance(key, [42]);
        var equals = key.GetMethod("Equals", [key])!;
        Assert.Equal(false, equals.Invoke(first, [null]));
        Assert.Equal(false, equals.Invoke(first, [Activator.CreateInstance(key, [7])]));
        Assert.Equal(true, equals.Invoke(first, [Activator.CreateInstance(key, [42])]));
    }

    [Fact]
    public void RecordOperators_PreserveNullableReferenceValueEquality()
    {
        var source = """
            record class Key(Number: int)
            class Comparisons {
                static func Equal(left: Key?, right: Key?) -> bool => left == right
                static func Different(left: Key?, right: Key?) -> bool => left != right
                static func IsAbsent(value: Key?) -> bool => value == null
                static func IsPresent(value: Key?) -> bool => null != value
            }
            """;
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("RecordOperatorNullability", [SyntaxTree.ParseText(source)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(references);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(new MemoryStream(stream.ToArray()), references);
        var key = loaded.Assembly.GetType("Key", true)!;
        var first = Activator.CreateInstance(key, [42]);
        var same = Activator.CreateInstance(key, [42]);
        var different = Activator.CreateInstance(key, [7]);
        var comparisons = loaded.Assembly.GetType("Comparisons")!;
        var equal = comparisons.GetMethod("Equal")!;
        var unequal = comparisons.GetMethod("Different")!;
        foreach (var (left, right, expected) in new (object?, object?, bool)[] {
            (first, same, true), (first, different, false), (first, first, true),
            (first, null, false), (null, first, false), (null, null, true)
        })
        {
            Assert.Equal(expected, equal.Invoke(null, [left, right]));
            Assert.Equal(!expected, unequal.Invoke(null, [left, right]));
        }
        Assert.Equal(true, comparisons.GetMethod("IsAbsent")!.Invoke(null, [null]));
        Assert.Equal(false, comparisons.GetMethod("IsAbsent")!.Invoke(null, [first]));
        Assert.Equal(false, comparisons.GetMethod("IsPresent")!.Invoke(null, [null]));
        Assert.Equal(true, comparisons.GetMethod("IsPresent")!.Invoke(null, [first]));
        foreach (var name in new[] { "op_Equality", "op_Inequality" })
            Assert.All(key.GetMethod(name)!.GetParameters(), parameter =>
                Assert.Equal(NullabilityState.Nullable, new NullabilityInfoContext().Create(parameter).ReadState));
        var consumer = Compilation.Create("consumer", [SyntaxTree.ParseText(string.Empty)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences([.. references, MetadataReference.CreateFromImage(stream.ToArray())]);
        var imported = consumer.GetTypeByMetadataName("Key")!;
        foreach (var name in new[] { "op_Equality", "op_Inequality" })
            Assert.All(Assert.Single(imported.GetMembers(name).OfType<MethodSymbol>()).Parameters,
                parameter => Assert.True(parameter.Type.IsNullable));
    }

    [Theory]
    [InlineData(typeof(int), 42, 7)]
    [InlineData(typeof(string), "value", "other")]
    public void GenericRecordTypedEquals_AcceptsNullAfterConstruction(Type argumentType, object value, object otherValue)
    {
        var compilation = Compilation.Create("GenericRecordEqualityNullability",
                [SyntaxTree.ParseText("record class Box<T>(Value: T)")],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(new MemoryStream(stream.ToArray()), TestMetadataReferences.Default);
        var type = loaded.Assembly.GetType("Box`1", true)!.MakeGenericType(argumentType);
        var equals = type.GetMethod("Equals", [type])!;
        Assert.Equal(NullabilityState.Nullable,
            new NullabilityInfoContext().Create(equals.GetParameters()[0]).ReadState);
        var first = Activator.CreateInstance(type, [value]);
        Assert.Equal(false, equals.Invoke(first, [null]));
        Assert.Equal(true, equals.Invoke(first, [Activator.CreateInstance(type, [value])]));
        Assert.Equal(false, equals.Invoke(first, [Activator.CreateInstance(type, [otherValue])]));
        var objectEquals = type.GetMethod("Equals", [typeof(object)])!;
        Assert.Equal(false, objectEquals.Invoke(first, [null]));
        Assert.Equal(true, objectEquals.Invoke(first, [Activator.CreateInstance(type, [value])]));
        Assert.Equal(false, objectEquals.Invoke(first, [Activator.CreateInstance(type, [otherValue])]));
    }

    [Fact]
    public void RecordTypedEquals_EmitsNullableReferenceAndAcceptsNull()
    {
        var source = """
            record class Key(Number: int)
            class Comparisons {
                static func Equal(key: Key, other: Key?) -> bool => key.Equals(other)
                static func Absent(key: Key) -> bool => key.Equals(null)
            }
            """;
        var references = TestMetadataReferences.Default;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("TypedRecordEqualityNullability", [tree],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(references);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        foreach (var invocation in tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>())
        {
            var selected = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(invocation).Symbol);
            Assert.True(selected.Parameters[0].Type.IsNullable);
            Assert.Equal("Key", selected.Parameters[0].Type.GetNonNullableType().Name);
        }
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(new MemoryStream(stream.ToArray()), references);
        var keyType = loaded.Assembly.GetType("Key", throwOnError: true)!;
        var equals = keyType.GetMethod("Equals", [keyType])!;
        Assert.Equal(NullabilityState.Nullable,
            new NullabilityInfoContext().Create(Assert.Single(equals.GetParameters())).ReadState);
        var first = Activator.CreateInstance(keyType, [42]);
        var same = Activator.CreateInstance(keyType, [42]);
        var different = Activator.CreateInstance(keyType, [7]);
        var comparisons = loaded.Assembly.GetType("Comparisons")!;
        var compare = comparisons.GetMethod("Equal")!;
        Assert.Equal(true, compare.Invoke(null, [first, same]));
        Assert.Equal(false, compare.Invoke(null, [first, different]));
        Assert.Equal(false, compare.Invoke(null, [first, null]));
        Assert.Equal(false, comparisons.GetMethod("Absent")!.Invoke(null, [first]));
        var contract = typeof(IEquatable<>).MakeGenericType(keyType);
        Assert.Equal(false, contract.GetMethod("Equals")!.Invoke(first, [null]));

        var consumer = Compilation.Create("consumer", [SyntaxTree.ParseText(string.Empty)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences([.. references, MetadataReference.CreateFromImage(stream.ToArray())]);
        var imported = consumer.GetTypeByMetadataName("Key")!;
        var importedEquals = imported.GetMembers("Equals").OfType<MethodSymbol>()
            .Single(m => m.Parameters.Length == 1 && m.Parameters[0].Type.GetNonNullableType().Name == "Key");
        Assert.True(importedEquals.Parameters[0].Type.IsNullable);
    }

    [Fact]
    public void RecordObjectEquals_PreservesNullableContractAndBehavior()
    {
        var source = """
            record class Key(Number: int)
            class Comparisons {
                static func Equal(key: Key, other: object?) -> bool => key.Equals(other)
            }
            """;
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("RecordEqualityNullability", [SyntaxTree.ParseText(source)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(references);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(new MemoryStream(stream.ToArray()), references);
        var keyType = loaded.Assembly.GetType("Key", throwOnError: true)!;
        var equals = keyType.GetMethod("Equals", [typeof(object)])!;
        Assert.Equal(NullabilityState.Nullable,
            new NullabilityInfoContext().Create(Assert.Single(equals.GetParameters())).ReadState);
        var first = Activator.CreateInstance(keyType, [42]);
        var same = Activator.CreateInstance(keyType, [42]);
        var different = Activator.CreateInstance(keyType, [7]);
        var compare = loaded.Assembly.GetType("Comparisons")!.GetMethod("Equal")!;
        Assert.Equal(true, compare.Invoke(null, [first, same]));
        Assert.Equal(false, compare.Invoke(null, [first, different]));
        Assert.Equal(false, compare.Invoke(null, [first, null]));
        Assert.Equal(false, compare.Invoke(null, [first, new object()]));

        var consumer = Compilation.Create("consumer", [SyntaxTree.ParseText(string.Empty)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences([.. references, MetadataReference.CreateFromImage(stream.ToArray())]);
        var importedEquals = consumer.GetTypeByMetadataName("Key")!.GetMembers("Equals")
            .OfType<MethodSymbol>().Single(m => m.Parameters.Length == 1 &&
                m.Parameters[0].Type.GetNonNullableType().SpecialType == SpecialType.System_Object);
        Assert.True(importedEquals.Parameters[0].Type.IsNullable);
    }

    [Fact]
    public void NullableReferenceTypes_EmitNullableAttribute()
    {
        var source = """
class C {
    func M(x: string?) -> string? { return null }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success);

        using var peReader = new PEReader(ImmutableArray.Create(peStream.ToArray()));
        var md = peReader.GetMetadataReader();
        var typeDef = md.TypeDefinitions
            .Select(h => md.GetTypeDefinition(h))
            .Single(t => md.GetString(t.Name) == "C");
        var methodHandle = typeDef.GetMethods()
            .Single(h => md.GetString(md.GetMethodDefinition(h).Name) == "M");
        var methodDef = md.GetMethodDefinition(methodHandle);
        var parameters = methodDef.GetParameters().ToArray();
        var returnParam = parameters.Single(p => md.GetParameter(p).SequenceNumber == 0);
        var param = parameters.Single(p => md.GetParameter(p).SequenceNumber == 1);

        Assert.Contains(md.GetCustomAttributes(param), h => IsNullableAttribute(md, h));
        Assert.Contains(md.GetCustomAttributes(returnParam), h => IsNullableAttribute(md, h));
    }

    [Fact]
    public void NonNullableReferenceTypes_UseNonNullContextWithoutPositionAttributes()
    {
        var source = """
class C {
    func M(x: string) -> string { return x }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success);

        using var peReader = new PEReader(ImmutableArray.Create(peStream.ToArray()));
        var md = peReader.GetMetadataReader();
        var typeDef = md.TypeDefinitions
            .Select(h => md.GetTypeDefinition(h))
            .Single(t => md.GetString(t.Name) == "C");
        var methodHandle = typeDef.GetMethods()
            .Single(h => md.GetString(md.GetMethodDefinition(h).Name) == "M");
        var methodDef = md.GetMethodDefinition(methodHandle);
        var parameters = methodDef.GetParameters().ToArray();
        var returnParam = parameters.Single(p => md.GetParameter(p).SequenceNumber == 0);
        var param = parameters.Single(p => md.GetParameter(p).SequenceNumber == 1);

        Assert.DoesNotContain(md.GetCustomAttributes(param), h => IsNullableAttribute(md, h));
        Assert.DoesNotContain(md.GetCustomAttributes(returnParam), h => IsNullableAttribute(md, h));

        var image = peStream.ToArray();
        var references = TestMetadataReferences.Default;
        using (var loaded = TestAssemblyLoader.LoadFromStream(new MemoryStream(image), references))
        {
            var type = loaded.Assembly.GetType("C", throwOnError: true)!;
            var contextAttribute = Assert.Single(
                type.GetCustomAttributesData(),
                attribute => attribute.AttributeType.FullName ==
                    "System.Runtime.CompilerServices.NullableContextAttribute");
            Assert.Equal((byte)1, Assert.Single(contextAttribute.ConstructorArguments).Value);

            var contextAttributeType = contextAttribute.AttributeType;
            var flagField = contextAttributeType.GetField("Flag")!;
            Assert.False(contextAttributeType.IsPublic);
            Assert.True(contextAttributeType.IsSealed);
            Assert.True(flagField.IsPublic);
            Assert.True(flagField.IsInitOnly);
            var usage = contextAttributeType.GetCustomAttribute<AttributeUsageAttribute>()!;
            Assert.False(usage.Inherited);
            Assert.Equal(
                AttributeTargets.Class |
                AttributeTargets.Struct |
                AttributeTargets.Method |
                AttributeTargets.Interface |
                AttributeTargets.Delegate,
                usage.ValidOn);

            var method = type.GetMethod("M")!;
            var nullability = new NullabilityInfoContext();
            Assert.Equal(
                NullabilityState.NotNull,
                nullability.Create(Assert.Single(method.GetParameters())).ReadState);
            Assert.Equal(
                NullabilityState.NotNull,
                nullability.Create(method.ReturnParameter).ReadState);
        }

        var reference = MetadataReference.CreateFromImage(image);
        var consumer = Compilation.Create(
                "consumer",
                [SyntaxTree.ParseText(string.Empty)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences([.. references, reference]);
        var methodSymbol = Assert.Single(consumer.GetTypeByMetadataName("C")!.GetMembers("M").OfType<MethodSymbol>());
        Assert.False(Assert.Single(methodSymbol.Parameters).Type.IsNullable);
        Assert.False(methodSymbol.ReturnType.IsNullable);
    }

    [Fact]
    public void NestedNullableReferenceTypes_RoundTripThroughDotNetAndRavenMetadataConsumers()
    {
        var source = """
import System.Collections.Generic.*

class C {
    func M(values: List<string?>?) -> Dictionary<string, string?[]>? { return null }
    func R(ref values: List<string?>?) {}
    func V(value: KeyValuePair<string?, int>) {}
}
""";

        var tree = SyntaxTree.ParseText(source);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("nullable-nested", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(System.Environment.NewLine, result.Diagnostics));

        peStream.Position = 0;
        using (var loaded = TestAssemblyLoader.LoadFromStream(peStream, references))
        {
            var nullableAttributeType = loaded.Assembly.GetType(
                "System.Runtime.CompilerServices.NullableAttribute",
                throwOnError: true)!;
            var nullableFlagsField = nullableAttributeType.GetField("NullableFlags")!;
            Assert.False(nullableAttributeType.IsPublic);
            Assert.True(nullableAttributeType.IsSealed);
            Assert.True(nullableFlagsField.IsPublic);
            Assert.True(nullableFlagsField.IsInitOnly);

            var method = loaded.Assembly.GetType("C", throwOnError: true)!.GetMethod("M")!;
            var nullability = new NullabilityInfoContext();
            var parameterInfo = nullability.Create(Assert.Single(method.GetParameters()));
            var returnInfo = nullability.Create(method.ReturnParameter);

            Assert.Equal(NullabilityState.Nullable, parameterInfo.ReadState);
            Assert.Equal(NullabilityState.Nullable, Assert.Single(parameterInfo.GenericTypeArguments).ReadState);

            Assert.Equal(NullabilityState.Nullable, returnInfo.ReadState);
            Assert.Equal(NullabilityState.NotNull, returnInfo.GenericTypeArguments[0].ReadState);
            Assert.Equal(NullabilityState.NotNull, returnInfo.GenericTypeArguments[1].ReadState);
            Assert.Equal(NullabilityState.Nullable, returnInfo.GenericTypeArguments[1].ElementType!.ReadState);

            var byRefInfo = nullability.Create(Assert.Single(loaded.Assembly.GetType("C")!.GetMethod("R")!.GetParameters()));
            Assert.Equal(NullabilityState.Nullable, byRefInfo.ReadState);
            Assert.Equal(NullabilityState.Nullable, Assert.Single(byRefInfo.GenericTypeArguments).ReadState);

            var valueInfo = nullability.Create(Assert.Single(loaded.Assembly.GetType("C")!.GetMethod("V")!.GetParameters()));
            Assert.Equal(NullabilityState.NotNull, valueInfo.ReadState);
            Assert.Equal(NullabilityState.Nullable, valueInfo.GenericTypeArguments[0].ReadState);
            Assert.Equal(NullabilityState.NotNull, valueInfo.GenericTypeArguments[1].ReadState);
        }

        var reference = MetadataReference.CreateFromImage(peStream.ToArray());
        var consumer = Compilation.Create(
                "consumer",
                [SyntaxTree.ParseText(string.Empty)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences([.. references, reference]);
        var methodSymbol = Assert.Single(consumer.GetTypeByMetadataName("C")!.GetMembers("M").OfType<MethodSymbol>());

        var nullableParameter = Assert.IsType<NullableTypeSymbol>(Assert.Single(methodSymbol.Parameters).Type);
        var parameterType = Assert.IsAssignableFrom<NamedTypeSymbol>(nullableParameter.UnderlyingType);
        Assert.IsType<NullableTypeSymbol>(Assert.Single(parameterType.TypeArguments));

        var nullableReturn = Assert.IsType<NullableTypeSymbol>(methodSymbol.ReturnType);
        var returnType = Assert.IsAssignableFrom<NamedTypeSymbol>(nullableReturn.UnderlyingType);
        Assert.False(returnType.TypeArguments[0].IsNullable);
        var arrayType = Assert.IsAssignableFrom<ArrayTypeSymbol>(returnType.TypeArguments[1]);
        Assert.True(arrayType.ElementType.IsNullable);

        var byRefMethod = Assert.Single(consumer.GetTypeByMetadataName("C")!.GetMembers("R").OfType<MethodSymbol>());
        var byRefParameter = Assert.Single(byRefMethod.Parameters);
        Assert.Equal(RefKind.Ref, byRefParameter.RefKind);
        var nullableByRefType = Assert.IsType<NullableTypeSymbol>(byRefParameter.Type);
        var byRefType = Assert.IsAssignableFrom<NamedTypeSymbol>(nullableByRefType.UnderlyingType);
        Assert.IsType<NullableTypeSymbol>(Assert.Single(byRefType.TypeArguments));

        var valueMethod = Assert.Single(consumer.GetTypeByMetadataName("C")!.GetMembers("V").OfType<MethodSymbol>());
        var valueType = Assert.IsAssignableFrom<NamedTypeSymbol>(Assert.Single(valueMethod.Parameters).Type);
        Assert.IsType<NullableTypeSymbol>(valueType.TypeArguments[0]);
        Assert.False(valueType.TypeArguments[1].IsNullable);
    }

    [Fact]
    public void ConstrainedGenericNullableReference_RoundTripsAndSubstitutesThroughMetadata()
    {
        const string source = """
            class Box<T : class> {
                func Echo(value: T?) -> T? { value }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create(
                "nullable-generic",
                [tree],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(System.Environment.NewLine, result.Diagnostics));

        var image = peStream.ToArray();
        using (var loaded = TestAssemblyLoader.LoadFromStream(new MemoryStream(image), references))
        {
            var method = loaded.Assembly.GetType("Box`1", throwOnError: true)!.GetMethod("Echo")!;
            var nullability = new NullabilityInfoContext();

            Assert.Equal(
                NullabilityState.Nullable,
                nullability.Create(Assert.Single(method.GetParameters())).ReadState);
            Assert.Equal(
                NullabilityState.Nullable,
                nullability.Create(method.ReturnParameter).ReadState);
        }

        var consumer = Compilation.Create(
                "consumer",
                [SyntaxTree.ParseText(string.Empty)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences([.. references, MetadataReference.CreateFromImage(image)]);
        var box = Assert.IsAssignableFrom<NamedTypeSymbol>(consumer.GetTypeByMetadataName("Box`1"));
        var typeParameter = Assert.Single(box.TypeParameters);
        var methodSymbol = Assert.Single(box.GetMembers("Echo").OfType<MethodSymbol>());
        var parameterType = Assert.IsType<NullableTypeSymbol>(Assert.Single(methodSymbol.Parameters).Type);
        var returnType = Assert.IsType<NullableTypeSymbol>(methodSymbol.ReturnType);

        Assert.Equal(TypeParameterConstraintKind.ReferenceType, typeParameter.ConstraintKind);
        Assert.True(SymbolEqualityComparer.Default.Equals(typeParameter, parameterType.UnderlyingType));
        Assert.True(SymbolEqualityComparer.Default.Equals(typeParameter, returnType.UnderlyingType));

        var constructedBox = box.Construct([consumer.GetSpecialType(SpecialType.System_String)]);
        var constructedMethod = Assert.Single(constructedBox.GetMembers("Echo").OfType<MethodSymbol>());
        var constructedParameter = Assert.IsType<NullableTypeSymbol>(Assert.Single(constructedMethod.Parameters).Type);
        var constructedReturn = Assert.IsType<NullableTypeSymbol>(constructedMethod.ReturnType);

        Assert.Equal(SpecialType.System_String, constructedParameter.UnderlyingType.SpecialType);
        Assert.Equal(SpecialType.System_String, constructedReturn.UnderlyingType.SpecialType);
    }

    [Fact]
    public void ConstrainedGenericMethodNullableReference_RoundTripsAndSubstitutesThroughMetadata()
    {
        const string source = """
            class Converter {
                func Echo<T : class>(value: T?) -> T? { value }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create(
                "nullable-generic-method",
                [tree],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(System.Environment.NewLine, result.Diagnostics));

        var image = peStream.ToArray();
        using (var loaded = TestAssemblyLoader.LoadFromStream(new MemoryStream(image), references))
        {
            var method = loaded.Assembly.GetType("Converter", throwOnError: true)!.GetMethod("Echo")!;
            var nullability = new NullabilityInfoContext();

            Assert.Equal(
                NullabilityState.Nullable,
                nullability.Create(Assert.Single(method.GetParameters())).ReadState);
            Assert.Equal(
                NullabilityState.Nullable,
                nullability.Create(method.ReturnParameter).ReadState);
        }

        var consumer = Compilation.Create(
                "consumer",
                [SyntaxTree.ParseText(string.Empty)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences([.. references, MetadataReference.CreateFromImage(image)]);
        var converter = Assert.IsAssignableFrom<NamedTypeSymbol>(consumer.GetTypeByMetadataName("Converter"));
        var methodSymbol = Assert.Single(converter.GetMembers("Echo").OfType<MethodSymbol>());
        var typeParameter = Assert.Single(methodSymbol.TypeParameters);
        var parameterType = Assert.IsType<NullableTypeSymbol>(Assert.Single(methodSymbol.Parameters).Type);
        var returnType = Assert.IsType<NullableTypeSymbol>(methodSymbol.ReturnType);

        Assert.Equal(TypeParameterConstraintKind.ReferenceType, typeParameter.ConstraintKind);
        Assert.True(SymbolEqualityComparer.Default.Equals(typeParameter, parameterType.UnderlyingType));
        Assert.True(SymbolEqualityComparer.Default.Equals(typeParameter, returnType.UnderlyingType));

        var constructedMethod = methodSymbol.Construct(consumer.GetSpecialType(SpecialType.System_String));
        var constructedParameter = Assert.IsType<NullableTypeSymbol>(Assert.Single(constructedMethod.Parameters).Type);
        var constructedReturn = Assert.IsType<NullableTypeSymbol>(constructedMethod.ReturnType);

        Assert.Equal(SpecialType.System_String, constructedParameter.UnderlyingType.SpecialType);
        Assert.Equal(SpecialType.System_String, constructedReturn.UnderlyingType.SpecialType);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("", NullabilityState.Nullable)]
    [InlineData(" : new()", NullabilityState.Nullable)]
    [InlineData(" : IMarker", NullabilityState.Unknown)]
    [InlineData(" : notnull", NullabilityState.NotNull)]
    [InlineData(" : class", NullabilityState.NotNull)]
    public void DotNet_GenericParametersPreserveNullabilityForConsumers(string constraint, NullabilityState expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            interface IMarker {}
            class Box<T{{constraint}}> {
                func Get(value: T) -> T => value
                func Echo<U{{constraint}}>(value: U) -> U => value
            }
            """);
        var compilation = Compilation.Create("GenericNullability", [tree],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        stream.Position = 0;
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, TestMetadataReferences.Default);
        var box = loaded.Assembly.GetType("Box`1", true)!;
        var context = new NullabilityInfoContext();
        foreach (var name in new[] { "Get", "Echo" })
        {
            var method = box.GetMethod(name)!;
            Assert.Equal(expected, context.Create(method.ReturnParameter).ReadState);
            Assert.Equal(expected, context.Create(Assert.Single(method.GetParameters())).ReadState);
        }
    }

    [Theory]
    [InlineData("class", TypeParameterConstraintKind.ReferenceType)]
    [InlineData("struct", TypeParameterConstraintKind.ValueType)]
    [InlineData("new()", TypeParameterConstraintKind.Constructor)]
    [InlineData("notnull", TypeParameterConstraintKind.NotNull)]
    [Trait("Target", "DotNet")]
    public void GenericParameterConstraintKinds_RoundTripThroughMetadata(
        string constraint,
        TypeParameterConstraintKind expectedConstraintKind)
    {
        var source = $$"""
            class Box<T : {{constraint}}> {
                func Echo<U : {{constraint}}>(value: U) -> U { value }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create(
                "generic-constraints",
                [tree],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(references);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var sourceBox = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        var sourceMethod = Assert.Single(sourceBox.GetMembers("Echo").OfType<MethodSymbol>());

        Assert.Equal(expectedConstraintKind, Assert.Single(sourceBox.TypeParameters).ConstraintKind);
        Assert.Equal(expectedConstraintKind, Assert.Single(sourceMethod.TypeParameters).ConstraintKind);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(System.Environment.NewLine, result.Diagnostics));

        var consumer = Compilation.Create(
                "consumer",
                [SyntaxTree.ParseText(string.Empty)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences([.. references, MetadataReference.CreateFromImage(peStream.ToArray())]);
        var metadataBox = Assert.IsAssignableFrom<NamedTypeSymbol>(consumer.GetTypeByMetadataName("Box`1"));
        var metadataMethod = Assert.Single(metadataBox.GetMembers("Echo").OfType<MethodSymbol>());

        // A CLI struct constraint includes the implied constructor and System.ValueType bound.
        var valueType = expectedConstraintKind.HasFlag(TypeParameterConstraintKind.ValueType);
        var expectedMetadataKind = valueType
            ? expectedConstraintKind | TypeParameterConstraintKind.Constructor | TypeParameterConstraintKind.TypeConstraint
            : expectedConstraintKind;
        foreach (var parameter in new[] { Assert.Single(metadataBox.TypeParameters), Assert.Single(metadataMethod.TypeParameters) })
        {
            Assert.Equal(expectedMetadataKind, parameter.ConstraintKind);
            if (valueType)
                Assert.Equal(SpecialType.System_ValueType, Assert.Single(parameter.ConstraintTypes).SpecialType);
            else
                Assert.Empty(parameter.ConstraintTypes);
        }
    }

    [Theory]
    [InlineData("Base", "Base", TypeKind.Class)]
    [InlineData("IMarker", "IMarker", TypeKind.Interface)]
    public void GenericParameterTypeConstraints_RoundTripThroughMetadata(
        string constraint,
        string expectedTypeName,
        TypeKind expectedTypeKind)
    {
        var source = $$"""
            open class Base {}
            interface IMarker {}

            class Box<T : {{constraint}}> {
                func Echo<U : {{constraint}}>(value: U) -> U { value }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create(
                "generic-type-constraints",
                [tree],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(references);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>()
            .Single(x => x.Identifier.ValueText == "Box");
        var sourceBox = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        var sourceMethod = Assert.Single(sourceBox.GetMembers("Echo").OfType<MethodSymbol>());

        AssertTypeConstraint(Assert.Single(sourceBox.TypeParameters));
        AssertTypeConstraint(Assert.Single(sourceMethod.TypeParameters));

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(System.Environment.NewLine, result.Diagnostics));

        var consumer = Compilation.Create(
                "consumer",
                [SyntaxTree.ParseText(string.Empty)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences([.. references, MetadataReference.CreateFromImage(peStream.ToArray())]);
        var metadataBox = Assert.IsAssignableFrom<NamedTypeSymbol>(consumer.GetTypeByMetadataName("Box`1"));
        var metadataMethod = Assert.Single(metadataBox.GetMembers("Echo").OfType<MethodSymbol>());

        AssertTypeConstraint(Assert.Single(metadataBox.TypeParameters));
        AssertTypeConstraint(Assert.Single(metadataMethod.TypeParameters));

        void AssertTypeConstraint(TypeParameterSymbol typeParameter)
        {
            Assert.Equal(TypeParameterConstraintKind.TypeConstraint, typeParameter.ConstraintKind);
            var constraintType = Assert.Single(typeParameter.ConstraintTypes);
            Assert.Equal(expectedTypeName, constraintType.Name);
            Assert.Equal(expectedTypeKind, constraintType.TypeKind);
        }
    }

    private static bool IsNullableAttribute(MetadataReader md, CustomAttributeHandle handle)
    {
        var attr = md.GetCustomAttribute(handle);
        var ctor = attr.Constructor;
        string name;
        if (ctor.Kind == HandleKind.MemberReference)
        {
            var mr = md.GetMemberReference((MemberReferenceHandle)ctor);
            var parent = mr.Parent;
            if (parent.Kind == HandleKind.TypeReference)
            {
                var tr = md.GetTypeReference((TypeReferenceHandle)parent);
                name = md.GetString(tr.Namespace) + "." + md.GetString(tr.Name);
            }
            else
            {
                var td = md.GetTypeDefinition((TypeDefinitionHandle)parent);
                name = md.GetString(td.Namespace) + "." + md.GetString(td.Name);
            }
        }
        else
        {
            var mdh = (MethodDefinitionHandle)ctor;
            var td = md.GetTypeDefinition(md.GetMethodDefinition(mdh).GetDeclaringType());
            name = md.GetString(td.Namespace) + "." + md.GetString(td.Name);
        }

        if (name != "System.Runtime.CompilerServices.NullableAttribute")
            return false;

        var reader = md.GetBlobReader(attr.Value);
        if (reader.ReadUInt16() != 0x0001)
            return false;
        var flag = reader.ReadByte();
        return flag == 2;
    }
}
