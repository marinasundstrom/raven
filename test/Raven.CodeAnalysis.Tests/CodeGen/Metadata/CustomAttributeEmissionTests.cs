using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Runtime.CompilerServices;
using System.Runtime.Versioning;
using System.Security;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public class CustomAttributeEmissionTests
{
    [Fact]
    public void GenericParameterAttributesBindAndEmitOnTheirOwnSlots()
    {
        const string source = """
            import System.*
            [AttributeUsage(AttributeTargets.GenericParameter)]
            class TagAttribute : Attribute { init() { } }
            class Holder<[Tag] T> {
                func Read<[Tag] U>() -> int { return 42 }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("GenericParameterAttributes", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        foreach (var syntax in tree.GetRoot().DescendantNodes().OfType<TypeParameterSyntax>())
        {
            var symbol = Assert.IsAssignableFrom<TypeParameterSymbol>(model.GetDeclaredSymbol(syntax));
            Assert.Equal("TagAttribute", Assert.Single(symbol.GetAttributes()).AttributeClass.Name);
            Assert.Equal("TagAttribute", ((MethodSymbol)model.GetSymbolInfo(syntax.AttributeLists.Single().Attributes.Single()).Symbol!).ContainingType.Name);
        }
        using var output = new MemoryStream();
        var emitted = compilation.Emit(output);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        var holder = Assembly.Load(output.ToArray()).GetType("Holder`1", true)!;
        AssertEmittedAttributes(holder.GetGenericArguments().Single());
        var method = holder.GetMethod("Read")!;
        AssertEmittedAttributes(method.GetGenericArguments().Single());
        Assert.DoesNotContain(holder.GetCustomAttributesData(), a => a.AttributeType.Name == "TagAttribute");
        Assert.DoesNotContain(method.GetCustomAttributesData(), a => a.AttributeType.Name == "TagAttribute");
        var consumer = Compilation.Create("GenericAttributeConsumer", [],
            TestMetadataReferences.Default.Append(MetadataReference.CreateFromImage(output.ToArray())).ToArray(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var imported = consumer.GetTypeByMetadataName("Holder`1")!;
        Assert.Single(imported.TypeParameters.Single().GetAttributes(), a => a.AttributeClass.Name == "TagAttribute");
        var importedMethod = Assert.IsAssignableFrom<MethodSymbol>(Assert.Single(imported.GetMembers("Read")));
        Assert.Single(importedMethod.TypeParameters.Single().GetAttributes(), a => a.AttributeClass.Name == "TagAttribute");

        static void AssertEmittedAttributes(Type parameter)
        {
            var attributes = parameter.GetCustomAttributesData();
            Assert.Single(attributes, a => a.AttributeType.Name == "TagAttribute");
            var nullable = Assert.Single(attributes, a => a.AttributeType.FullName == "System.Runtime.CompilerServices.NullableAttribute");
            Assert.Equal((byte)2, Assert.Single(nullable.ConstructorArguments).Value);
        }
    }

    [Fact]
    public void GenericParameterAttributesValidateUsageAndDuplicates()
    {
        const string source = """
            import System.*
            [AttributeUsage(AttributeTargets.Method)]
            class MethodOnlyAttribute : Attribute { init() { } }
            [AttributeUsage(AttributeTargets.GenericParameter)]
            class TagAttribute : Attribute { init() { } }
            class Holder<[MethodOnly] T, [Tag][Tag] U> { }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("InvalidGenericParameterAttributes", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Id == "RAV0502");
        Assert.Contains(diagnostics, d => d.Id == "RAV0503");
    }

    [Fact]
    public void UnionCaseAttributeUsageIsValidatedForTheCaseType()
    {
        const string source = """
import System.*
[AttributeUsage(AttributeTargets.Class)]
class ClassOnlyAttribute : Attribute { init() { } }
union Choice {
    [ClassOnly]
    case Empty
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("InvalidCaseAttribute", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var symbol = compilation.GetSemanticModel(tree).GetDeclaredSymbol(
            tree.GetRoot().DescendantNodes().OfType<CaseDeclarationSyntax>().Single())!;
        Assert.DoesNotContain(symbol.GetAttributes(), a => a.AttributeClass?.Name == "ClassOnlyAttribute");
        Assert.Contains(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void UnionCaseAttributesAreAvailableOnSymbolsAndEmittedCaseTypes(bool generic)
    {
        var source = """
import System.*
union ChoiceGENERIC {
    [Obsolete("empty case")]
    case Empty
    [Obsolete("payload case")]
    case Value(value: PAYLOAD)
}
""".Replace("GENERIC", generic ? "<T>" : "").Replace("PAYLOAD", generic ? "T" : "int");
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("CaseAttributes", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        foreach (var syntax in tree.GetRoot().DescendantNodes().OfType<CaseDeclarationSyntax>())
        {
            var symbol = model.GetDeclaredSymbol(syntax)!;
            var attribute = Assert.Single(symbol.GetAttributes(), a => a.AttributeClass?.Name == "ObsoleteAttribute");
            Assert.Equal(syntax.Identifier.ValueText == "Empty" ? "empty case" : "payload case",
                Assert.Single(attribute.ConstructorArguments).Value);
        }
        using var output = new MemoryStream();
        var emitted = compilation.Emit(output);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        output.Position = 0;
        using var assembly = Mono.Cecil.AssemblyDefinition.ReadAssembly(output);
        var cases = assembly.MainModule.Types.SelectMany(t => t.NestedTypes)
            .Where(t => t.Name.Split('`')[0] is "Empty" or "Value").ToArray();
        Assert.Equal(2, cases.Length);
        foreach (var type in cases)
        {
            var attribute = Assert.Single(type.CustomAttributes, a => a.AttributeType.Name == "ObsoleteAttribute");
            Assert.Equal(type.Name.Split('`')[0] == "Empty" ? "empty case" : "payload case",
                Assert.Single(attribute.ConstructorArguments).Value);
            Assert.DoesNotContain(type.Methods.SelectMany(m => m.CustomAttributes),
                a => a.AttributeType.Name == "ObsoleteAttribute");
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void RetargetedAttributesPreservePrimitiveAndEnumArguments(bool enumArgument)
    {
        var source = enumArgument
            ? "class Item { [System.Diagnostics.DebuggerBrowsable(System.Diagnostics.DebuggerBrowsableState.Never)] public field value: int }"
            : "[assembly: System.Reflection.AssemblyTitle(\"Target title\")] class Item { }";
        var compilation = Compilation.Create("AttributeTarget", [SyntaxTree.ParseText(source)],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var output = new MemoryStream();
        var result = compilation.Emit(output, null,
            new EmitOptions(new AssemblyName("mscorlib, Version=1.17.11.0, Culture=neutral, PublicKeyToken=null")));
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        output.Position = 0;
        using var assembly = Mono.Cecil.AssemblyDefinition.ReadAssembly(output);
        var attributes = enumArgument
            ? assembly.MainModule.Types.Single(type => type.Name == "Item").Fields.Single(field => field.Name == "value").CustomAttributes
            : assembly.CustomAttributes;
        var attribute = Assert.Single(attributes, a => a.AttributeType.Name ==
            (enumArgument ? "DebuggerBrowsableAttribute" : "AssemblyTitleAttribute"));
        Assert.Equal("mscorlib", attribute.AttributeType.Scope.Name);
        Assert.Equal(enumArgument ? (object)0 : "Target title", Assert.Single(attribute.ConstructorArguments).Value);
    }

    [Fact]
    public void AttributeTypeArgument_CanReferenceSourceTypeDeclaredLater()
    {
        const string source = """
import System.*
import System.Text.Json.Serialization.*

[JsonDerivedType(typeof(Button), "Button")]
open class Control { }

class Button : Control { }
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var assembly = Assembly.Load(peStream.ToArray());
        var controlType = assembly.GetType("Control", throwOnError: true)!;
        var attribute = Assert.Single(controlType.GetCustomAttributesData(), a => a.AttributeType.Name == "JsonDerivedTypeAttribute");
        Assert.Equal(assembly.GetType("Button", throwOnError: true), attribute.ConstructorArguments[0].Value);
    }

    [Fact]
    public void CustomAttributes_AreEmitted()
    {
        const string source = """
[System.Obsolete("Widget")]
class Widget
{
    [System.Obsolete("Field")]
    public field storage: string

    public var Value: string { get; set; }

    [System.Obsolete("Method")]
    public func M(x: string) -> string
    {
        return x
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success);

        var assembly = Assembly.Load(peStream.ToArray());
        var widgetType = assembly.GetType("Widget", throwOnError: true)!;

        var typeAttribute = Assert.Single(widgetType.GetCustomAttributesData(), a => a.AttributeType.Name == "ObsoleteAttribute");
        Assert.Equal("Widget", typeAttribute.ConstructorArguments[0].Value);

        var field = widgetType.GetField("storage", BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic);
        Assert.NotNull(field);
        var fieldAttribute = Assert.Single(field!.GetCustomAttributesData(), a => a.AttributeType.Name == "ObsoleteAttribute");
        Assert.Equal("Field", fieldAttribute.ConstructorArguments[0].Value);

        var property = widgetType.GetProperty("Value", BindingFlags.Instance | BindingFlags.Public);
        Assert.NotNull(property);

        var method = widgetType.GetMethod("M", BindingFlags.Instance | BindingFlags.Public);
        Assert.NotNull(method);
        var methodAttribute = Assert.Single(method!.GetCustomAttributesData(), a => a.AttributeType.Name == "ObsoleteAttribute");
        Assert.Equal("Method", methodAttribute.ConstructorArguments[0].Value);

        var parameter = Assert.Single(method.GetParameters());
        Assert.Empty(parameter.GetCustomAttributesData());
    }

    [Fact]
    public void SourceDefinedTypeAttribute_IsEmitted()
    {
        const string source = """
import System.*

class MarkerAttribute : Attribute
{
    init(value: string) { }

    var Label: string {
        get
        set
    }
}

[Marker("type", Label: "demo")]
class Widget { }
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var assembly = Assembly.Load(peStream.ToArray());
        var widgetType = assembly.GetType("Widget", throwOnError: true)!;
        var attribute = Assert.Single(widgetType.GetCustomAttributesData(), a => a.AttributeType.Name == "MarkerAttribute");

        Assert.Equal("type", attribute.ConstructorArguments[0].Value);
        var named = Assert.Single(attribute.NamedArguments);
        Assert.Equal("Label", named.MemberName);
        Assert.Equal("demo", named.TypedValue.Value);
    }

    [Fact]
    public void AutoPropertyMembers_HaveSynthesizedAttributes()
    {
        const string source = """
class Widget
{
    public var Value: string { get; set; }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success);

        var assembly = Assembly.Load(peStream.ToArray());
        var widgetType = assembly.GetType("Widget", throwOnError: true)!;
        var property = widgetType.GetProperty("Value", BindingFlags.Instance | BindingFlags.Public);
        Assert.NotNull(property);

        var getter = property!.GetGetMethod();
        Assert.NotNull(getter);
        Assert.Contains(getter!.GetCustomAttributesData(), a => a.AttributeType == typeof(CompilerGeneratedAttribute));

        var setter = property.GetSetMethod();
        Assert.NotNull(setter);
        Assert.Contains(setter!.GetCustomAttributesData(), a => a.AttributeType == typeof(CompilerGeneratedAttribute));

        var backingField = widgetType.GetField("<Value>k__BackingField", BindingFlags.Instance | BindingFlags.NonPublic);
        Assert.NotNull(backingField);

        var fieldAttributes = backingField!.GetCustomAttributesData();
        Assert.Contains(fieldAttributes, a => a.AttributeType == typeof(CompilerGeneratedAttribute));
        var debuggerBrowsable = Assert.Single(fieldAttributes, a => a.AttributeType == typeof(DebuggerBrowsableAttribute));
        Assert.Equal(DebuggerBrowsableState.Never, (DebuggerBrowsableState)debuggerBrowsable.ConstructorArguments[0].Value!);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_OverloadedMethods_EmitDistinctClosureTypes()
    {
        const string source = """
            class Overloads {
                func Read(value: int) -> int {
                    let getValue = () -> int => value
                    return getValue()
                }

                func Read(value: string) -> string {
                    let getValue = () -> string => value
                    return getValue()
                }
            }
            """;

        var compilation = Compilation.Create("OverloadedClosures", [SyntaxTree.ParseText(source)],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var type = Assembly.Load(output.ToArray()).GetType("Overloads", throwOnError: true)!;
        var nested = type.GetNestedTypes(BindingFlags.NonPublic);
        Assert.Equal(nested.Length, nested.Select(t => t.FullName).Distinct().Count());
        var instance = Activator.CreateInstance(type);
        Assert.Equal(42, type.GetMethod("Read", [typeof(int)])!.Invoke(instance, [42]));
        Assert.Equal("text", type.GetMethod("Read", [typeof(string)])!.Invoke(instance, ["text"]));
    }

    [Fact]
    public void ClosureClass_IsNamedDisplayClass_AndHasCompilerGeneratedAttribute()
    {
        const string source = """
class C
{
    func Run() -> int
    {
        var x = 1
        let f = () -> int => x
        return f()
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var assembly = Assembly.Load(peStream.ToArray());
        var outerType = assembly.GetType("C", throwOnError: true)!;

        var closureType = outerType.GetNestedTypes(BindingFlags.NonPublic)
            .FirstOrDefault(t => t.Name.Contains("DisplayClass"));

        Assert.NotNull(closureType);
        Assert.Contains(closureType!.GetCustomAttributesData(), a => a.AttributeType == typeof(CompilerGeneratedAttribute));
    }

    [Fact]
    public void AssemblyTargetedAttribute_IsEmitted()
    {
        const string source = """
import System.Runtime.Versioning.*

[assembly: TargetFramework(".NETCoreApp,Version=v9.0")]

class C { }
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var assembly = Assembly.Load(peStream.ToArray());
        var targetFrameworkAttribute = Assert.Single(
            assembly.GetCustomAttributesData(),
            static a => a.AttributeType == typeof(TargetFrameworkAttribute));

        Assert.Equal(".NETCoreApp,Version=v9.0", targetFrameworkAttribute.ConstructorArguments[0].Value);
    }

    [Fact]
    public void ModuleTargetedAttribute_IsEmitted()
    {
        const string source = """
import System.Security.*

[module: UnverifiableCode]
class C { }
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var assembly = Assembly.Load(peStream.ToArray());
        var moduleAttribute = Assert.Single(
            assembly.ManifestModule.GetCustomAttributesData(),
            static a => a.AttributeType == typeof(UnverifiableCodeAttribute));
        Assert.NotNull(moduleAttribute);
    }

    [Fact]
    public void FieldTargetedAutoPropertyAttribute_IsEmittedOnBackingFieldOnly()
    {
        const string source = """
import System.*

class FieldMarkerAttribute : Attribute
{
    init(value: string) { }
}

class Widget
{
    [field: FieldMarker("backing")]
    var Value: string { get; set; }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var assembly = Assembly.Load(peStream.ToArray());
        var widgetType = assembly.GetType("Widget", throwOnError: true)!;

        var property = widgetType.GetProperty("Value", BindingFlags.Instance | BindingFlags.Public);
        Assert.NotNull(property);
        Assert.DoesNotContain(property!.GetCustomAttributesData(), static a => a.AttributeType.Name == "FieldMarkerAttribute");

        var backingField = widgetType.GetField("<Value>k__BackingField", BindingFlags.Instance | BindingFlags.NonPublic);
        Assert.NotNull(backingField);

        var fieldAttribute = Assert.Single(
            backingField!.GetCustomAttributesData(),
            static a => a.AttributeType.Name == "FieldMarkerAttribute");
        Assert.Equal("backing", fieldAttribute.ConstructorArguments[0].Value);
    }

    [Theory]
    [InlineData("class")]
    [InlineData("struct")]
    [InlineData("record")]
    public void MethodTargetedPrimaryConstructorAttribute_IsEmittedOnPrimaryConstructorOnly(string typeKind)
    {
        var source = $$"""
import System.*

[AttributeUsage(AttributeTargets.Constructor)]
class ConstructorMarkerAttribute : Attribute
{
    init(value: string) { }
}

[method: ConstructorMarker("primary")]
{{typeKind}} Person(Name: string) { }
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lib", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var assembly = Assembly.Load(peStream.ToArray());
        var personType = assembly.GetType("Person", throwOnError: true)!;

        Assert.DoesNotContain(personType.GetCustomAttributesData(), static a => a.AttributeType.Name == "ConstructorMarkerAttribute");

        var constructor = Assert.Single(
            personType.GetConstructors(BindingFlags.Instance | BindingFlags.Public),
            static constructor => constructor.GetParameters() is [{ ParameterType: { } parameterType }] &&
                                  parameterType == typeof(string));
        var attribute = Assert.Single(
            constructor.GetCustomAttributesData(),
            static a => a.AttributeType.Name == "ConstructorMarkerAttribute");

        Assert.Equal("primary", attribute.ConstructorArguments[0].Value);
    }
}
