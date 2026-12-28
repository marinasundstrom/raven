using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Text.Json;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests;

public class CollectionExpressionTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("[42]", "value: int", "value")]
    [InlineData("[4: 2]", "key: int, value: int", "key * 10 + value")]
    public void DotNetCollectionLiteralSkipsInaccessibleAdd(string literal, string parameters, string result)
    {
        var code = $$"""
            class Digits {
                var Value: int = 0

                private func Add(value: string) {}
                private func Add(key: string, value: string) {}

                func Add({{parameters}}) {
                    Value = {{result}}
                }
            }

            class Foo {
                static func Read() -> int {
                    let digits: Digits = {{literal}}
                    return digits.Value
                }
            }
            """;
        Assert.Equal(42, RunComprehension(code));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("private init() {}", "func Add(key: int, value: int) {}")]
    [InlineData("init() {}", "private func Add(key: int, value: int) {}")]
    public void DotNetDictionaryLiteralRequiresAccessibleConstructionAndInsertion(string constructor, string method)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Digits {
                {{constructor}}
                {{method}}
            }

            class Foo {
                static func Read() -> Digits {
                    return [4: 2]
                }
            }
            """);
        var compilation = Compilation.Create("DictionaryAccess", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV1503" && d.GetMessage().Contains("dictionary entry"));
    }

    [Fact]
    public void DictionaryExpression_InConstructorArgument_UsesDictionaryParameterTargetType()
    {
        var code = """
import System.Collections.Generic.*

union JsonValue(string | double | bool | JsonObject)
record JsonObject(Properties: IDictionary<string, JsonValue>)

class Foo {
    public static func GetCount() -> int {
        let value = JsonObject([
            "name": 42
        ])
        return value.Properties.Count
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount", BindingFlags.Static | BindingFlags.Public);

        Assert.Equal(1, (int)method!.Invoke(null, null)!);
    }

    [Fact]
    public void DictionaryExpression_UnionValueArrayBranch_TargetsNestedCollectionExpression()
    {
        var code = """
import System.Collections.Generic.*

union JsonValue(string | double | bool | JsonObject | JsonValue[])
record JsonObject(Properties: IDictionary<string, JsonValue>)

class Foo {
    public static func GetCount() -> int {
        let value = JsonObject([
            "name": 42,
            "items": [ "true", 42 ]
        ])
        return value.Properties.Count
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount", BindingFlags.Static | BindingFlags.Public);

        Assert.Equal(2, (int)method!.Invoke(null, null)!);
    }

    [Fact]
    public void DictionaryExpression_UnionValueArrayBranch_SerializesWithParenthesizedUnionConverter()
    {
        var code = """
import System.*
import System.Collections.Generic.*
import System.Text.Json.*
import System.Text.Json.Serialization.*

[JsonConverter(typeof(RavenParenthesizedUnionJsonConverterFactory))]
union class JsonValue(string | double | bool | JsonObject | JsonValue[])

[JsonConverter(typeof(JsonObjectConverter))]
record JsonObject(Properties: IDictionary<string, JsonValue>)

class JsonObjectConverter : JsonConverter<JsonObject> {
    override func Read(
        reader: &Utf8JsonReader,
        typeToConvert: Type,
        options: JsonSerializerOptions
    ) -> JsonObject? {
        use doc = JsonDocument.ParseValue(reader)
        let root = doc.RootElement

        if root.ValueKind != JsonValueKind.Object {
            throw JsonException("JsonObject must be a JSON object.")
        }

        let properties = Dictionary<string, JsonValue>()

        for property in root.EnumerateObject() {
            properties.Add(property.Name, ReadJsonValue(property.Value, options))
        }

        return JsonObject(properties)
    }

    override func Write(
        writer: Utf8JsonWriter,
        value: JsonObject,
        options: JsonSerializerOptions
    ) -> () {
        writer.WriteStartObject()

        for property in value.Properties {
            writer.WritePropertyName(property.Key)
            JsonSerializer.Serialize(writer, property.Value, options)
        }

        writer.WriteEndObject()
    }

    private static func ReadJsonValue(element: JsonElement, options: JsonSerializerOptions) -> JsonValue {
        if element.ValueKind == JsonValueKind.String {
            return JsonValue(element.GetString() ?? "")
        }

        if element.ValueKind == JsonValueKind.Number {
            return JsonValue(element.GetDouble())
        }

        if element.ValueKind == JsonValueKind.True {
            return JsonValue(true)
        }

        if element.ValueKind == JsonValueKind.False {
            return JsonValue(false)
        }

        if element.ValueKind == JsonValueKind.Array {
            let values = List<JsonValue>()

            for item in element.EnumerateArray() {
                values.Add(ReadJsonValue(item, options))
            }

            return JsonValue(values.ToArray())
        }

        if element.ValueKind == JsonValueKind.Object {
            let properties = Dictionary<string, JsonValue>()

            for property in element.EnumerateObject() {
                properties.Add(property.Name, ReadJsonValue(property.Value, options))
            }

            return JsonValue(JsonObject(properties))
        }

        throw JsonException("Unsupported JSON value kind '$element.ValueKind'.")
    }
}

class Foo {
    public static func Serialize() -> string {
        let options = JsonSerializerOptions {
            PropertyNamingPolicy = .CamelCase
        }

        let value = JsonObject([
            "name": 32,
            "items": [ "true", 42 ]
        ])

        return JsonSerializer.Serialize(value, options)
    }

    public static func RoundTripCount() -> int {
        let options = JsonSerializerOptions {
            PropertyNamingPolicy = .CamelCase
        }

        let value = JsonSerializer.Deserialize<JsonObject>(Serialize(), options)
        if value is JsonObject parsed { return parsed.Properties.Count }
        throw JsonException("Expected a JSON object.")
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default
            .Concat([MetadataReference.CreateFromFile(GetRavenCorePath())])
            .ToArray();

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("Serialize", BindingFlags.Static | BindingFlags.Public);
        var json = (string)method!.Invoke(null, null)!;
        var roundTripMethod = type.GetMethod("RoundTripCount", BindingFlags.Static | BindingFlags.Public);

        using var document = JsonDocument.Parse(json);

        var name = document.RootElement.GetProperty("name");
        Assert.Equal(JsonValueKind.Number, name.ValueKind);
        Assert.Equal(32, name.GetDouble());

        var items = document.RootElement.GetProperty("items");
        Assert.Equal(JsonValueKind.Array, items.ValueKind);
        Assert.Equal(2, items.GetArrayLength());
        Assert.Equal("true", items[0].GetString());
        Assert.Equal(42, items[1].GetDouble());
        Assert.Equal(2, (int)roundTripMethod!.Invoke(null, null)!);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("[4, 2]")]
    [InlineData("[...digits]")]
    [InlineData("[4, ...tail]")]
    public void DotNetStructCollectionMutatesTheSameReceiverForEachItem(string literal)
    {
        var tree = SyntaxTree.ParseText($$"""
            public struct Number {
                public field Value: int

                func Add(digit: int) {
                    Value = Value * 10 + digit
                }
            }

            public class Probe {
                static func Read() -> int {
                    let digits: int[] = [4, 2]
                    let tail: int[] = [2]
                    let number: Number = {{literal}}
                    return number.Value
                }
            }
            """);
        var compilation = Compilation.Create("StructCollection", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        CollectionExpressionTestHelpers.AssertSuccess(result);
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var read = loaded.Assembly.GetType("Probe")!.GetMethod("Read")!;
        Assert.Equal(42, read.Invoke(null, null));
    }

    [Fact]
    public void ListCollectionExpressions_AreInitializedCorrectly()
    {
        var code = """
class MyList {
    var count: int = 0
    func Add(item: int) -> unit { count = count + 1 }
    val Count: int {
        get => count
    }
}

class Foo {
    var items: MyList = [1, 2, 3]
    var empty: MyList = []
    val ItemsCount: int {
        get => items.Count
    }
    val EmptyCount: int {
        get => empty.Count
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var instance = Activator.CreateInstance(type!);
        var itemsCountProp = type!.GetProperty("ItemsCount");
        var emptyCountProp = type!.GetProperty("EmptyCount");

        Assert.Equal(3, (int)itemsCountProp!.GetValue(instance)!);
        Assert.Equal(0, (int)emptyCountProp!.GetValue(instance)!);
    }

    [Fact]
    public void EmptyImmutableArrayCollectionExpression_EmitsStaticFactoryCall()
    {
        const string code = """
import System.Collections.Immutable.*

class Foo {
    public static func Count() -> int {
        let values: ImmutableArray<int> = []
        values.Length
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", throwOnError: true)!;
        var method = type.GetMethod("Count", BindingFlags.Static | BindingFlags.Public)!;

        Assert.Equal(0, (int)method.Invoke(null, null)!);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("[|...items|]")]
    [InlineData("[|for item in items => item|]")]
    public void DotNetEnumerableConstraintPreservesSourceAndItemTypes(string literal)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                static func Copy<T, TSource>(items: TSource) -> T[]
                    where TSource: System.Collections.Generic.IEnumerable<T> {
                    return {{literal}}
                }
            }
            """);
        var compilation = Compilation.Create("GenericSpread", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        Assert.True(errors.Length == 0, string.Join(Environment.NewLine, errors.Select(d => d.ToString())));
        using var image = new MemoryStream();
        CollectionExpressionTestHelpers.AssertSuccess(compilation.Emit(image));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var copy = loaded.Assembly.GetType("Probe")!.GetMethod("Copy")!;
        var numbers = new ArraySegment<int>([2, 4, 6, 8], 1, 2);
        var names = new List<string> { "Ada", "Lin" };
        Assert.Equal(new[] { 4, 6 }, Assert.IsType<int[]>(copy.MakeGenericMethod(typeof(int), numbers.GetType()).Invoke(null, [numbers])));
        Assert.Equal(names, Assert.IsType<string[]>(copy.MakeGenericMethod(typeof(string), names.GetType()).Invoke(null, [names])));
    }

    [Fact]
    public void CollectionExpressions_SpreadEnumerates()
    {
        var code = """
class Foo {
    static func GetCount() -> int {
        let marvel = ["Tony Stark", "Spiderman", "Thor"]
        let dc = ["Superman", "Batman", "Flash"]
        let characters = [...marvel, "Black Widow", ...dc]
        return characters.Count
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(7, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void ArrayCollectionExpressions_SpreadsUserDefinedItems()
    {
        var code = """
class Item() { }

class Foo {
    static func GetCount() -> int {
        let items: Item[] = [Item()]
        let more: Item[] = [...items]
        return more.Length
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(1, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void InferredListCollectionExpressions_AreInitializedCorrectly()
    {
        var code = """
class Foo {
    static func GetCount() -> int {
        let values = [1, 2, 3]
        return values.Count
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(3, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void DictionaryCollectionExpressions_AreInitializedCorrectly()
    {
        var code = """
import System.Collections.Immutable.*
import System.Collections.Generic.*

class Foo {
    static func GetCount() -> int {
        let values = ["a": 1, "bb": 2]
        return values.Count + values["bb"]
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(4, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void MutableDictionaryCollectionExpressions_UseDictionaryFallback()
    {
        var code = """
import System.Collections.Generic.*

class Foo {
    static func GetCount() -> int {
        let values = ["a": 1, "bb": 2]
        return values.Count + values["bb"]
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(4, (int)method!.Invoke(instance, null)!);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("class", "[4: 2]")]
    [InlineData("class", "[0: 0, ...source]")]
    [InlineData("class", "[for x in [|3, 4|] if x > 3 => x: 2]")]
    [InlineData("struct", "[4: 2]")]
    [InlineData("struct", "[0: 0, ...source]")]
    [InlineData("struct", "[for x in 3..=4 if x > 3 => x: 2]")]
    public void DotNetDictionaryNonVoidAddPreservesReceiver(string kind, string literal)
    {
        var code = $$"""
            {{kind}} Digits {
                public field Value: int

                func Add(key: int, value: int) -> bool {
                    Value += key * 10 + value
                    return true
                }
            }

            class Foo {
                static func Read() -> int {
                    let source = [4: 2]
                    let digits: Digits = {{literal}}
                    return digits.Value
                }
            }
            """;
        Assert.Equal(42, RunComprehension(code));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetDictionaryAddReplacesReceiverAcrossEntriesAndSpreads()
    {
        const string code = """
            class Digits {
                var Value: int = 0

                func Add(key: int, value: int) -> Digits {
                    let result = Digits()
                    result.Value = Value * 10 + value
                    return result
                }
            }

            class Foo {
                static func Read() -> int {
                    let source = [1: 2]
                    let digits: Digits = [0: 4, ...source]
                    return digits.Value
                }
            }
            """;
        Assert.Equal(42, RunComprehension(code));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("Dictionary")]
    [InlineData("ImmutableDictionary")]
    public void DotNetDictionarySpreadWidensKeysAndValues(string target)
    {
        var code = $$"""
            import System.Collections.Generic.*
            import System.Collections.Immutable.*

            class Foo {
                static func Read() -> int {
                    let source = [4: 2]
                    let values: {{target}}<double, double> = [0.0: 0.0, ...source]
                    return if values[4.0] == 2.0 then 42 else 0
                }
            }
            """;
        Assert.Equal(42, RunComprehension(code));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("")]
    [InlineData(": Dictionary<string, int>")]
    public void DotNetDictionarySpreadConstraintSuppliesPairForBindingAndEmission(string annotation)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Collections.Generic.*

            class Probe {
                static func Copy<TSource>(items: TSource) -> int
                    where TSource: IEnumerable<KeyValuePair<string, int>> {
                    let values{{annotation}} = ["first": 2, ...items]
                    return values["first"] + values["next"]
                }
            }
            """);
        var compilation = Compilation.Create("GenericDictionarySpread", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        Assert.True(errors.Length == 0, string.Join(Environment.NewLine, errors.Select(d => d.ToString())));
        using var image = new MemoryStream();
        CollectionExpressionTestHelpers.AssertSuccess(compilation.Emit(image));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var copy = loaded.Assembly.GetType("Probe")!.GetMethod("Copy")!;
        var segment = new ArraySegment<KeyValuePair<string, int>>([new("next", 5)]);
        var dictionary = new Dictionary<string, int> { ["next"] = 9 };
        Assert.Equal(7, copy.MakeGenericMethod(segment.GetType()).Invoke(null, [segment]));
        Assert.Equal(11, copy.MakeGenericMethod(dictionary.GetType()).Invoke(null, [dictionary]));
    }

    [Fact]
    public void DictionaryCollectionExpressions_SupportSpreadEntriesAndDictionarySpreads()
    {
        var code = """
import System.Collections.Immutable.*
import System.Collections.Generic.*

class Foo {
    static func GetCount() -> int {
        let other: Dictionary<string, int> = ["bb": 2]
        let values = [..."a": 1, ...other, "ccc": 3]
        return values.Count + values["bb"]
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(5, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_DictionaryComprehension_PreservesOuterLocalContainingIterationName()
    {
        const string code = """
class Foo {
    static func Read() -> int {
        let extra = 10
        let values = [for x in [|1, 2|] if x < extra => x + extra: extra - x]
        return if values.ContainsKey(11) { values[11] } else { -1 }
    }
}
""";
        Assert.Equal(9, RunComprehension(code));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_DictionaryComprehension_RestoresShadowedLocalAfterSelectors()
    {
        const string code = """
class Foo {
    static func Read() -> int {
        let x = 10
        let values = [for x in [|1, 2|] if x < 2 => x: x + 3]
        return x + values[1]
    }
}
""";
        Assert.Equal(14, RunComprehension(code));
    }

    private static int RunComprehension(string code)
    {
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(references);

        using var stream = new MemoryStream();
        CollectionExpressionTestHelpers.AssertSuccess(compilation.Emit(stream));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var method = loaded.Assembly.GetType("Foo", true)!.GetMethod("Read")!;
        return (int)method.Invoke(null, null)!;
    }

    [Fact]
    public void DictionaryCollectionExpressions_SupportDictionaryComprehension()
    {
        var code = """
import System.Collections.Immutable.*

class Foo {
    static func GetCount() -> int {
        let values = [for key in [|"a", "bb"|] => key: key.Length]
        return values.Count + values["bb"]
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(4, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void CollectionComprehension_SelectorLambdaCapturesIterationLocal()
    {
        var code = """
import System.*

class Foo {
    public static func Evaluate() -> int {
        let values: int[] = [1, 2]
        let selectors: Func<int>[] = [for value in values => () => value]
        return selectors[0]() * 10 + selectors[1]()
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("Evaluate", BindingFlags.Public | BindingFlags.Static);

        Assert.Equal(12, (int)method!.Invoke(null, null)!);
    }

    [Fact]
    public void CollectionComprehension_NestedSelectorLambdaCapturesIterationLocal()
    {
        var code = """
import System.*

class Foo {
    public static func Evaluate() -> int {
        let values: int[] = [1, 2]
        let createSelectors: Func<Func<int>[]> = () =>
            [for value in values => () => value]
        let selectors = createSelectors()
        return selectors[0]() * 10 + selectors[1]()
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("Evaluate", BindingFlags.Public | BindingFlags.Static);

        Assert.Equal(12, (int)method!.Invoke(null, null)!);
    }

    [Fact]
    public void DictionaryCollectionExpressions_CanTargetDictionaryInterfaces()
    {
        var code = """
import System.Collections.Generic.*

class Foo {
    static func GetCount() -> int {
        let values: IReadOnlyDictionary<string, int> = ["a": 1, "bb": 2]
        return values.Count + values["bb"]
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(4, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void InferredListCollectionExpressions_WithSourceDefinedElement_PreserveValues()
    {
        var code = """
class Foo {
    static func GetCount() -> int {
        let values = [Person("Jane"), Person("Bob")]
        return values.Count
    }
}

record Person(Name: string)
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(2, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void InferredMutableListCollectionExpressions_AreInitializedCorrectly()
    {
        var code = """
class Foo {
    static func GetCount() -> int {
        let values = [1, 2, 3]
        return values.Count
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(3, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void InferredArrayCollectionExpressions_AreInitializedCorrectly()
    {
        var code = """
class Foo {
    static func GetCount() -> int {
        let values = [|1, 2, 3|]
        return values.Length
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(3, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void InferredArrayCollectionExpressions_WithSpread_AreInitializedCorrectly()
    {
        var code = """
class Foo {
    static func GetCount() -> int {
        let prefix = [|1, 2|]
        let values = [|...prefix, 3|]
        return values.Length
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(3, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void ExpressionBodiedMethod_ImmutableArrayTarget_UsesTargetTypedCollectionEmission()
    {
        var code = """
import System.Collections.Immutable.*

class Foo {
    static func Create() -> ImmutableArray<int> => [1, 2, 3]
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("Create", BindingFlags.Public | BindingFlags.Static);

        var values = (ImmutableArray<int>)method!.Invoke(null, null)!;

        Assert.Equal(3, values.Length);
        Assert.Equal([1, 2, 3], values.ToArray());
    }

    [Fact]
    public void ArrayCollectionExpressions_ArraySpread_UsesArrayCopyFastPath()
    {
        var code = """
class Foo {
    static func GetCount() -> int {
        let left: int[] = [1, 2]
        let right: int[] = [3, 4]
        let values: int[] = [...left, 9, ...right]
        return values.Length
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var calledMembers = ILReader.GetCalledMembers(method!);
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(2, calledMembers.Count(static member => member == "System.Array::Copy"));
        Assert.DoesNotContain(
            calledMembers,
            static member => member.Contains("System.Collections.Generic.List`1::Add", StringComparison.Ordinal));
        Assert.Equal(5, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void CollectionExpressions_SupportDeconstructionComprehension()
    {
        var code = """
import System.Collections.Immutable.*

class Foo {
    static func GetNames() -> string {
        let people = [(1, "Ada"), (2, "Bob"), (1, "Ignored")]
        let names = [for let (2, name) in people => name]
        return names[0]
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        stream.Position = 0;
        var assembly = Assembly.Load(stream.ToArray());
        var type = assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetNames");

        Assert.Equal("Bob", (string)method!.Invoke(null, null)!);
    }

    [Fact]
    public void EnumerableCollectionExpressions_ArraySpread_UsesArrayCopyFastPath()
    {
        var code = """
import System.Collections.Generic.*
import System.Linq.*

class Foo {
    static func GetCount() -> int {
        let left: int[] = [1, 2]
        let right: int[] = [3]
        let values: IEnumerable<int> = [...left, 9, ...right]
        return values.Count()
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var calledMembers = ILReader.GetCalledMembers(method!);
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(2, calledMembers.Count(static member => member == "System.Array::Copy"));
        Assert.DoesNotContain(
            calledMembers,
            static member => member.Contains("System.Collections.Generic.List`1::Add", StringComparison.Ordinal));
        Assert.Equal(4, (int)method!.Invoke(instance, null)!);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("int[]", false)]
    [InlineData("int[]", true)]
    [InlineData("System.Collections.Generic.IEnumerable<int>", true)]
    [InlineData("System.Collections.Immutable.ImmutableList<int>", true)]
    public void DotNet_ArraySpreadsObserveSourceOrder(string targetType, bool mixed)
    {
        var items = mixed
            ? "item(1), ...source(2), item(3), ...source(4)"
            : "...source(1), ...source(2), ...source(3), ...source(4)";
        var code = $$"""
class Foo {
    static func Copy(item: (int) -> int, source: (int) -> int[]) -> {{targetType}} {
        return [{{items}}]
    }
}
""";
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(references);
        using var image = new MemoryStream();
        CollectionExpressionTestHelpers.AssertSuccess(compilation.Emit(image));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var copy = loaded.Assembly.GetType("Foo", true)!.GetMethod("Copy")!;
        var calls = new List<int>();
        var buffer = new int[1];
        Func<int, int> item = n =>
        {
            calls.Add(n);
            return n;
        };
        Func<int, int[]> source = n =>
        {
            calls.Add(n);
            buffer[0] = n;
            return buffer;
        };

        var result = Assert.IsAssignableFrom<IEnumerable<int>>(copy.Invoke(null, [item, source]));
        Assert.Equal([1, 2, 3, 4], calls);
        Assert.Equal([1, 2, 3, 4], result);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("int[]", 0)]
    [InlineData("int[]", 3)]
    [InlineData("System.Collections.Generic.IEnumerable<int>", 0)]
    [InlineData("System.Collections.Generic.IEnumerable<int>", 3)]
    public void SingleArraySpread_CopiesStorageAndEvaluatesSourceOnce(string targetType, int length)
    {
        var code = $$"""
class Foo {
    static func Copy(source: () -> int[]) -> {{targetType}} {
        return [...source()]
    }
}
""";
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(references);
        using var peStream = new MemoryStream();
        CollectionExpressionTestHelpers.AssertSuccess(compilation.Emit(peStream));
        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var method = loaded.Assembly.GetType("Foo", true)!.GetMethod("Copy")!;
        var source = new int[length];
        var calls = 0;
        Func<int[]> getSource = () =>
        {
            calls++;
            return source;
        };
        var result = Assert.IsAssignableFrom<IEnumerable<int>>(method.Invoke(null, [getSource]));
        Assert.Equal(1, calls);
        Assert.NotSame(source, result);
        Assert.Equal(source, result);
        if (length > 0)
        {
            source[0] = 7;
            Assert.Equal(0, result.First());
            if (targetType == "int[]")
            {
                var array = Assert.IsType<int[]>(result);
                array[0] = 9;
                Assert.Equal(7, source[0]);
            }
        }
        Assert.Equal(1, calls);
    }

    [Fact]
    public void ArrayCollectionExpressions_NonArraySpread_UsesListFallback()
    {
        var code = """
import System.Collections.Generic.*

class Foo {
    static func GetCount() -> int {
        let merged: char[] = ['x', ..."ab", 'y']
        return merged.Length
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var calledMembers = ILReader.GetCalledMembers(method!);
        var instance = Activator.CreateInstance(type!);

        Assert.DoesNotContain(calledMembers, static member => member == "System.Array::Copy");
        Assert.Contains(
            calledMembers,
            static member => member.Contains("System.Collections.IEnumerable::GetEnumerator", StringComparison.Ordinal));
        Assert.Equal(4, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void CollectionBuilderAttribute_Target_UsesBuilderFactoryMethod()
    {
        var code = """
import System.Collections.Immutable.*

class Foo {
    static func GetCount() -> int {
        let values: ImmutableList<int> = [2, 3, 4]
        return values.Count
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var calledMembers = ILReader.GetCalledMembers(method!);
        var instance = Activator.CreateInstance(type!);

        Assert.Contains(
            calledMembers,
            static member => member.Contains("System.Collections.Immutable.ImmutableList::Create", StringComparison.Ordinal));
        Assert.DoesNotContain(
            calledMembers,
            static member => member.Contains("System.Collections.Generic.List`1::Add", StringComparison.Ordinal));
        Assert.Equal(3, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void CollectionDeconstruction_WithoutRest_UsesDirectIndexAccess()
    {
        var code = """
import System.Collections.Immutable.*

class Foo {
    static func GetFirstPairSum() -> int {
        let values: ImmutableList<int> = [2, 3, 4]
        let [first, second] = values
        return first + second
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetFirstPairSum");
        var calledMembers = ILReader.GetCalledMembers(method!);
        var instance = Activator.CreateInstance(type!);

        Assert.DoesNotContain(
            calledMembers,
            static member => member.Contains("System.Collections.IEnumerable::GetEnumerator", StringComparison.Ordinal));
        Assert.Contains(
            calledMembers,
            static member => member.Contains("::get_Item", StringComparison.Ordinal));
        Assert.Equal(5, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void DictionaryDeconstruction_AssignsValuesByKey()
    {
        var code = """
import System.Collections.Generic.*

class Foo {
    static func GetPairSum() -> int {
        let values: IReadOnlyDictionary<string, int> = ["a": 2, "b": 3]
        let ["a": first, "b": second] = values
        return first + second
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetPairSum");
        var calledMembers = ILReader.GetCalledMembers(method!);
        var instance = Activator.CreateInstance(type!);

        Assert.Contains(
            calledMembers,
            static member =>
                member.Contains("IReadOnlyDictionary", StringComparison.Ordinal) &&
                member.Contains("::get_Item", StringComparison.Ordinal));
        Assert.Equal(5, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void DictionaryPattern_MatchExpression_UsesTryGetValue()
    {
        var code = """
import System.Collections.Generic.*

class Foo {
    static func GetValue() -> int {
        let values: Dictionary<string, int> = ["a": 5, "b": 2]
        return match values {
            ["a": let first, "b": 2] => first
            _ => 0
        }
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetValue");
        var calledMembers = ILReader.GetCalledMembers(method!);
        var instance = Activator.CreateInstance(type!);

        Assert.Contains(
            calledMembers,
            static member => member.Contains("TryGetValue", StringComparison.Ordinal));
        Assert.Equal(5, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void NarrowedMapAndSequencePatternsExtractNestedValues()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Collections.Generic.*

            class Contacts {
                static func ReadTyped(input: List<Dictionary<string, string>>) -> string {
                    return match input {
                        [] => "empty"
                        [["number": let number], ...] when number.Length > 0 => number
                        _ => "no match"
                    }
                }

                static func Read(input: object) -> string {
                    return match input {
                        Dictionary<string, object> and ["phones": List<object> and [
                            Dictionary<string, string> and ["number": let number], ...
                        ]] => number
                        _ => "no match"
                    }
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("NestedContacts", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree).AddReferences(references);
        using var image = new MemoryStream();
        CollectionExpressionTestHelpers.AssertSuccess(compilation.Emit(image));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var read = loaded.Assembly.GetType("Contacts", true)!.GetMethod("Read")!;
        string? Read(object input) => (string?)read.Invoke(null, [input]);
        var phone = new Dictionary<string, string> { ["number"] = "206-555-0144" };
        var readTyped = loaded.Assembly.GetType("Contacts", true)!.GetMethod("ReadTyped")!;
        string? ReadTyped(params Dictionary<string, string>[] phones) =>
            (string?)readTyped.Invoke(null, [phones.ToList()]);
        Assert.Equal("empty", ReadTyped());
        Assert.Equal("206-555-0144", ReadTyped(phone, new()));
        Assert.Equal("no match", ReadTyped(new Dictionary<string, string>()));
        Assert.Equal("no match", ReadTyped(new Dictionary<string, string> { ["number"] = "" }));
        Assert.Equal("206-555-0144", Read(new Dictionary<string, object> { ["phones"] = new List<object> { phone, 0 } }));
        Assert.Equal("no match", Read(new object()));
        Assert.Equal("no match", Read(new Dictionary<string, object>()));
        Assert.Equal("no match", Read(new Dictionary<string, object> { ["phones"] = new List<object>() }));
        Assert.Equal("no match", Read(new Dictionary<string, object> { ["phones"] = new List<object> { "wrong kind" } }));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void NestedJsonNodePatternsMatchShapesAndGuardExtractedValues()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Text.Json.Nodes.*

            class Contacts {
                static func Read(input: JsonNode?) -> string {
                    return match input {
                        JsonObject and ["phones": JsonArray and []] => "empty"
                        JsonObject and ["phones": JsonArray and [
                            JsonObject and ["kind": JsonValue kind, "number": JsonValue first],
                            ...,
                            JsonObject and ["number": JsonValue last]
                        ]] when kind.ToString() == "home" && first.ToString() != last.ToString() => first.ToString() + "/" + last.ToString()
                        JsonObject and ["phones": JsonArray and [JsonObject and ["number": JsonValue only]]] => only.ToString()
                        _ => "no match"
                    }
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("JsonContacts", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree).AddReferences(references);
        using var image = new MemoryStream();
        CollectionExpressionTestHelpers.AssertSuccess(compilation.Emit(image));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var read = loaded.Assembly.GetType("Contacts", true)!.GetMethod("Read")!;
        (string Json, string Expected)[] cases = [
            ("null", "no match"), ("[]", "no match"), ("{}", "no match"),
            ("""{"phones":null}""", "no match"), ("""{"phones":{}}""", "no match"),
            ("""{"phones":[]}""", "empty"), ("""{"phones":[null]}""", "no match"),
            ("""{"phones":[{}]}""", "no match"), ("""{"phones":[{"number":"a"}]}""", "a"),
            ("""{"phones":[{"number":"a","kind":"home"},{"number":"b"}]}""", "a/b"),
            ("""{"extra":true,"phones":[{"kind":"home","number":"a"},null,false,{"number":"c"}]}""", "a/c"),
            ("""{"phones":[{"kind":"work","number":"a"},{"number":"b"}]}""", "no match"),
            ("""{"phones":[{"kind":"home","number":"a"},{}]}""", "no match"),
            ("""{"phones":[{"kind":"home","number":"a"},{"number":"a"}]}""", "no match")
        ];
        foreach (var (json, expected) in cases)
            Assert.Equal(expected, read.Invoke(null, [System.Text.Json.Nodes.JsonNode.Parse(json)]));
    }

    [Fact]
    public void TuplePattern_WithNestedDictionaryAndSequencePatterns_Matches()
    {
        var code = """
import System.Collections.Generic.*

class Foo {
    static func Route() -> string {
        let headers: IReadOnlyDictionary<string, string> = ["event": "scan"]
        let segments: string[] = ["parcels", "P-1"]

        return (headers, segments) match {
            (["event": "scan"], ["parcels", let id]) => id
            _ => "no match"
        }
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("Route");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal("P-1", (string)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void ContextualSpread_PreservesImmutableCollectionBuilderType()
    {
        var code = """
import System.Collections.Immutable.*

class Foo {
    static func Accept(values: ImmutableList<int>) -> int {
        return values.Count
    }

    static func GetCount() -> int {
        let list: ImmutableList<int> = [2, 3, 4]
        let newList: ImmutableList<int> = [7, ...list, 5]
        return Accept(newList)
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(5, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void ArrayCollectionExpressions_RangeElement_ExpandsSequence()
    {
        var code = """
class Foo {
    static func GetCount() -> int {
        let values: int[] = [1..=3]
        return values.Length + values[0] + values[2]
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(7, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void ArrayCollectionExpressions_RangeElement_CanBeMixedWithOrdinaryElements()
    {
        var code = """
class Foo {
    static func GetCount() -> int {
        let values: int[] = [1, 3..=4, 9]
        return values.Length + values[1] + values[2]
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(11, (int)method!.Invoke(instance, null)!);
    }

    [Fact]
    public void ArrayCollectionExpressions_ExclusiveRangeElement_StopsBeforeUpperBound()
    {
        var code = """
class Foo {
    static func GetCount() -> int {
        let values: int[] = [1..4]
        return values.Length + values[0] + values[2]
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        CollectionExpressionTestHelpers.AssertSuccess(result);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Foo", true);
        var method = type!.GetMethod("GetCount");
        var instance = Activator.CreateInstance(type!);

        Assert.Equal(7, (int)method!.Invoke(instance, null)!);
    }

    private static string GetRavenCorePath()
    {
        var outputPath = Path.Combine(AppContext.BaseDirectory, "Raven.Core.dll");
        if (File.Exists(outputPath))
            return outputPath;

        var repoRoot = Path.GetFullPath(Path.Combine(AppContext.BaseDirectory, "..", "..", "..", "..", ".."));
        return Path.Combine(repoRoot, "src", "Raven.Core", "bin", "Debug", "net10.0", "Raven.Core.dll");
    }
}

public class CollectionExpressionDiagnosticTests : DiagnosticTestBase
{
    [Fact]
    public void EmptyCollectionLiteral_WithoutTargetType_ReportsDiagnostic()
    {
        const string code = """
        let arr = []
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult("RAV2024").WithSpan(1, 11, 1, 13)
        ]);

        verifier.Verify();
    }

    [Fact]
    public void EmptyCollectionLiteral_WithTargetType_NoDiagnostic()
    {
        const string code = """
        let arr: int[] = []
        """;

        var verifier = CreateVerifier(code);

        verifier.Verify();
    }
}

file static class CollectionExpressionTestHelpers
{
    public static void AssertSuccess(EmitResult result)
    {
        if (result.Success)
            return;

        var diagnostics = string.Join(
            Environment.NewLine,
            result.Diagnostics.Select(static d => d.ToString()));

        Assert.True(result.Success, diagnostics);
    }
}
