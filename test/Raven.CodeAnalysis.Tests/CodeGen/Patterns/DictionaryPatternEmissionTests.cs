using System;
using System.Collections.Generic;
using System.IO;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class DictionaryPatternEmissionTests
{
    [Theory]
    [InlineData("if value is [\"key\": let n] whole { return whole.Marker + n }\nreturn -1", 42)]
    [InlineData("if value is [\"missing\": _, \"stop\": _] { return 0 }\nreturn -1", -1)]
    [InlineData("let [\"key\": n] = value\nreturn value.Marker + n", 42)]
    public void DotNetStructDictionaryUsesOriginalValueAndShortCircuits(string body, int expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            import Raven.CodeAnalysis.Tests.*

            public class Probe {
                static func Run(value: PatternValueMap) -> int {
                    {{body}}
                }
            }
            """);
        var compilation = Compilation.Create("DictionaryPatterns", [tree],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(typeof(PatternValueMap).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var run = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
        var map = Activator.CreateInstance(run.GetParameters()[0].ParameterType, [40]);
        Assert.Equal(expected, run.Invoke(null, [map]));
    }
}

// A lookup mutates its receiver so capturing the lookup copy is observable.
public struct PatternValueMap(int marker) : IReadOnlyDictionary<string, int>
{
    public int Marker { get; private set; } = marker;
    public int Count => 1;
    public int this[string key] => key == "key" ? 2 : throw new KeyNotFoundException();
    public IEnumerable<string> Keys => ["key"];
    public IEnumerable<int> Values => [2];
    public bool ContainsKey(string key) => key == "key";

    public bool TryGetValue(string key, out int value)
    {
        if (key == "stop")
            throw new InvalidOperationException("Unexpected lookup after a missing key.");

        Marker++;
        value = key == "key" ? 2 : 0;
        return key == "key";
    }

    public IEnumerator<KeyValuePair<string, int>> GetEnumerator() => throw new NotSupportedException();
    System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() => GetEnumerator();
}
