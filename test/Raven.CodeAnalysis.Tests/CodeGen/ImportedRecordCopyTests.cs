using System.Reflection;
using System.Runtime.Loader;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public class ImportedRecordCopyTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNet_DerivedRecordOverridesImportedCloneAndCopiesBaseStorage()
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var library = Compilation.Create("ReadingLibrary",
            [SyntaxTree.ParseText("public open record Reading(Station: int)")], TestMetadataReferences.Default, options);
        using var libraryImage = new MemoryStream();
        var emitted = library.Emit(libraryImage);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));

        var tree = SyntaxTree.ParseText("""
            public record Measured(Station: int, Value: int) : Reading(Station)
            public class Probe {
                static func Move(original: Reading) -> Reading => original with { Station = 8 }
                static func Adjust(copy: Measured) -> Measured => copy with { Value = 29 }
            }
            """);
        var consumer = Compilation.Create("ReadingConsumer", [tree],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromImage(libraryImage.ToArray())], options);
        using var consumerImage = new MemoryStream();
        emitted = consumer.Emit(consumerImage);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(libraryImage, library.References);
        var context = AssemblyLoadContext.GetLoadContext(loaded.Assembly)!;
        consumerImage.Position = 0;
        var app = context.LoadFromStream(consumerImage);
        var parent = loaded.Assembly.GetType("Reading")!;
        var child = app.GetType("Measured")!;
        Assert.Equal(MethodAttributes.Family, CopyConstructor(parent).Attributes & MethodAttributes.MemberAccessMask);
        Assert.Equal(MethodAttributes.Private, CopyConstructor(child).Attributes & MethodAttributes.MemberAccessMask);
        Assert.Equal(parent, child.GetMethod("<Clone>$")!.GetBaseDefinition().DeclaringType);
        var probe = app.GetType("Probe")!;
        var original = Activator.CreateInstance(child, 3, 17)!;
        var moved = probe.GetMethod("Move")!.Invoke(null, [original])!;
        Assert.Equal(child, moved.GetType());
        Assert.NotSame(original, moved);
        var adjusted = probe.GetMethod("Adjust")!.Invoke(null, [moved])!;
        Assert.Equal(child, adjusted.GetType());
        Assert.NotSame(moved, adjusted);
        var station = parent.GetProperty("Station")!;
        var value = child.GetProperty("Value")!;
        Assert.Equal((3, 17), ((int)station.GetValue(original)!, (int)value.GetValue(original)!));
        Assert.Equal((8, 17), ((int)station.GetValue(moved)!, (int)value.GetValue(moved)!));
        Assert.Equal((8, 29), ((int)station.GetValue(adjusted)!, (int)value.GetValue(adjusted)!));
    }

    private static ConstructorInfo CopyConstructor(Type type) =>
        Assert.Single(type.GetConstructors(BindingFlags.Instance | BindingFlags.NonPublic),
            ctor => ctor.GetParameters() is [{ ParameterType: var parameter }] && parameter == type);
}
