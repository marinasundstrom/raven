using System.Reflection.Metadata;
using System.Reflection.PortableExecutable;

using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "DotNet")]
public sealed class MacroRuntimeIdentityTests
{
    [Fact]
    public void StandardPluginReferencesOnlyTheConsumingCompiler()
    {
        using var stream = File.OpenRead(Path.Combine(AppContext.BaseDirectory, "Raven.Macros.dll"));
        using var pe = new PEReader(stream);
        var reader = pe.GetMetadataReader();
        var names = reader.AssemblyReferences
            .Select(handle => reader.GetString(reader.GetAssemblyReference(handle).Name))
            .Where(name => name is "Raven.CodeAnalysis" or "Raven.CodeAnalysis.Raven");

        Assert.Equal(typeof(IMacroDefinition).Assembly.GetName().Name, Assert.Single(names));
    }
}
