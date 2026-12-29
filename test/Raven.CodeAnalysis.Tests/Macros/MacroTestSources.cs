using System.IO;

namespace Raven.CodeAnalysis.Tests.Macros;

internal static class MacroTestSources
{
    internal static string ProjectDirectory { get; } = Path.Combine(TestRepository.Root, "samples", "projects");
}
