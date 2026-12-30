using System;
using System.IO;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

internal static class MatchTestProgram
{
    internal static TestAssemblyLoader.LoadedAssembly EmitLibrary(string code, string assemblyName)
        => Emit(code, assemblyName, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

    internal static string EmitAndRun(
        string code,
        string assemblyName,
        OptimizationLevel optimizationLevel = OptimizationLevel.Debug)
    {
        var options = new CompilationOptions(OutputKind.ConsoleApplication, optimizationLevel: optimizationLevel);
        using var loaded = Emit(code, assemblyName, options);
        var entryPoint = loaded.Assembly.EntryPoint;
        Assert.NotNull(entryPoint);
        object?[]? arguments = entryPoint!.GetParameters().Length switch
        {
            0 => null,
            1 => [Array.Empty<string>()],
            _ => throw new InvalidOperationException("Unexpected entry point signature."),
        };

        var originalOut = Console.Out;
        using var writer = new StringWriter();
        try
        {
            Console.SetOut(writer);
            entryPoint.Invoke(null, arguments);
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        return writer.ToString().ReplaceLineEndings("\n").TrimEnd('\n');
    }

    private static TestAssemblyLoader.LoadedAssembly Emit(string code, string assemblyName, CompilationOptions options)
    {
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create(assemblyName, options)
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        return TestAssemblyLoader.LoadFromStream(peStream, references);
    }
}
