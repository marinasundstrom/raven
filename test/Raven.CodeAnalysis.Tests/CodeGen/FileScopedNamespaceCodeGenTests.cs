using System;
using System.IO;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class FileScopedNamespaceCodeGenTests
{
    [Theory]
    [InlineData("")]
    [InlineData("namespace Samples;")]
    public void ExecutableStatementsKeepSourceOrderAndSkipLocalFunctions(string header)
    {
        var root = SyntaxTree.ParseText($$"""
            {{header}}
            let first = 1
            func Next(value: int) -> int => value + 1
            let second = Next(first)
            """).GetRoot();

        var statements = TopLevelEmission.Statements(root);
        Assert.Collection(statements,
            first => Assert.Equal("let first = 1", first.ToString().Trim()),
            second => Assert.Equal("let second = Next(first)", second.ToString().Trim()));
    }

    [Fact]
    public void FileScopedNamespace_GlobalStatements_EmitInMain()
    {
        var code = """
namespace Samples

import System.Console.*

WriteLine("One")
WriteLine("Two")
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create(
                "script",
                new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var entryPoint = assembly.EntryPoint!;
        Assert.Equal("Samples.Program", entryPoint.DeclaringType!.FullName);

        var originalOut = Console.Out;
        using var writer = new StringWriter();

        try
        {
            Console.SetOut(writer);

            var parameters = entryPoint.GetParameters().Length == 0
                ? null
                : new object?[] { Array.Empty<string>() };

            entryPoint.Invoke(null, parameters);
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        var output = writer.ToString()
            .Split(Environment.NewLine, StringSplitOptions.RemoveEmptyEntries);

        Assert.Equal(new[] { "One", "Two" }, output);
    }
}
