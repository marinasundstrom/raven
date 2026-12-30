using System.Diagnostics;
using System.Reflection.Metadata;
using System.Reflection.PortableExecutable;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed partial class PdbSequencePointTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNet_AspNetMinimalApiProject_EmitsNonOverlappingSequencePointsForMainSource()
    {
        var repository = new DirectoryInfo(AppContext.BaseDirectory);
        while (repository is not null && !File.Exists(Path.Combine(repository.FullName, "Raven.sln")))
            repository = repository.Parent;

        var repoRoot = repository?.FullName ?? throw new DirectoryNotFoundException("Could not locate Raven.sln from the test directory.");
        var projectPath = Path.Combine(repoRoot, "samples", "projects", "aspnet-minimal-api", "AspNetMinimalApi.rvnproj");
        var sourcePath = Path.Combine(repoRoot, "samples", "projects", "aspnet-minimal-api", "src", "Program.rvn");
        var outputDirectory = Path.Combine(Path.GetTempPath(), "raven-sequence-point-integration", Guid.NewGuid().ToString("N"));

        Directory.CreateDirectory(outputDirectory);

        try
        {
            var compilerResult = RunCompiler(repoRoot, projectPath, outputDirectory, targetFramework: "net11.0");
            Assert.True(compilerResult.ExitCode == 0,
                $"Compiler failed ({compilerResult.ExitCode}).\n{compilerResult.StdOut}\n{compilerResult.StdErr}");

            var assemblyPath = Path.Combine(outputDirectory, "AspNetMinimalApi.dll");
            var pdbPath = Path.Combine(outputDirectory, "AspNetMinimalApi.pdb");
            Assert.True(File.Exists(assemblyPath), $"Expected emitted assembly at '{assemblyPath}'.");
            Assert.True(File.Exists(pdbPath), $"Expected emitted PDB at '{pdbPath}'.");

            AssertPdbHasNoOverlappingVisibleSequencePointsForDocument(assemblyPath, pdbPath, sourcePath);
        }
        finally
        {
            if (Directory.Exists(outputDirectory))
                Directory.Delete(outputDirectory, recursive: true);
        }
    }

    private static void AssertPdbHasNoOverlappingVisibleSequencePointsForDocument(
        string assemblyPath,
        string pdbPath,
        string sourcePath)
    {
        using var peReader = new PEReader(File.OpenRead(assemblyPath));
        var codeView = Assert.Single(peReader.ReadDebugDirectory(), entry => entry.Type == DebugDirectoryEntryType.CodeView);
        Assert.Equal(Path.GetFileName(pdbPath), peReader.ReadCodeViewDebugDirectoryData(codeView).Path);
        var metadataReader = peReader.GetMetadataReader();

        using var pdbProvider = MetadataReaderProvider.FromPortablePdbStream(File.OpenRead(pdbPath));
        var pdbReader = pdbProvider.GetMetadataReader();

        var normalizedSourcePath = Path.GetFullPath(sourcePath);
        var overlaps = new List<string>();
        var hasVisiblePoints = false;

        foreach (var methodHandle in metadataReader.MethodDefinitions)
        {
            var method = metadataReader.GetMethodDefinition(methodHandle);
            var type = metadataReader.GetTypeDefinition(method.GetDeclaringType());
            var methodName = $"{metadataReader.GetString(type.Name)}.{metadataReader.GetString(method.Name)}";

            var points = GetVisibleSequencePoints(pdbReader, methodHandle)
                .Where(p => !p.Document.IsNil)
                .Where(p => string.Equals(
                    Path.GetFullPath(pdbReader.GetString(pdbReader.GetDocument(p.Document).Name)),
                    normalizedSourcePath,
                    StringComparison.Ordinal))
                .OrderBy(static p => p.StartLine)
                .ThenBy(static p => p.StartColumn)
                .ThenBy(static p => p.EndLine)
                .ThenBy(static p => p.EndColumn)
                .ToArray();

            hasVisiblePoints |= points.Length > 0;
            for (var i = 1; i < points.Length; i++)
            {
                var previous = points[i - 1];
                var current = points[i];
                if (!StartsBefore(current.StartLine, current.StartColumn, previous.EndLine, previous.EndColumn))
                    continue;

                overlaps.Add(
                    $"{methodName}: {previous.StartLine}:{previous.StartColumn}-{previous.EndLine}:{previous.EndColumn} overlaps " +
                    $"{current.StartLine}:{current.StartColumn}-{current.EndLine}:{current.EndColumn}");
            }
        }

        Assert.True(hasVisiblePoints, $"No visible sequence points for {sourcePath}.");
        Assert.True(overlaps.Count == 0, "Unexpected overlapping sequence points:" + Environment.NewLine + string.Join(Environment.NewLine, overlaps));
    }

    private static (int ExitCode, string StdOut, string StdErr) RunCompiler(
        string repoRoot,
        string projectPath,
        string outputDirectory,
        string targetFramework)
    {
        // Use the compiler and dependencies of this test build, including isolated port builds.
        var compiler = Path.Combine(AppContext.BaseDirectory, "rvnc.dll");
        var dependencies = Path.ChangeExtension(typeof(PdbSequencePointTests).Assembly.Location, ".deps.json");
        var startInfo = new ProcessStartInfo("dotnet")
        {
            ArgumentList =
            {
                "exec", "--depsfile", dependencies, compiler, projectPath,
                "-o", outputDirectory, "--framework", targetFramework
            },
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            UseShellExecute = false,
            WorkingDirectory = repoRoot
        };

        using var process = Process.Start(startInfo) ?? throw new InvalidOperationException("Failed to start compiler process.");
        var stdoutTask = process.StandardOutput.ReadToEndAsync();
        var stderrTask = process.StandardError.ReadToEndAsync();
        const int timeoutMilliseconds = 180_000;

        if (!process.WaitForExit(timeoutMilliseconds))
        {
            try
            {
                process.Kill(entireProcessTree: true);
            }
            catch
            {
                // Ignore teardown failures.
            }

            var timedOutStdOut = stdoutTask.GetAwaiter().GetResult();
            var timedOutStdErr = stderrTask.GetAwaiter().GetResult();
            return (-1, timedOutStdOut, $"{timedOutStdErr}{Environment.NewLine}Timed out after {timeoutMilliseconds}ms.");
        }

        return (process.ExitCode, stdoutTask.GetAwaiter().GetResult(), stderrTask.GetAwaiter().GetResult());
    }
}
