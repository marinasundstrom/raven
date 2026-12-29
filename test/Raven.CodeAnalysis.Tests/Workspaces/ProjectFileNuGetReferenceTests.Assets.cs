using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

public sealed partial class ProjectFileNuGetReferenceTests
{
    private static readonly Lazy<MetadataReference[]> s_packageReferences = new(() =>
        TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion(TestTargetFramework.Default))
            .Where(File.Exists)
            .Select(MetadataReference.CreateFromFile)
            .ToArray());

    [Trait("Target", "DotNet")]
    [Theory]
    [InlineData("net11.0", "portable")]
    [InlineData("NET11.0", "portable")]
    [InlineData("net10.0", "runtime")]
    [InlineData("netnano1.0", "canonical")]
    public void AssetTargetMatchesFrameworkBeforeRuntimeFallback(string framework, string expected)
    {
        using var assets = System.Text.Json.JsonDocument.Parse("""
            {
              "net11.0/linux-x64": "runtime",
              "net10.0/osx-arm64": "runtime",
              ".NETnanoFramework,Version=v1.0/win-x86": "runtime",
              ".NETnanoFramework,Version=v1.0": "canonical",
              "net11.0": "portable"
            }
            """);
        Assert.Equal(expected, NuGetPackageResolver.FindTarget(assets.RootElement, framework).GetString());
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void ResolveReferencesFromAssets_PrefersPortableTargetOverEarlierRuntimeTarget()
    {
        var root = Directory.CreateTempSubdirectory();
        try
        {
            var assets = Path.Combine(root.FullName, "project.assets.json");
            var package = root.CreateSubdirectory("example");
            var path = Path.Combine(package.FullName, "Example.dll");
            File.Copy(typeof(object).Assembly.Location, path);
            File.WriteAllText(assets, """
                {
                  "targets": {
                    "net11.0/linux-x64": {},
                    "net11.0": { "Example/1.0": { "compile": { "Example.dll": {} } } }
                  },
                  "libraries": { "Example/1.0": { "path": "example" } }
                }
                """);

            var resolution = NuGetPackageResolver.ResolveReferencesFromAssets(assets, root.FullName, "net11.0");
            Assert.Equal(path, Assert.Single(resolution.MetadataReferences.OfType<PortableExecutableReference>()).FilePath);
        }
        finally
        {
            root.Delete(recursive: true);
        }
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void ResolveReferencesFromAssets_TransitiveRuntimeDependencyIsPrivateToMacro()
    {
        var root = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N"));
        var globalPackages = Path.Combine(root, "packages");
        var macroPackageRoot = Path.Combine(globalPackages, "fake.macro", "1.0.0");
        var dependencyPackageRoot = Path.Combine(
            globalPackages,
            "fake.macro.dependency",
            "1.0.0");
        var referenceAssemblyPath = Path.Combine(
            macroPackageRoot,
            "ref",
            TestTargetFramework.Default,
            "Fake.Macro.dll");
        var implementationAssemblyPath = Path.Combine(
            macroPackageRoot,
            "lib",
            TestTargetFramework.Default,
            "Fake.Macro.dll");
        var dependencyAssemblyPath = Path.Combine(
            dependencyPackageRoot,
            "lib",
            TestTargetFramework.Default,
            "Fake.Macro.Dependency.dll");
        var assetsPath = Path.Combine(root, "project.assets.json");

        Directory.CreateDirectory(Path.GetDirectoryName(referenceAssemblyPath)!);
        Directory.CreateDirectory(Path.GetDirectoryName(implementationAssemblyPath)!);
        Directory.CreateDirectory(Path.GetDirectoryName(dependencyAssemblyPath)!);
        File.WriteAllBytes(referenceAssemblyPath, EmitPackageReferenceAssembly("Fake.Macro"));
        File.WriteAllBytes(
            dependencyAssemblyPath,
            EmitPackageMacroDependencyAssembly());
        File.WriteAllBytes(
            implementationAssemblyPath,
            EmitPackageMacroAssembly(
                "Fake.Macro",
                "PackageMacroDependency.GetExpressionText()",
                MetadataReference.CreateFromFile(dependencyAssemblyPath)));
        File.WriteAllText(
            assetsPath,
            $$"""
            {
              "targets": {
                "{{TestTargetFramework.Default}}": {
                  "Fake.Macro/1.0.0": {
                    "type": "package",
                    "dependencies": {
                      "Fake.Macro.Dependency": "1.0.0"
                    },
                    "compile": {
                      "ref/{{TestTargetFramework.Default}}/Fake.Macro.dll": {}
                    },
                    "runtime": {
                      "lib/{{TestTargetFramework.Default}}/Fake.Macro.dll": {}
                    }
                  },
                  "Fake.Macro.Dependency/1.0.0": {
                    "type": "package",
                    "compile": {
                      "_._": {}
                    },
                    "runtime": {
                      "lib/{{TestTargetFramework.Default}}/Fake.Macro.Dependency.dll": {}
                    }
                  }
                }
              },
              "libraries": {
                "Fake.Macro/1.0.0": {
                  "type": "package",
                  "path": "fake.macro/1.0.0"
                },
                "Fake.Macro.Dependency/1.0.0": {
                  "type": "package",
                  "path": "fake.macro.dependency/1.0.0"
                }
              },
              "project": {
                "frameworks": {
                  "{{TestTargetFramework.Default}}": {}
                }
              }
            }
            """);

        try
        {
            var resolution = NuGetPackageResolver.ResolveReferencesFromAssets(
                assetsPath,
                globalPackages,
                TestTargetFramework.Default);

            var metadataReference = Assert.Single(
                resolution.MetadataReferences.OfType<PortableExecutableReference>());
            Assert.Equal(
                Path.GetFullPath(referenceAssemblyPath),
                metadataReference.FilePath);
            var macroReference = Assert.Single(resolution.MacroReferences);
            Assert.Equal(
                Path.GetFullPath(implementationAssemblyPath),
                macroReference.Display);

            var compilation = Compilation.Create(
                    "Consumer",
                    new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
                .AddSyntaxTrees(SyntaxTree.ParseText(
                    "func Main() -> int => packageAnswer!{ }"))
                .AddReferences(s_packageReferences.Value)
                .AddReferences(resolution.MetadataReferences.ToArray())
                .AddMacroReferences(resolution.MacroReferences.ToArray());

            Assert.DoesNotContain(
                compilation.GetDiagnostics(),
                static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        }
        finally
        {
            Directory.Delete(root, recursive: true);
        }
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void ResolveReferencesFromAssets_ExposesNuGetAnalyzerAssets()
    {
        var root = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N"));
        var globalPackages = Path.Combine(root, "packages");
        var analyzerAssemblyPath = Path.Combine(
            globalPackages,
            "fake.analyzers",
            "1.0.0",
            "analyzers",
            "dotnet",
            "Fake.Analyzers.dll");
        var assetsPath = Path.Combine(root, "project.assets.json");

        Directory.CreateDirectory(Path.GetDirectoryName(analyzerAssemblyPath)!);
        File.Copy(typeof(object).Assembly.Location, analyzerAssemblyPath);
        File.WriteAllText(
            assetsPath,
            $$"""
            {
              "targets": {
                "{{TestTargetFramework.Default}}": {
                  "Fake.Analyzers/1.0.0": {
                    "type": "package"
                  }
                }
              },
              "libraries": {
                "Fake.Analyzers/1.0.0": {
                  "type": "package",
                  "path": "fake.analyzers/1.0.0",
                  "files": [
                    "analyzers/dotnet/Fake.Analyzers.dll",
                    "analyzers/dotnet/Fake.Analyzers.pdb"
                  ]
                }
              },
              "project": {
                "frameworks": {
                  "{{TestTargetFramework.Default}}": {
                    "dependencies": {
                      "Fake.Analyzers": {
                        "target": "Package",
                        "version": "[1.0.0, )"
                      }
                    }
                  }
                }
              }
            }
            """);

        try
        {
            var resolution = NuGetPackageResolver.ResolveReferencesFromAssets(
                assetsPath,
                globalPackages,
                TestTargetFramework.Default);

            Assert.Equal(
                Path.GetFullPath(analyzerAssemblyPath),
                Assert.Single(resolution.AnalyzerReferencePaths));
        }
        finally
        {
            Directory.Delete(root, recursive: true);
        }
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void ResolveReferencesFromAssets_NanoFrameworkAcceptsCanonicalFrameworkName()
    {
        var root = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N"));
        var globalPackages = Path.Combine(root, "packages");
        var packageAssemblyPath = Path.Combine(
            globalPackages,
            "fake.nanoframework.corelibrary",
            "1.0.0",
            "lib",
            "netnano1.0",
            "mscorlib.dll");
        var assetsPath = Path.Combine(root, "project.assets.json");

        Directory.CreateDirectory(Path.GetDirectoryName(packageAssemblyPath)!);
        File.Copy(typeof(object).Assembly.Location, packageAssemblyPath);
        File.WriteAllText(assetsPath, """
            {
              "targets": {
                ".NETnanoFramework,Version=v1.0": {
                  "Fake.nanoFramework.CoreLibrary/1.0.0": {
                    "type": "package",
                    "compile": {
                      "lib/netnano1.0/mscorlib.dll": {}
                    }
                  }
                }
              },
              "libraries": {
                "Fake.nanoFramework.CoreLibrary/1.0.0": {
                  "type": "package",
                  "path": "fake.nanoframework.corelibrary/1.0.0"
                }
              },
              "project": {
                "frameworks": {
                  "netnano1.0": {}
                }
              }
            }
            """);

        try
        {
            var resolution = NuGetPackageResolver.ResolveReferencesFromAssets(
                assetsPath,
                globalPackages,
                "netnano1.0");

            var reference = Assert.Single(
                resolution.MetadataReferences.OfType<PortableExecutableReference>());
            Assert.Equal(Path.GetFullPath(packageAssemblyPath), reference.FilePath);
        }
        finally
        {
            Directory.Delete(root, recursive: true);
        }
    }

    private static byte[] EmitPackageMacroAssembly(
        string? assemblyName = null,
        string expressionText = "\"42\"",
        MetadataReference? additionalReference = null)
    {
        var macroTree = SyntaxTree.ParseText($$"""
            import Raven.CodeAnalysis.Macros.*

            [assembly: RavenCompilerPlugin(typeof(PackageAnswerMacro))]

            class PackageAnswerMacro : IMacroDefinition {
                val Name: string => "packageAnswer"
                val Kind: MacroKind => MacroKind.Freestanding

                func Expand(context: TokenTreeMacroContext) -> FreestandingMacroExpansionResult
                    => FreestandingMacroExpansionResult.FromExpression(
                        Raven.CodeAnalysis.Syntax.SyntaxFactory.ParseExpression({{expressionText}}))
            }
            """);
        var codeAnalysisReference = MetadataReference.CreateFromFile(typeof(IMacroDefinition).Assembly.Location);
        MetadataReference[] references = additionalReference is null
            ? [.. s_packageReferences.Value, codeAnalysisReference]
            : new[] { additionalReference }
                .Concat(s_packageReferences.Value)
                .Append(codeAnalysisReference)
                .ToArray();
        var macroCompilation = Compilation.Create(
                assemblyName ?? $"PackageMacros_{Guid.NewGuid():N}",
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(macroTree)
            .AddReferences(references);

        using var image = new MemoryStream();
        var emitResult = macroCompilation.Emit(image);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));
        return image.ToArray();
    }

    private static byte[] EmitPackageMacroDependencyAssembly()
    {
        var compilation = Compilation.Create(
                "Fake.Macro.Dependency",
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText("""
                public class PackageMacroDependency {
                    public static func GetExpressionText() -> string => "42"
                }
                """))
            .AddReferences(s_packageReferences.Value);

        using var image = new MemoryStream();
        var emitResult = compilation.Emit(image);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));
        return image.ToArray();
    }

    private static byte[] EmitPackageReferenceAssembly(string assemblyName)
    {
        var compilation = Compilation.Create(
                assemblyName,
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText("class PackageReferenceMarker {}"))
            .AddReferences(s_packageReferences.Value);

        using var image = new MemoryStream();
        var emitResult = compilation.Emit(image);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));
        return image.ToArray();
    }
}
