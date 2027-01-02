#if NEOCLR_METADATA
using NeoCLR.Metadata.Experimental;
using NeoCLR.Metadata.Experimental.Model;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.NeoClr;
using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

using MetadataReference = Raven.CodeAnalysis.MetadataReference;

namespace Raven;

// Explicit experimental command: keep the bounded native backend separate from the
// default CLI emitter and its project/publish/runtime artifact policies.
internal static class NeoClrCommand
{
    private static void ReportDiagnostic(Diagnostic diagnostic)
    {
        var span = diagnostic.Location.GetLineSpan();
        var prefix = string.IsNullOrEmpty(span.Path) ? "" : $"{span.Path}({span.StartLinePosition.Line + 1},{span.StartLinePosition.Character + 1}): ";
        Console.Error.WriteLine(prefix + diagnostic);
    }

    private static int RunProject(string[] args, bool buildReferences = true)
    {
        try
        {
            var separator = Array.IndexOf(args, "--");
            var applicationArguments = separator < 0 ? [] : args[(separator + 1)..];
            if (separator >= 0)
            {
                args = args[..separator];
                if (!args.Skip(2).Contains("--run"))
                    throw new ArgumentException("Application arguments require --run.");
            }
            var execution = "interpreter";
            var executionIndex = Array.IndexOf(args, "--execution", 2);
            if (executionIndex >= 0)
            {
                if (executionIndex + 1 >= args.Length || args[executionIndex + 1] is not ("jit" or "interpreter") ||
                    !args.Contains("--run"))
                    throw new ArgumentException("--execution requires jit or interpreter and --run.");
                execution = args[executionIndex + 1];
                args = args.Take(executionIndex).Concat(args.Skip(executionIndex + 2)).ToArray();
            }
            string? libraryDirectory = null;
            var libraryIndex = Array.IndexOf(args, "--suite-library", 2);
            if (libraryIndex >= 0)
            {
                if (args.Length != 4 || libraryIndex != 2)
                    throw new ArgumentException("--suite-library requires a dedicated build directory.");
                libraryDirectory = Path.GetFullPath(args[3]);
                args = args[..2];
            }
            var prebuiltCount = args.Skip(2).Count(argument => argument == "--no-build-references");
            if (prebuiltCount > 1) throw new ArgumentException("Specify --no-build-references once.");
            if (prebuiltCount == 1)
            {
                buildReferences = false;
                args = args.Where((argument, index) => index < 2 || argument != "--no-build-references").ToArray();
            }
            if (args.Length is not (2 or 4) || (args.Length == 4 && args[2] != "--run"))
                throw new ArgumentException("Usage: rvnc neoclr --project <App.rvnproj|raven.toml> [--no-build-references] [--run /path/to/neoclr [--execution jit|interpreter] [-- <app-argument>...]]");
            var projectPath = Path.GetFullPath(args[1]);
            var provider = new NeoClrProjectMetadataProvider();
            var service = new RavenProjectSystemService(
                RavenProjectConventions.Default, false, null, null, compilerSupportReferencePaths: [typeof(Compilation).Assembly.Location], metadataProvider: provider);
            if (buildReferences)
                foreach (var dependency in service.GetMetadataProjectBuildOrder(projectPath).Where(path => path != projectPath))
                    if (RunProject(["--project", dependency], buildReferences: false) != 0) return 1;
            // The test runner builds before launching its own host. Direct --run
            // also needs validated launch configuration, so it takes the full path.
            (RavenWorkspace Workspace, Project Project) OpenProject()
            {
                var workspace = RavenWorkspace.Create(projectSystemService: service);
                var id = workspace.OpenProject(projectPath);
                return (workspace, workspace.CurrentSolution.GetProject(id)!);
            }

            var testBuild = args.Length == 2 && Environment.GetEnvironmentVariable("NEO_TEST_BUILD") == "1";
            (RavenWorkspace Workspace, Project Project)? loaded = testBuild ? null : OpenProject();
            var name = loaded?.Project.AssemblyName ?? service.GetEvaluatedProject(projectPath).AssemblyName;
            var normalOutput = provider.GetOutputPath(projectPath, name);
            var expectedOutput = libraryDirectory is null ? normalOutput : Path.Combine(libraryDirectory, name + ".dll");
            if (libraryDirectory is not null && string.Equals(expectedOutput, normalOutput,
                    OperatingSystem.IsWindows() ? StringComparison.OrdinalIgnoreCase : StringComparison.Ordinal))
                throw new ArgumentException("The test library needs a separate output directory.");
            Func<int>? launch = null;
            using var buildGate = new Mutex(false, NeoClrBuildReceipt.MutexName(expectedOutput));
            try { buildGate.WaitOne(); }
            catch (AbandonedMutexException) { }
            try
            {
                var preflight = testBuild ? NeoClrProjectPreflight.TryPrepare(service, projectPath, expectedOutput) : null;
                if (preflight?.IsCurrent() == true)
                {
                    if (Environment.GetEnvironmentVariable("NEO_TRACE_BUILD") == "1")
                        Console.Error.WriteLine("Reused verified test build before opening workspace.");
                    WriteBuildOutput(expectedOutput);
                    return 0;
                }
                var (workspace, project) = loaded ?? OpenProject();
                if (libraryDirectory is not null)
                    project = project.WithCompilationOptions(project.CompilationOptions!.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
                if (args.Length == 4 && project.CompilationOptions?.OutputKind == OutputKind.DynamicallyLinkedLibrary)
                    throw new InvalidDataException("Cannot run a library project.");
                var config = provider.GetConfiguration(projectPath);
                var output = libraryDirectory is null ? provider.GetOutputPath(projectPath, project.AssemblyName!)
                    : Path.Combine(libraryDirectory, project.AssemblyName! + ".dll");
                if (output != expectedOutput) throw new IOException("Project output changed during build. Retry the build.");
                var xmlOutput = project.DocumentationOptions?.GenerateXmlDocumentation == true
                    ? Path.GetFullPath((libraryDirectory is null ? project.DocumentationOptions.XmlDocumentationFile : null) ?? Path.ChangeExtension(output, ".xml"), Path.GetDirectoryName(projectPath)!) : null;
                var markdownOutput = project.DocumentationOptions?.GenerateMarkdownDocumentation == true
                    ? Path.GetFullPath((libraryDirectory is null ? project.DocumentationOptions.MarkdownDocumentationOutputPath : null) ?? Path.ChangeExtension(output, ".docs"), Path.GetDirectoryName(projectPath)!) : null;
                var metadataInputs = service.GetMetadataInputPaths(projectPath);
                var stageDependencies = (libraryDirectory is not null || project.CompilationOptions?.OutputKind != OutputKind.DynamicallyLinkedLibrary) &&
                    config.Catalog.NativeCore is not null && config.OutputFormat == NeoClrOutputFormat.Native;
                var runtimeReferences = config.ReferencePaths;
                bool canReuse = true;
                if (stageDependencies)
                {
                    try { runtimeReferences = NeoClrAppDependencies.Resolve(output, config, stage: false); }
                    catch (InvalidDataException)
                    {
                        // Let emission report earlier source diagnostics before staging rejects this layout.
                        canReuse = false;
                    }
                }
                var generatedCompilation = project.GeneratorReferences.Count == 0 ? null : workspace.GetCompilation(project);
                var receipt = canReuse ? NeoClrBuildReceipt.Create(project, service, metadataInputs, config, output,
                    runtimeReferences, stageDependencies, xmlOutput, markdownOutput, generatedCompilation) : null;
                if (receipt?.IsCurrent() != true)
                {
                    if (EmitProject(generatedCompilation ?? workspace.GetCompilation(project), project, config, output, metadataInputs,
                        stageDependencies, xmlOutput, markdownOutput, out var reportedDiagnostics) != 0) return 1;
                    if (generatedCompilation is null || !reportedDiagnostics)
                        receipt?.Save();
                }
                if (preflight is not null && receipt?.IsCurrent() == true)
                {
                    var current = NeoClrProjectPreflight.TryPrepare(service, projectPath, output);
                    if (current?.Inputs == preflight.Inputs && NeoClrProjectPreflight.MatchesBoundInputs(project, config))
                        current.Save();
                }
                WriteBuildOutput(output);
                if (args.Length != 2)
                    launch = () => Launch(args[3], output, execution, project, config, runtimeReferences, applicationArguments);
            }
            finally
            {
                buildGate.ReleaseMutex();
            }
            return launch?.Invoke() ?? 0;
        }
        catch (Exception error) when (error is ArgumentException or IOException or InvalidDataException or
            UnauthorizedAccessException or BadImageFormatException or NotSupportedException or InvalidOperationException)
        {
            Console.Error.WriteLine("neoCLR project: " + error.Message);
            return 1;
        }
    }

    private static void WriteBuildOutput(string output)
    {
        var managedLabel = !Console.IsOutputRedirected ||
            Environment.GetEnvironmentVariable("NEO_BUILD_OUTPUT_LABEL") == "managed";
        Console.WriteLine((managedLabel ? "Build output: " : "Native build output: ") + output);
    }

    private static int EmitProject(Compilation compilation, Project project, NeoClrProjectConfiguration config,
        string output, IReadOnlyList<string> metadataInputs, bool stageDependencies, string? xmlOutput, string? markdownOutput,
        out bool reportedDiagnostics)
    {
        reportedDiagnostics = false;
        config.Validate(compilation);
        // Bind complete method bodies before analyzers inspect individual operations.
        var diagnostics = compilation.GetDiagnostics();
        var unusedResults = new UnusedExpressionResultAnalyzer();
        if (compilation.Options.RunAnalyzers &&
            !AnalyzerOptionUtilities.IsAnalyzerDisabled(unusedResults.GetType(), compilation.Options.DisabledAnalyzers))
        {
            var hasErrors = false;
            foreach (var diagnostic in unusedResults.Analyze(compilation))
            {
                if (compilation.ApplyCompilationOptions(diagnostic, false) is not { } effective)
                    continue;
                reportedDiagnostics = true;
                ReportDiagnostic(effective);
                hasErrors |= effective.Severity == DiagnosticSeverity.Error;
            }
            if (hasErrors)
                return 1;
        }
        using var image = new MemoryStream();
        var result = compilation.Emit(image, null, diagnostics, new EmitOptions().WithBackend(config.CreateEmissionBackend(project.AssemblyName!))
            .WithManifestResources(project.EmbeddedResources.Select(static resource => resource.ToResourceDescription())));
        foreach (var diagnostic in result.Diagnostics)
        {
            reportedDiagnostics = true;
            ReportDiagnostic(diagnostic);
        }
        if (!result.Success) return 1;
        if (project.Documents.Any(d => string.Equals(d.FilePath, output, StringComparison.OrdinalIgnoreCase)) ||
            metadataInputs.Contains(output, StringComparer.OrdinalIgnoreCase))
            throw new InvalidDataException("Native output must differ from project inputs.");
        Directory.CreateDirectory(Path.GetDirectoryName(output)!);
        var temporary = output + "." + Guid.NewGuid().ToString("N") + ".tmp";
        var temporaryXml = temporary + ".xml";
        var temporaryMarkdown = temporary + ".docs";
        var protectedPaths = metadataInputs
            .Concat(project.Documents.Select(d => d.FilePath).OfType<string>())
            .Append(project.FilePath!).Append(output).ToArray();
        if (xmlOutput is not null && protectedPaths.Contains(xmlOutput, StringComparer.OrdinalIgnoreCase))
            throw new InvalidDataException("Documentation output must differ from native project inputs and assembly output.");
        try
        {
            if (xmlOutput is not null)
                DocumentationEmitter.WriteDocumentation(compilation, DocumentationFormat.Xml,
                    temporaryXml, project.DocumentationOptions!.GenerateXmlDocumentationFromMarkdownComments);
            if (markdownOutput is not null)
            {
                if (!markdownOutput.EndsWith(".docs", StringComparison.OrdinalIgnoreCase) ||
                    protectedPaths.Append(xmlOutput ?? output).Any(path =>
                        string.Equals(path, markdownOutput, StringComparison.OrdinalIgnoreCase) ||
                        path.StartsWith(markdownOutput + Path.DirectorySeparatorChar, StringComparison.OrdinalIgnoreCase)))
                    throw new InvalidDataException("Native Markdown output must be a dedicated .docs directory outside source inputs.");
                DocumentationEmitter.WriteDocumentation(compilation, DocumentationFormat.Markdown, temporaryMarkdown);
                Raven.CodeAnalysis.Documentation.DocumentationDeclarationMap.Write(compilation, temporaryMarkdown, image.GetBuffer().AsSpan(0, checked((int)image.Length)));
            }
            File.WriteAllBytes(temporary, image.ToArray());
            if (xmlOutput is not null)
            {
                Directory.CreateDirectory(Path.GetDirectoryName(xmlOutput)!);
                File.Move(temporaryXml, xmlOutput, true);
            }
            if (markdownOutput is not null)
            {
                Directory.CreateDirectory(Path.GetDirectoryName(markdownOutput)!);
                if (Directory.Exists(markdownOutput)) Directory.Delete(markdownOutput, true);
                Directory.Move(temporaryMarkdown, markdownOutput);
            }
            if (stageDependencies) NeoClrAppDependencies.Resolve(output, config, stage: true);
            File.Move(temporary, output, true);
        }
        finally
        {
            if (File.Exists(temporary)) File.Delete(temporary);
            if (File.Exists(temporaryXml)) File.Delete(temporaryXml);
            if (Directory.Exists(temporaryMarkdown)) Directory.Delete(temporaryMarkdown, true);
        }
        return 0;
    }

    private static int Launch(string host, string output, string execution, Project project,
        NeoClrProjectConfiguration config, IReadOnlyList<string> runtimeReferences, string[] applicationArguments)
    {
        var start = new System.Diagnostics.ProcessStartInfo(Path.GetFullPath(host)) { UseShellExecute = false };
        start.ArgumentList.Add("run"); start.ArgumentList.Add(output);
        if (project.CompilationOptions?.TargetPlatform == TargetPlatform.NeoCLR)
        { start.ArgumentList.Add("--execution"); start.ArgumentList.Add(execution); }
        if (config.RuntimeSeedPath is { } seed) { start.ArgumentList.Add("--system"); start.ArgumentList.Add(seed); }
        foreach (var path in runtimeReferences) { start.ArgumentList.Add("--module"); start.ArgumentList.Add(path); }
        if (config.ObjectRootPath is { } objectRoot) { start.ArgumentList.Add("--object-root"); start.ArgumentList.Add(objectRoot); }
        if (applicationArguments.Length > 0)
        {
            start.ArgumentList.Add("--");
            foreach (var argument in applicationArguments)
                start.ArgumentList.Add(argument);
        }
        using var process = System.Diagnostics.Process.Start(start)!;
        process.WaitForExit();
        return process.ExitCode;
    }

    internal static int Run(string[] args)
    {
        if (args.Length > 0 && args[0] == "--project") return RunProject(args);
        if (args.Length == 1 && args[0] is "--help" or "-h")
        {
            Console.WriteLine("rvnc neoclr [-o output.dll] [--library] [--core-reference NeoCLR.CoreProbe.dll] [--reference library.dll] source.rvn ...");
            Console.WriteLine("Optional --native-core-reference Core.dll selects native-only core semantics instead of --core-reference; runtime seeds remain execution inputs. Project mode selects it with RavenNeoClrNativeCoreReference.");
            Console.WriteLine("Optional --runtime-seed System.neox binds the explicitly selected CLI core bootstrap to retained runtime services; it imports no additional symbols.");
            Console.WriteLine("Experimental --runtime-async-poc <helper-type> lowers async methods to retained bodies; interpreter POC only, with an explicit matched provider.");
            Console.WriteLine("Optional --async-library <assembly-name> selects neoCLR Task/builder symbols from an explicit --reference. Async neoIL emission is experimental.");
            Console.WriteLine("Optional --source-object-root selects this library's System.Object; requires --library and --core-reference. Use --object-library for an explicitly referenced root; neoIL emission remains capability-checked.");
            Console.WriteLine("Optional --bootstrap-intrinsics authorizes checked storage from the explicitly selected --core-reference.");
            Console.WriteLine("Optional --bootstrap-ownership manifest.json selects source-library ownership and iteration contracts.");
            Console.WriteLine("Optional --extended-cli selects bounded CLI-authoritative persistence for direct source compilation; unsupported metadata fails without output.");
            Console.WriteLine("Experimental PE/#Neo output. References are imported directly from supported neoCLR metadata.");
            Console.WriteLine("Legacy bridge: --system-symbols System.neox --system-method System.Math.Min/2 (repeat explicit selections).");
            Console.WriteLine("Static Int32 callable view only; not a complete core-library import. Run with the matching --system assembly.");
            Console.WriteLine("Native references require --core-reference; without references the legacy host primitive bootstrap remains available.");
            Console.WriteLine("Native projects: rvnc neoclr --project <App.rvnproj|raven.toml> [--run /path/to/neoclr [-- <app-argument>...]]. No publish, PDB or managed execution support.");
            return 0;
        }
        string? projectionPath = null;
        try
        {
            var sources = new List<string>();
            var referencePaths = new List<string>();
            string? output = null;
            var library = false;
            var extendedCli = false;
            var nativeCore = false;
            var bootstrapIntrinsics = false;
            var sourceObjectRoot = false;
            string? runtimeAsyncHelper = null;
            string? systemPath = null;
            string? runtimeSeedPath = null;
            string? corePath = null;
            string? asyncAssembly = null;
            string? objectAssembly = null;
            BootstrapOwnershipManifest? ownership = null;
            var systemMethods = new List<string>();
            for (var i = 0; i < args.Length; i++)
            {
                switch (args[i])
                {
                    case "-o":
                        if (output is not null || ++i == args.Length) throw new ArgumentException("Specify -o once with an output path.");
                        output = Path.GetFullPath(args[i]);
                        break;
                    case "--bootstrap-ownership":
                        if (ownership is not null || ++i == args.Length) throw new ArgumentException("Specify --bootstrap-ownership once with a manifest path.");
                        ownership = BootstrapOwnershipManifest.Read(args[i]);
                        break;
                    case "--source-object-root":
                        if (sourceObjectRoot) throw new ArgumentException("Specify --source-object-root once.");
                        sourceObjectRoot = true;
                        break;
                    case "--bootstrap-intrinsics":
                        if (bootstrapIntrinsics) throw new ArgumentException("Specify --bootstrap-intrinsics once.");
                        bootstrapIntrinsics = true;
                        break;
                    case "--runtime-seed":
                        if (runtimeSeedPath is not null || ++i == args.Length) throw new ArgumentException("Specify --runtime-seed once with an explicit native System path.");
                        runtimeSeedPath = Path.GetFullPath(args[i]);
                        break;
                    case "--object-library":
                        if (objectAssembly is not null || ++i == args.Length || string.IsNullOrWhiteSpace(args[i]) || args[i].StartsWith('-'))
                            throw new ArgumentException("Specify --object-library once with a registered native assembly name.");
                        objectAssembly = args[i];
                        break;
                    case "--runtime-async-poc":
                        if (runtimeAsyncHelper is not null || ++i == args.Length || string.IsNullOrWhiteSpace(args[i]) || args[i].StartsWith('-'))
                            throw new ArgumentException("Specify --runtime-async-poc once with an explicit helper type name.");
                        runtimeAsyncHelper = args[i];
                        break;
                    case "--async-library":
                        if (asyncAssembly is not null || ++i == args.Length || string.IsNullOrWhiteSpace(args[i]) || args[i].StartsWith('-'))
                            throw new ArgumentException("Specify --async-library once with a registered native assembly name.");
                        asyncAssembly = args[i];
                        break;
                    case "--native-core-reference":
                        if (corePath is not null || ++i == args.Length || args[i].StartsWith('-'))
                            throw new ArgumentException("Specify exactly one core selection with a path: --core-reference or --native-core-reference.");
                        corePath = Path.GetFullPath(args[i]);
                        nativeCore = true;
                        break;
                    case "--core-reference":
                        if (corePath is not null || ++i == args.Length) throw new ArgumentException("Specify --core-reference once with a CLI primitive core path.");
                        corePath = Path.GetFullPath(args[i]);
                        break;
                    case "--reference":
                        if (++i == args.Length) throw new ArgumentException("--reference requires a native assembly path.");
                        referencePaths.Add(Path.GetFullPath(args[i]));
                        break;
                    case "--system-symbols":
                        if (systemPath is not null || ++i == args.Length) throw new ArgumentException("Specify --system-symbols once with a native System path.");
                        systemPath = Path.GetFullPath(args[i]);
                        break;
                    case "--system-method":
                        if (++i == args.Length) throw new ArgumentException("--system-method requires Qualified.Name/Int32-arity.");
                        systemMethods.Add(args[i]);
                        break;
                    case "--extended-cli":
                        if (extendedCli) throw new ArgumentException("Specify --extended-cli once.");
                        extendedCli = true;
                        break;
                    case "--library":
                        if (library) throw new ArgumentException("Specify --library once.");
                        library = true;
                        break;
                    default:
                        if (args[i].StartsWith('-')) throw new ArgumentException("Unknown native compiler option: " + args[i]);
                        sources.Add(Path.GetFullPath(args[i]));
                        break;
                }
            }
            if (nativeCore && (runtimeSeedPath is not null || systemPath is not null || systemMethods.Count != 0 ||
                bootstrapIntrinsics || sourceObjectRoot || ownership is not null))
                throw new ArgumentException("--native-core-reference cannot use CLI bootstrap, source-root or ownership-manifest options; select runtime seeds at execution time.");
            if (sources.Count == 0) throw new ArgumentException("Provide at least one Raven source file.");
            output ??= Path.ChangeExtension(sources[0], ".dll");
            if (File.Exists(output)) throw new IOException("Output already exists: " + output);
            if (sources.Concat(referencePaths).Contains(output, StringComparer.OrdinalIgnoreCase))
                throw new ArgumentException("Output must differ from every input path.");
            if (sources.Distinct(StringComparer.OrdinalIgnoreCase).Count() != sources.Count ||
                referencePaths.Distinct(StringComparer.OrdinalIgnoreCase).Count() != referencePaths.Count)
                throw new ArgumentException("Duplicate input path.");
            if (runtimeSeedPath is not null && (corePath is null || systemPath is not null || string.Equals(runtimeSeedPath, output, StringComparison.OrdinalIgnoreCase)))
                throw new ArgumentException("--runtime-seed requires --core-reference, a distinct output and no legacy --system-symbols selection.");
            if (runtimeAsyncHelper is not null && asyncAssembly is null)
                throw new ArgumentException("--runtime-async-poc requires --async-library.");
            if (asyncAssembly is not null && corePath is null)
                throw new ArgumentException("--async-library requires an explicit --core-reference.");
            if (objectAssembly is not null && (corePath is null || sourceObjectRoot || systemPath is not null))
                throw new ArgumentException("--object-library requires --core-reference and cannot be combined with source or legacy Object ownership.");
            if (sourceObjectRoot && (corePath is null || !library || systemPath is not null))
                throw new ArgumentException("--source-object-root requires --library, --core-reference and no legacy --system-symbols selection.");
            if (bootstrapIntrinsics && corePath is null)
                throw new ArgumentException("--bootstrap-intrinsics requires an explicit --core-reference.");
            if (referencePaths.Count > 0 && corePath is null)
                throw new ArgumentException("Direct native references require --core-reference NeoCLR.CoreProbe.dll.");
            if (corePath is not null && string.Equals(corePath, output, StringComparison.OrdinalIgnoreCase))
                throw new ArgumentException("Output must differ from the primitive core input.");
            var name = Path.GetFileNameWithoutExtension(output);
            var catalog = corePath is null ? null : nativeCore
                ? NeoClrReferenceCatalog.ReadNative(corePath, referencePaths)
                : NeoClrReferenceCatalog.Read(corePath, referencePaths, runtimeSeedPath);
            catalog?.ValidateSourceOwnership(ownership?.Libraries.SelectMany(library => library.Types) ?? []);
            var host = typeof(object).Assembly.GetName();
            var core = catalog?.CoreIdentity ?? new AssemblyIdentity(host.Name!, host.Version!, host.CultureName ?? "", Convert.ToHexString(host.GetPublicKeyToken() ?? []));
            MetadataReference console = catalog?.CoreReference ?? MetadataReference.CreateFromFile(typeof(Console).Assembly.Location);
            var references = catalog?.References.ToList() ?? new List<MetadataReference> {
                MetadataReference.CreateFromFile(typeof(object).Assembly.Location), console,
                MetadataReference.CreateFromFile(System.Reflection.Assembly.Load("System.Runtime").Location)
            };
            MetadataReference? bootstrapReference = bootstrapIntrinsics ? catalog!.Bootstrap.Reference : null;
            var dependencies = catalog?.Dependencies.ToList() ?? [];
            NeoClrSystemSymbols? systemSymbols = null;
            if ((systemPath is null) != (systemMethods.Count == 0)) throw new ArgumentException("Use --system-symbols with explicit --system-method selections.");
            if (systemPath is not null)
            {
                // Host facades can forward System.Math back to host implementations.
                // This partial native mode retains only the primitive core bootstrap.
                if (corePath is null) references.RemoveRange(1, 2);
                if (new FileInfo(systemPath).Length > 8 * 1024 * 1024) throw new InvalidDataException("System image exceeds 8 MiB.");
                var system = NativeLibraryDefinition.ReadAssembly(File.ReadAllBytes(systemPath));
                if (system.ModuleName != "System") throw new InvalidDataException("System symbol input must declare module System.");
                var selected = new List<NativeFunctionDefinition>();
                foreach (var selection in systemMethods)
                {
                    var split = selection.LastIndexOf('/');
                    if (split <= 0 || !int.TryParse(selection[(split + 1)..], out var count) || count is < 0 or > 256)
                        throw new ArgumentException("Invalid System method selection: " + selection);
                    var matches = system.Functions.Where(f => f.Name == selection[..split] && f.TryGetStaticInt32Signature(out var arity) && arity == count).ToArray();
                    if (matches.Length != 1) throw new InvalidDataException("Unsupported, missing or ambiguous native System callable: " + selection);
                    selected.Add(matches[0]);
                }
                var identity = new AssemblyIdentity("NeoCLR.System.StaticView", new Version(1, 0, 0, 0));
                var projection = system.CreateStaticInt32ReferenceAssembly(identity, core, selected);
                projectionPath = Path.GetTempFileName();
                File.WriteAllBytes(projectionPath, projection);
                var reference = MetadataReference.CreateFromFile(projectionPath);
                references.Add(reference);
                systemSymbols = new(reference, identity.Name, system, selected);
            }
            var trees = sources.Select(path => SyntaxTree.ParseText(File.ReadAllText(path), options: new ParseOptions { EnableCharKeyword = false }, path: path)).ToArray();
            var compilationOptions = (corePath is null ? new CompilationOptions() : CompilationOptions.NeoCLR)
                .WithOutputKind(library ? OutputKind.DynamicallyLinkedLibrary : OutputKind.ConsoleApplication);
            if (ownership is not null) compilationOptions = ownership.Apply(compilationOptions, name, core.Name);
            if (asyncAssembly is not null && compilationOptions.RuntimeDisposalContract is { } disposal)
                compilationOptions = compilationOptions.WithRuntimeDisposalContract(
                    disposal with { AllowAsyncScopeExitCleanup = true });
            if (runtimeAsyncHelper is not null && compilationOptions.RuntimeIterationContract is { Async: { } asyncIteration } iteration)
                compilationOptions = compilationOptions.WithRuntimeIterationContract(iteration with
                { Async = asyncIteration with { AllowGeneratorBodies = true } });
            if (nativeCore)
                compilationOptions = compilationOptions.WithTargetCoreAssemblyName(core.Name)
                    .WithRuntimeTypeOfContract(null)
                    .WithRuntimeUnitContract(new(core.Name, "System.Void"))
                    .WithMetadataImportOptions(new MetadataImportOptions(core.Name)
                        .WithObjectAssemblyName(core.Name).WithNativeMetadata());
            if (sourceObjectRoot)
            {
                var imports = compilationOptions.MetadataImportOptions;
                // A root bootstrap has no implicit introspection services yet. An ownership
                // manifest may supply a real contract; never require the default seed facade.
                compilationOptions = compilationOptions.WithRuntimeTypeOfContract(ownership?.TypeOf)
                    .WithMetadataImportOptions(new MetadataImportOptions(
                        core.Name, imports?.PrimitiveAssemblies, imports?.SourcePrimitiveTypes, useSourceObjectRoot: true));
            }
            if (objectAssembly is not null)
            {
                if (!references.OfType<NeoClrMetadataReference>().Any(reference => reference.Definition.Name == objectAssembly))
                    throw new InvalidDataException("Object library is not a registered native reference: " + objectAssembly);
                compilationOptions = compilationOptions.WithMetadataImportOptions(
                    (compilationOptions.MetadataImportOptions ?? new MetadataImportOptions(core.Name)).WithObjectAssemblyName(objectAssembly));
            }
            if (asyncAssembly is not null)
                compilationOptions = compilationOptions.WithMetadataImportOptions(
                    (compilationOptions.MetadataImportOptions ?? new MetadataImportOptions(core.Name)).WithAsyncAssemblyName(asyncAssembly));
            var compilation = Compilation.Create(name, trees, references.ToArray(), compilationOptions);
            ownership?.Validate(compilation);
            using var image = new MemoryStream();
            var backend = new NeoClrEmissionBackend(
                new(new(name, new Version(1, 0, 0, 0)), core, dependencies, !nativeCore && systemSymbols is null ? console : null, systemSymbols, bootstrapReference,
                    ownership?.NativePrimitives?.Where(p => p.Value == name && p.Key != "System.Character").Select(p => Enum.Parse<PrimitiveType>(p.Key == "System.Runtime.Value" ? "Value" : p.Key[7..])),
                    implementsGrapheme: ownership?.NativePrimitives?.GetValueOrDefault("System.Character") == name,
                    runtimeAsyncHelperTypeName: runtimeAsyncHelper,
                    outputFormat: extendedCli ? NeoClrOutputFormat.ExtendedCli : NeoClrOutputFormat.Native));
            var result = compilation.Emit(image, null, new EmitOptions().WithBackend(backend));
            foreach (var diagnostic in result.Diagnostics)
            {
                var span = diagnostic.Location.GetLineSpan();
                var prefix = string.IsNullOrEmpty(span.Path) ? "" : $"{span.Path}({span.StartLinePosition.Line + 1},{span.StartLinePosition.Character + 1}): ";
                Console.Error.WriteLine(prefix + diagnostic);
            }
            if (!result.Success) return 1;
            // No destination is opened until binding and native encoding succeed.
            using var destination = new FileStream(output, FileMode.CreateNew, FileAccess.Write);
            image.Position = 0;
            image.CopyTo(destination);
            return 0;
        }
        catch (Exception error) when (error is ArgumentException or IOException or InvalidDataException or UnauthorizedAccessException or BadImageFormatException)
        {
            Console.Error.WriteLine("neoCLR: " + error.Message);
            return 1;
        }
        finally
        {
            if (projectionPath is not null) File.Delete(projectionPath);
        }
    }
}
#endif
