using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Xml.Linq;

using Microsoft.Build.Evaluation;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Text;

using MSBuildProject = Microsoft.Build.Evaluation.Project;

namespace Raven.CodeAnalysis;

internal static class MsBuildProjectEvaluator
{
    public static MsBuildProjectEvaluationResult Evaluate(
        string projectFilePath,
        RavenProjectConventions conventions,
        string? requestedTargetFramework = null,
        string? requestedConfiguration = null)
    {
        projectFilePath = Path.GetFullPath(projectFilePath);
        var configuration = requestedConfiguration ?? "";
        var targetFramework = requestedTargetFramework ?? "";
        if (string.IsNullOrWhiteSpace(configuration) || string.IsNullOrWhiteSpace(targetFramework))
        {
            using var initialCollection = new ProjectCollection();
            var initial = initialCollection.LoadProject(projectFilePath);
            if (string.IsNullOrWhiteSpace(configuration))
                configuration = GetOptionalProperty(initial, "Configuration") ?? conventions.DefaultConfiguration;
            if (string.IsNullOrWhiteSpace(targetFramework))
                targetFramework = GetEffectiveTargetFramework(initial);
        }

        configuration = conventions.NormalizeConfiguration(configuration);
        var globalProperties = GetGlobalProperties(configuration, targetFramework);
        globalProperties["ProvideCommandLineArgs"] = "true";
        using var collection = new ProjectCollection(globalProperties);
        var project = collection.LoadProject(projectFilePath);
        if (string.IsNullOrWhiteSpace(targetFramework))
            targetFramework = GetEffectiveTargetFramework(project);

        return ReadProject(project, projectFilePath, conventions, configuration, targetFramework);
    }

    private static Dictionary<string, string> GetGlobalProperties(string configuration, string? targetFramework)
    {
        var properties = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase)
        {
            ["Configuration"] = configuration,
            ["DesignTimeBuild"] = "true",
            ["BuildingInsideVisualStudio"] = "true",
            ["SkipCompilerExecution"] = "true"
        };
        if (!string.IsNullOrWhiteSpace(targetFramework))
            properties["TargetFramework"] = targetFramework;
        return properties;
    }

    private static MsBuildProjectEvaluationResult ReadProject(MSBuildProject project, string projectFilePath,
        RavenProjectConventions conventions, string configuration, string targetFramework)
    {
        var projectDirectory = Path.GetDirectoryName(projectFilePath) ?? Environment.CurrentDirectory;
        var sources = ExistingPaths(project, projectDirectory, "Compile");
        var documents = sources.Where(RavenFileExtensions.HasRavenExtension)
            .OrderBy(static path => path, StringComparer.OrdinalIgnoreCase)
            .Select(static path =>
            {
                var documentId = DocumentId.CreateNew(ProjectId.CreateNew(SolutionId.CreateNew()));
                return DocumentInfo.Create(documentId, Path.GetFileName(path), SourceText.From(File.ReadAllText(path)), path);
            })
            .ToImmutableArray();
        var managedSourcePaths = sources
            .Where(static path => string.Equals(Path.GetExtension(path), ".cs", StringComparison.OrdinalIgnoreCase))
            .ToImmutableArray();

        var customMetadata = GetOptionalProperty(project, "RavenMetadataFormat") is { } format &&
            !string.Equals(format, "CLI", StringComparison.OrdinalIgnoreCase);
        var metadataReferencePaths = GetMetadataReferences(project, projectDirectory, customMetadata);
        var projectReferencePaths = project.GetItems("ProjectReference")
            .Where(item => !string.Equals(item.GetMetadataValue("ReferenceOutputAssembly"), "false", StringComparison.OrdinalIgnoreCase))
            .Select(item => GetFullPath(projectDirectory, item))
            .Where(path => customMetadata || File.Exists(path))
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .ToImmutableArray();

        if (project.GetItems("RavenMacro").Count > 0)
        {
            throw new InvalidDataException(
                "The RavenMacro project item is no longer supported. " +
                "Reference a project marked with RavenCompilerPlugin using ProjectReference.");
        }

        var analyzerReferencePaths = ExistingPaths(project, projectDirectory, "Analyzer");
        var generatorReferencePaths = ExistingPaths(project, projectDirectory, "SourceGenerator");
        var packageReferences = project.GetItems("PackageReference")
            .Select(item => new PackageReferenceInfo(
                item.EvaluatedInclude,
                item.GetMetadataValue("Version")))
            .Where(static item =>
                !string.IsNullOrWhiteSpace(item.Id) &&
                !string.IsNullOrWhiteSpace(item.Version))
            .ToImmutableArray();

        var frameworks = project.GetItems("FrameworkReference");
        var hasNetCoreReference = frameworks.Any(static item =>
            string.Equals(item.EvaluatedInclude, "Microsoft.NETCore.App", StringComparison.OrdinalIgnoreCase));
        var frameworkReferences = frameworks
            .Where(static item => !string.Equals(
                item.EvaluatedInclude,
                "Microsoft.NETCore.App",
                StringComparison.OrdinalIgnoreCase))
            .Select(item => new FrameworkReferenceInfo(item.EvaluatedInclude))
            .Where(static item => !string.IsNullOrWhiteSpace(item.Name))
            .ToImmutableArray();

        var preludeImports = project.GetItems("Import")
            .Select(item => new ProjectPreludeImportInfo(
                item.EvaluatedInclude,
                GetBooleanMetadata(item, "Static") ?? false,
                GetOptionalMetadata(item, "Alias")))
            .Where(static item => !string.IsNullOrWhiteSpace(item.Include))
            .ToImmutableArray();

        var targetPlatform = ParseTargetPlatform(GetOptionalProperty(project, "RavenTargetPlatform"));
        var defaults = targetPlatform == TargetPlatform.NeoCLR ? CompilationOptions.NeoCLR : new CompilationOptions();
        var outputType = project.GetPropertyValue("OutputType");
        var allowUnsafe = GetBooleanProperty(project, "AllowUnsafe") ?? GetBooleanProperty(project, "AllowUnsafeBlocks") ?? false;
        var allowGlobalStatements = GetBooleanProperty(project, "AllowGlobalStatements")
            ?? GetBooleanProperty(project, "RavenAllowGlobalStatements")
            ?? true;
        var allowNamespaceMembers = GetBooleanProperty(project, "AllowNamespaceMembers")
            ?? GetBooleanProperty(project, "RavenAllowNamespaceMembers")
            ?? GetBooleanProperty(project, "AllowTopLevelMembers")
            ?? GetBooleanProperty(project, "RavenAllowTopLevelMembers")
            ?? true;
        var allowNamespaceMemberImports = GetBooleanProperty(project, "AllowNamespaceMemberImports")
            ?? GetBooleanProperty(project, "RavenAllowNamespaceMemberImports")
            ?? GetBooleanProperty(project, "AllowTopLevelMemberImports")
            ?? GetBooleanProperty(project, "RavenAllowTopLevelMemberImports")
            ?? true;
        var runAnalyzers = GetBooleanProperty(project, "RunAnalyzers")
            ?? GetBooleanProperty(project, "RavenRunAnalyzers")
            ?? true;
        var allowNullableValueTypes = GetBooleanProperty(project, "RavenAllowNullableValueTypes") ?? defaults.AllowNullableValueTypes;
        var enableIsNotNullNarrowing = GetBooleanProperty(project, "EnableIsNotNullNarrowing") ?? false;
        var disabledAnalyzers = AnalyzerOptionUtilities.ParseAnalyzerNameSet(
            GetOptionalProperty(project, "DisabledAnalyzers") ??
            GetOptionalProperty(project, "RavenDisabledAnalyzers"));
        var enabledAnalyzers = AnalyzerOptionUtilities.ParseAnalyzerNameSet(
            GetOptionalProperty(project, "EnabledAnalyzers") ??
            GetOptionalProperty(project, "RavenEnabledAnalyzers"));
        var returnedValueHandling = GetReturnedValueHandlingProperty(project);
        var implicitImports = GetImplicitImportsProperty(project)
            ?? GetBooleanProperty(project, "GeneratePreludeImports")
            ?? GetBooleanProperty(project, "RavenGeneratePreludeImports")
            ?? (targetPlatform != TargetPlatform.NeoCLR);
        var sdkProvidesImplicitImports = GetBooleanProperty(project, "_RavenSdkProvidesImplicitImports") ?? false;
        var emitCoreTypesOnly = GetBooleanProperty(project, "RavenEmitCoreTypesOnly") ?? false;
        var useHostFrameworkReferences = GetBooleanProperty(project, "RavenUseHostFrameworkReferences") ?? (targetPlatform != TargetPlatform.NeoCLR);
        var frameworkProjectionMode = emitCoreTypesOnly
            ? FrameworkProjectionMode.None
            : ParseFrameworkProjectionMode(
                GetOptionalProperty(project, "FrameworkProjections") ??
                GetOptionalProperty(project, "RavenFrameworkProjections") ?? defaults.FrameworkProjectionMode.ToString());
        var macroOptions = GetItemValues(project, "MacroOption");
        var externalConstantValues = GetItemValues(project, "RavenConstant");
        var parseOptions = new ParseOptions { Features = macroOptions, EnableCharKeyword = targetPlatform != TargetPlatform.NeoCLR }
            .WithPreprocessorSymbols(
                ParsePreprocessorSymbols(project.GetPropertyValue("DefineConstants")));

        var compilationOptions = defaults.WithOutputKind(ParseOutputKind(outputType))
            .WithOptimizationLevel(ParseOptimizationLevel(project, configuration))
            .WithAllowUnsafe(allowUnsafe)
            .WithAllowGlobalStatements(allowGlobalStatements)
            .WithAllowNamespaceMembers(allowNamespaceMembers)
            .WithAllowNamespaceMemberImports(allowNamespaceMemberImports)
            .WithRunAnalyzers(runAnalyzers)
            .WithEnableIsNotNullNarrowing(enableIsNotNullNarrowing)
            .WithAllowNullableValueTypes(allowNullableValueTypes)
            .WithDisabledAnalyzers(disabledAnalyzers)
            .WithEnabledAnalyzers(enabledAnalyzers)
            .WithFrameworkProjectionMode(frameworkProjectionMode)
            .WithExternalConstantValues(externalConstantValues)
            .WithUnicodeScalarChar(GetBooleanProperty(project, "RavenUnicodeScalarChar") ?? defaults.UseUnicodeScalarChar)
            .WithAsyncCancellationPropagation(GetBooleanProperty(project, "RavenPropagateAsyncCancellation") ?? defaults.PropagateAsyncCancellation)
            .WithHeapAsyncStateMachines(GetBooleanProperty(project, "RavenHeapAsyncStateMachines") ?? defaults.UseHeapAsyncStateMachines)
            .WithAsyncExceptionCapture(GetBooleanProperty(project, "RavenCaptureAsyncExceptions") ?? defaults.CaptureAsyncExceptions)
            .WithGraphemeChar(GetBooleanProperty(project, "RavenGraphemeChar") ?? defaults.UseGraphemeChar)
            .WithAllowArrayCovariance(GetBooleanProperty(project, "RavenAllowArrayCovariance") ?? defaults.AllowArrayCovariance)
            .WithTargetCoreAssemblyName(GetOptionalProperty(project, "RavenTargetCoreAssemblyName") ?? defaults.TargetCoreAssemblyName);

        var metadataCoreAssemblyName = GetOptionalProperty(project, "RavenMetadataCoreAssemblyName");
        if (metadataCoreAssemblyName is not null)
            compilationOptions = compilationOptions.WithMetadataImportOptions(new MetadataImportOptions(metadataCoreAssemblyName));

        var typeOfAssembly = GetOptionalProperty(project, "RavenTypeOfAssemblyName");
        var typeOfInfo = GetOptionalProperty(project, "RavenTypeOfInfoType");
        var typeOfContext = GetOptionalProperty(project, "RavenTypeOfContextType");
        // Explicitly clearing the complete mapping disables a preset contract,
        // as when compiling the runtime's own descriptor declarations.
        if (typeOfAssembly is null && typeOfInfo is null && typeOfContext is null
            && project.GetProperty("RavenTypeOfAssemblyName") is not null
            && project.GetProperty("RavenTypeOfInfoType") is not null
            && project.GetProperty("RavenTypeOfContextType") is not null)
            compilationOptions = compilationOptions.WithRuntimeTypeOfContract(null);
        else if (typeOfAssembly is not null || typeOfInfo is not null || typeOfContext is not null)
            compilationOptions = compilationOptions.WithRuntimeTypeOfContract(new RuntimeTypeOfContract(
                typeOfAssembly ?? defaults.RuntimeTypeOfContract?.AssemblyName ?? "", typeOfInfo ?? defaults.RuntimeTypeOfContract?.TypeInfoTypeName ?? "", typeOfContext ?? defaults.RuntimeTypeOfContract?.ContextTypeName ?? ""));

        var unitAssembly = GetOptionalProperty(project, "RavenUnitAssemblyName");
        var selfAssembly = GetOptionalProperty(project, "RavenSelfAssemblyName");
        var selfType = GetOptionalProperty(project, "RavenSelfType");
        if (selfAssembly is not null || selfType is not null)
            compilationOptions = compilationOptions.WithRuntimeSelfTypeContract(new RuntimeSelfTypeContract(selfAssembly ?? "", selfType ?? ""));
        var unitType = GetOptionalProperty(project, "RavenUnitType");
        if (unitAssembly is not null || unitType is not null)
            compilationOptions = compilationOptions.WithRuntimeUnitContract(new RuntimeUnitContract(unitAssembly ?? defaults.RuntimeUnitContract?.AssemblyName ?? "", unitType ?? defaults.RuntimeUnitContract?.TypeName ?? ""));

        var propagationAssembly = GetOptionalProperty(project, "RavenPropagationAssemblyName");
        var propagationInterface = GetOptionalProperty(project, "RavenPropagationInterfaceType");
        if (propagationAssembly is not null || propagationInterface is not null)
            compilationOptions = compilationOptions.WithRuntimePropagationContract(new RuntimePropagationContract(
                propagationAssembly ?? defaults.RuntimePropagationContract?.AssemblyName ?? "", propagationInterface ?? defaults.RuntimePropagationContract?.InterfaceTypeName ?? ""));

        var iterationAssembly = GetOptionalProperty(project, "RavenIterationAssemblyName");
        var iterableType = GetOptionalProperty(project, "RavenIterationIterableType");
        var iteratorType = GetOptionalProperty(project, "RavenIterationIteratorType");
        var acquisitionMethod = GetOptionalProperty(project, "RavenIterationAcquisitionMethod");
        var advanceMethod = GetOptionalProperty(project, "RavenIterationAdvanceMethod");
        var currentProperty = GetOptionalProperty(project, "RavenIterationCurrentProperty");
        var arrayIteration = GetOptionalProperty(project, "RavenIterationArraysImplementIterable");
        var arrayShapeType = GetOptionalProperty(project, "RavenIterationArrayShapeType");
        if (iterationAssembly is not null || iterableType is not null || iteratorType is not null
            || acquisitionMethod is not null || advanceMethod is not null || currentProperty is not null || arrayIteration is not null || arrayShapeType is not null)
        {
            // Preserve partial configuration so binding reports RAVT001 instead of
            // silently choosing the default .NET protocol.
            compilationOptions = compilationOptions.WithRuntimeIterationContract(new RuntimeIterationContract(
                iterationAssembly ?? defaults.RuntimeIterationContract?.AssemblyName ?? "", iterableType ?? defaults.RuntimeIterationContract?.IterableTypeName ?? "", iteratorType ?? defaults.RuntimeIterationContract?.IteratorTypeName ?? "",
                acquisitionMethod ?? "GetIterator", advanceMethod ?? "MoveNext", currentProperty ?? "Current",
                bool.TryParse(arrayIteration, out var arraysImplementIterable) && arraysImplementIterable, arrayShapeType ?? defaults.RuntimeIterationContract?.ArrayShapeTypeName));
        }

        if (emitCoreTypesOnly)
            compilationOptions = compilationOptions.WithEmbedCoreTypes(true);

        if (returnedValueHandling is { } returnedValueHandlingMode)
            compilationOptions = compilationOptions.WithReturnedValueHandlingMode(returnedValueHandlingMode);

        compilationOptions = EditorConfigDiagnosticOptions.ApplyOptions(
            compilationOptions,
            projectFilePath,
            documents.Select(static document => document.FilePath));

        if (targetFramework.StartsWith("netnano", StringComparison.OrdinalIgnoreCase))
            compilationOptions = compilationOptions.WithSynthesizeStructuralToString(false);

        var intermediateOutputPath = project.GetPropertyValue("IntermediateOutputPath");
        var generatedSourceDirectory = GetGeneratedSourceDirectory(projectDirectory, intermediateOutputPath, configuration, conventions);
        var name = GetProjectName(project, projectFilePath);
        var assemblyName = GetPropertyOrDefault(project, "AssemblyName", Path.GetFileNameWithoutExtension(projectFilePath));
        var embeddedResources = GetEmbeddedResources(project, projectDirectory, assemblyName);
        var generateDocumentationByDefault =
            compilationOptions.OutputKind == OutputKind.DynamicallyLinkedLibrary &&
            (GetBooleanProperty(project, "RavenGenerateDocumentation") ?? true);
        var documentationOptions = new ProjectDocumentationOptions(
            GenerateXmlDocumentation: GetExplicitProjectBooleanProperty(project, "GenerateDocumentationFile") ?? generateDocumentationByDefault,
            GenerateMarkdownDocumentation: GetExplicitProjectBooleanProperty(project, "GenerateMarkdownDocumentationFile") ?? generateDocumentationByDefault,
            GenerateXmlDocumentationFromMarkdownComments: GetExplicitProjectBooleanProperty(project, "GenerateXmlDocumentationFromMarkdownComments") ?? generateDocumentationByDefault,
            XmlDocumentationFile: GetOptionalProperty(project, "DocumentationFile"),
            MarkdownDocumentationOutputPath: GetOptionalProperty(project, "MarkdownDocumentationOutputPath"));

        var outputPath = GetProjectOutputPath(projectDirectory, project, targetFramework, configuration, assemblyName);
        var isCompilerPlugin = documents.Any(static document =>
            LocalMacroSyntaxClassifier.IsCompilerPluginTree(
                SyntaxTree.ParseText(document.Text, path: document.FilePath ?? document.Name))) ||
            managedSourcePaths.Any(IsCSharpCompilerPluginSource);
        var evaluationInputPaths = project.Imports
            .Select(static import => import.ImportedProject.FullPath)
            .Append(projectFilePath)
            .Concat(documents.Select(static document => document.FilePath))
            .Concat(managedSourcePaths)
            .Concat(embeddedResources.Select(static resource => resource.FilePath))
            .Where(static path => !string.IsNullOrWhiteSpace(path))
            .Select(static path => Path.GetFullPath(path!))
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .ToImmutableArray();

        var properties = ImmutableDictionary.CreateBuilder<string, string>(StringComparer.OrdinalIgnoreCase);
        foreach (var property in project.AllEvaluatedProperties)
        {
            if (property.Name.StartsWith("Raven", StringComparison.OrdinalIgnoreCase))
                properties[property.Name] = property.EvaluatedValue;
        }

        return new MsBuildProjectEvaluationResult(
            name,
            assemblyName,
            targetFramework,
            configuration,
            Path.GetDirectoryName(outputPath) ?? projectDirectory,
            outputPath,
            compilationOptions,
            documents,
            embeddedResources,
            metadataReferencePaths,
            projectReferencePaths,
            analyzerReferencePaths,
            generatorReferencePaths,
            packageReferences,
            frameworkReferences,
            new ProjectPreludeOptions(
                GenerateLegacyStandardImports: implicitImports && !sdkProvidesImplicitImports,
                Imports: preludeImports),
            generatedSourceDirectory,
            documentationOptions,
            isCompilerPlugin,
            parseOptions,
            hasNetCoreReference,
            useHostFrameworkReferences,
            GetBooleanProperty(project, "EnableWindowsTargeting") ?? false,
            evaluationInputPaths,
            GetBooleanProperty(project, "EmitCompilerGeneratedFiles") == true
                ? Path.GetFullPath(NormalizePathSeparators(GetOptionalProperty(project, "CompilerGeneratedFilesOutputPath")
                    ?? Path.Combine(intermediateOutputPath, "generated")), projectDirectory)
                : null,
            properties.ToImmutable());
    }

    private static ImmutableArray<string> ExistingPaths(MSBuildProject project, string directory, string itemType)
        => project.GetItems(itemType).Select(item => GetFullPath(directory, item))
            .Where(File.Exists)
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .ToImmutableArray();

    private static ImmutableArray<string> GetMetadataReferences(MSBuildProject project, string directory, bool customMetadata)
    {
        var paths = ImmutableArray.CreateBuilder<string>();
        foreach (var item in project.GetItems("Reference"))
        {
            var hint = item.GetMetadataValue("HintPath");
            if (string.IsNullOrWhiteSpace(hint))
            {
                if (customMetadata)
                    throw new InvalidOperationException("Explicit metadata formats require a HintPath for every Reference.");
                continue;
            }

            var path = Path.IsPathRooted(hint) ? hint : Path.GetFullPath(Path.Combine(directory, hint));
            if (customMetadata || File.Exists(path))
                paths.Add(path);
        }
        return customMetadata ? paths.ToImmutable() : paths.Distinct(StringComparer.OrdinalIgnoreCase).ToImmutableArray();
    }

    private static ImmutableDictionary<string, string> GetItemValues(MSBuildProject project, string itemType)
    {
        var values = ImmutableDictionary.CreateBuilder<string, string>(StringComparer.Ordinal);
        foreach (var item in project.GetItems(itemType))
        {
            var key = item.EvaluatedInclude.Trim();
            if (key.Length > 0)
                values[key] = item.GetMetadataValue("Value");
        }
        return values.ToImmutable();
    }

    private static ImmutableArray<ProjectResourceInfo> GetEmbeddedResources(
        MSBuildProject project, string projectDirectory, string assemblyName)
    {
        var rootNamespace = project.GetProperty("RootNamespace")?.EvaluatedValue ?? assemblyName;
        var resources = ImmutableArray.CreateBuilder<ProjectResourceInfo>();
        var names = new HashSet<string>(StringComparer.Ordinal);
        foreach (var item in project.GetItems("EmbeddedResource"))
        {
            var path = GetFullPath(projectDirectory, item);
            if (string.Equals(Path.GetExtension(path), ".resx", StringComparison.OrdinalIgnoreCase))
                throw new InvalidDataException("Raven does not yet compile .resx resources. Embed a precompiled .resources file instead.");

            var name = GetOptionalMetadata(item, "LogicalName") ?? GetOptionalMetadata(item, "ManifestResourceName");
            if (name is null)
            {
                var relativePath = GetOptionalMetadata(item, "Link") ?? Path.GetRelativePath(projectDirectory, path);
                name = relativePath.Replace('\\', '.').Replace('/', '.');
                if (!string.IsNullOrEmpty(rootNamespace))
                    name = rootNamespace + "." + name;
            }
            if (!names.Add(name))
                throw new InvalidDataException($"Duplicate embedded resource name '{name}'.");

            var access = GetOptionalMetadata(item, "Access") ?? "Public";
            if (!string.Equals(access, "Public", StringComparison.OrdinalIgnoreCase) &&
                !string.Equals(access, "Private", StringComparison.OrdinalIgnoreCase))
                throw new InvalidDataException($"Invalid embedded resource access '{access}' for '{name}'. Expected Public or Private.");
            resources.Add(new ProjectResourceInfo(path, name, string.Equals(access, "Public", StringComparison.OrdinalIgnoreCase)));
        }
        return resources.ToImmutable();
    }

    private static bool IsCSharpCompilerPluginSource(string sourcePath)
    {
        var syntaxTree = Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText(
            File.ReadAllText(sourcePath),
            path: sourcePath);
        var root = (Microsoft.CodeAnalysis.CSharp.Syntax.CompilationUnitSyntax)syntaxTree.GetRoot();

        return root.AttributeLists
            .Where(static list => string.Equals(
                list.Target?.Identifier.ValueText,
                "assembly",
                StringComparison.Ordinal))
            .SelectMany(static list => list.Attributes)
            .Any(static attribute =>
            {
                var name = attribute.Name.GetLastToken().ValueText;
                return string.Equals(name, nameof(RavenCompilerPluginAttribute), StringComparison.Ordinal) ||
                    string.Equals(name, "RavenCompilerPlugin", StringComparison.Ordinal);
            });
    }

    public static string? TryResolveReferencedProjectOutputPath(
        string projectFilePath,
        string configuration,
        string? requestedTargetFramework)
    {
        if (!File.Exists(projectFilePath))
            return null;

        if (!TryReadProjectDocument(projectFilePath, out var document))
            return null;

        if (IsRavenMsBuildProject(document))
            return null;

        var properties = GetGlobalProperties(configuration, requestedTargetFramework);
        using var collection = new ProjectCollection(properties);
        var project = collection.LoadProject(projectFilePath);
        var targetPath = GetOptionalProperty(project, "TargetPath");
        return targetPath is null ? null : Path.GetFullPath(NormalizePathSeparators(targetPath), project.DirectoryPath);
    }

    internal static bool CanOpenProject(string projectFilePath)
    {
        if (!File.Exists(projectFilePath))
            return false;

        if (!TryReadProjectDocument(projectFilePath, out var document))
            return false;

        var extension = Path.GetExtension(projectFilePath);
        if (string.Equals(extension, ".rvnproj", StringComparison.OrdinalIgnoreCase))
            return string.Equals(document.Root?.Name.LocalName, "Project", StringComparison.OrdinalIgnoreCase);

        return IsRavenMsBuildProject(document);
    }

    internal static bool IsRavenMsBuildProject(XDocument document)
    {
        var root = document.Root;
        if (root is null || !string.Equals(root.Name.LocalName, "Project", StringComparison.OrdinalIgnoreCase))
            return false;

        var sdk = (string?)root.Attribute("Sdk");
        if (!string.IsNullOrWhiteSpace(sdk) &&
            sdk.Contains("Raven", StringComparison.OrdinalIgnoreCase))
        {
            return true;
        }

        return root.Descendants().Any(static element =>
            (string.Equals(element.Name.LocalName, "Language", StringComparison.OrdinalIgnoreCase) &&
             string.Equals(element.Value.Trim(), "Raven", StringComparison.OrdinalIgnoreCase)) ||
            (string.Equals(element.Name.LocalName, "LanguageTargets", StringComparison.OrdinalIgnoreCase) &&
             element.Value.Contains("Raven", StringComparison.OrdinalIgnoreCase)));
    }

    private static string GetProjectName(MSBuildProject project, string projectFilePath)
    {
        return GetPropertyOrDefault(
            project,
            "RootNamespace",
            Path.GetFileNameWithoutExtension(projectFilePath));
    }

    private static bool? GetExplicitProjectBooleanProperty(MSBuildProject project, string propertyName)
    {
        var property = project.Xml.Properties.LastOrDefault(property =>
            string.Equals(property.Name, propertyName, StringComparison.OrdinalIgnoreCase));
        return property is null || !bool.TryParse(property.Value, out var value)
            ? null
            : value;
    }

    private static string GetGeneratedSourceDirectory(
        string projectDirectory,
        string? intermediateOutputPath,
        string configuration,
        RavenProjectConventions conventions)
    {
        if (string.IsNullOrWhiteSpace(intermediateOutputPath))
            return conventions.GetGeneratedSourceDirectory(projectDirectory, configuration);

        intermediateOutputPath = NormalizePathSeparators(intermediateOutputPath);
        var fullIntermediateOutputPath = Path.IsPathRooted(intermediateOutputPath)
            ? intermediateOutputPath
            : Path.GetFullPath(Path.Combine(projectDirectory, intermediateOutputPath));

        return Path.Combine(fullIntermediateOutputPath, "raven", "generated");
    }

    private static string GetProjectOutputPath(
        string projectDirectory,
        MSBuildProject project,
        string? targetFramework,
        string configuration,
        string assemblyName)
    {
        var targetPath = GetOptionalProperty(project, "TargetPath");
        if (!string.IsNullOrWhiteSpace(targetPath))
        {
            targetPath = NormalizePathSeparators(targetPath);
            return Path.IsPathRooted(targetPath)
                ? Path.GetFullPath(targetPath)
                : Path.GetFullPath(Path.Combine(projectDirectory, targetPath));
        }

        var outputDirectory = GetOptionalProperty(project, "OutputPath")
            ?? GetOptionalProperty(project, "OutDir");

        if (string.IsNullOrWhiteSpace(outputDirectory))
        {
            outputDirectory = Path.Combine(projectDirectory, "bin", configuration);
            if (!string.IsNullOrWhiteSpace(targetFramework))
                outputDirectory = Path.Combine(outputDirectory, targetFramework);
        }
        else
        {
            outputDirectory = NormalizePathSeparators(outputDirectory);
            outputDirectory = !Path.IsPathRooted(outputDirectory)
                ? Path.GetFullPath(Path.Combine(projectDirectory, outputDirectory))
                : Path.GetFullPath(outputDirectory);
        }

        return Path.Combine(outputDirectory, $"{assemblyName}.dll");
    }

    private static string NormalizePathSeparators(string path)
        => path
            .Replace('\\', Path.DirectorySeparatorChar)
            .Replace('/', Path.DirectorySeparatorChar);

    private static string GetEffectiveTargetFramework(MSBuildProject project)
    {
        var targetFramework = project.GetPropertyValue("TargetFramework");
        if (!string.IsNullOrWhiteSpace(targetFramework))
            return targetFramework;

        var targetFrameworks = project.GetPropertyValue("TargetFrameworks");
        if (string.IsNullOrWhiteSpace(targetFrameworks))
            return string.Empty;

        return targetFrameworks
            .Split(';', StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries)
            .FirstOrDefault() ?? string.Empty;
    }

    private static OptimizationLevel ParseOptimizationLevel(MSBuildProject project, string configuration)
    {
        var optimize = GetBooleanProperty(project, "Optimize")
            ?? string.Equals(configuration, "Release", StringComparison.OrdinalIgnoreCase);

        return optimize ? OptimizationLevel.Release : OptimizationLevel.Debug;
    }

    private static string GetFullPath(string projectDirectory, ProjectItem item)
    {
        var fullPath = item.GetMetadataValue("FullPath");
        if (!string.IsNullOrWhiteSpace(fullPath))
            return Path.GetFullPath(fullPath);

        var evaluatedInclude = item.EvaluatedInclude;
        return Path.IsPathRooted(evaluatedInclude)
            ? evaluatedInclude
            : Path.GetFullPath(Path.Combine(projectDirectory, evaluatedInclude));
    }

    private static bool? GetBooleanProperty(MSBuildProject project, string propertyName)
    {
        var value = project.GetPropertyValue(propertyName);
        return bool.TryParse(value, out var parsed) ? parsed : null;
    }

    private static bool? GetImplicitImportsProperty(MSBuildProject project)
    {
        var value = project.GetPropertyValue("ImplicitImports");
        if (string.IsNullOrWhiteSpace(value))
            value = project.GetPropertyValue("ImplicitUsings");

        if (string.Equals(value, "enable", StringComparison.OrdinalIgnoreCase))
            return true;
        if (string.Equals(value, "disable", StringComparison.OrdinalIgnoreCase))
            return false;

        return bool.TryParse(value, out var parsed) ? parsed : null;
    }

    private static ReturnedValueHandlingMode? GetReturnedValueHandlingProperty(MSBuildProject project)
    {
        var handling = GetOptionalProperty(project, "ReturnedValueHandlingMode")
            ?? GetOptionalProperty(project, "RavenReturnedValueHandlingMode")
            ?? GetOptionalProperty(project, "ReturnedValueHandling")
            ?? GetOptionalProperty(project, "RavenReturnedValueHandling");
        if (ReturnedValueHandlingOptions.TryParse(handling, out var parsedHandling))
            return parsedHandling;

        var enabled = GetBooleanProperty(project, "EnableReturnedValueAnalyzer")
            ?? GetBooleanProperty(project, "RavenEnableReturnedValueAnalyzer");
        return enabled switch
        {
            true => ReturnedValueHandlingMode.Full,
            false => ReturnedValueHandlingMode.Off,
            _ => null
        };
    }

    private static bool? GetBooleanMetadata(ProjectItem item, string metadataName)
    {
        var value = item.GetMetadataValue(metadataName);
        return bool.TryParse(value, out var parsed) ? parsed : null;
    }

    private static string? GetOptionalMetadata(ProjectItem item, string metadataName)
    {
        var value = item.GetMetadataValue(metadataName);
        return string.IsNullOrWhiteSpace(value) ? null : value;
    }

    private static string GetPropertyOrDefault(MSBuildProject project, string propertyName, string defaultValue)
    {
        var value = project.GetPropertyValue(propertyName);
        return string.IsNullOrWhiteSpace(value) ? defaultValue : value;
    }

    private static string? GetOptionalProperty(MSBuildProject project, string propertyName)
    {
        var value = project.GetPropertyValue(propertyName);
        return string.IsNullOrWhiteSpace(value) ? null : value;
    }

    private static TargetPlatform ParseTargetPlatform(string? value)
    {
        if (value is null || string.Equals(value.Trim(), nameof(TargetPlatform.DotNet), StringComparison.OrdinalIgnoreCase))
            return TargetPlatform.DotNet;

        if (string.Equals(value.Trim(), nameof(TargetPlatform.NeoCLR), StringComparison.OrdinalIgnoreCase))
            return TargetPlatform.NeoCLR;

        throw new InvalidDataException(
            $"Unsupported RavenTargetPlatform '{value}'. Supported values: DotNet, NeoCLR. " +
            "Reference frameworks and core assemblies must be configured separately.");
    }

    private static FrameworkProjectionMode ParseFrameworkProjectionMode(string? value) =>
        value?.Trim() switch
        {
            "Standard" or "standard" => FrameworkProjectionMode.Standard,
            "None" or "none" => FrameworkProjectionMode.None,
            _ => FrameworkProjectionMode.Standard,
        };

    private static IEnumerable<string> ParsePreprocessorSymbols(string? value)
        => string.IsNullOrWhiteSpace(value)
            ? []
            : value.Split(
                [';', ',', ' ', '\t', '\r', '\n'],
                StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries);

    private static OutputKind ParseOutputKind(string outputType)
    {
        if (string.Equals(outputType, "Library", StringComparison.OrdinalIgnoreCase))
            return OutputKind.DynamicallyLinkedLibrary;

        return OutputKind.ConsoleApplication;
    }

    private static bool TryReadProjectDocument(string projectFilePath, out XDocument document)
    {
        try
        {
            document = XDocument.Load(projectFilePath, LoadOptions.PreserveWhitespace);
            return true;
        }
        catch
        {
            document = null!;
            return false;
        }
    }
}

internal readonly record struct MsBuildProjectEvaluationResult(
    string Name,
    string AssemblyName,
    string? TargetFramework,
    string Configuration,
    string OutputDirectory,
    string OutputPath,
    CompilationOptions CompilationOptions,
    ImmutableArray<DocumentInfo> Documents,
    ImmutableArray<ProjectResourceInfo> EmbeddedResources,
    ImmutableArray<string> MetadataReferencePaths,
    ImmutableArray<string> ProjectReferencePaths,
    ImmutableArray<string> AnalyzerReferencePaths,
    ImmutableArray<string> GeneratorReferencePaths,
    ImmutableArray<PackageReferenceInfo> PackageReferences,
    ImmutableArray<FrameworkReferenceInfo> FrameworkReferences,
    ProjectPreludeOptions PreludeOptions,
    string GeneratedSourceDirectory,
    ProjectDocumentationOptions DocumentationOptions,
    bool IsCompilerPlugin,
    ParseOptions ParseOptions,
    bool HasNetCoreReference,
    bool UseHostFrameworkReferences,
    bool EnableWindowsTargeting,
    ImmutableArray<string> EvaluationInputPaths,
    string? CompilerGeneratedFilesOutputPath,
    ImmutableDictionary<string, string> TargetProperties);
