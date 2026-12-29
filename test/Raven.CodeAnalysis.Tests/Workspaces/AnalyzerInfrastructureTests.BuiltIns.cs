using Raven.CodeAnalysis.Diagnostics;

namespace Raven.CodeAnalysis.Tests.Workspaces;

public partial class AnalyzerInfrastructureTests
{
    private sealed class FactoryProbe : DiagnosticAnalyzer
    {
        public static int Instances;

        public FactoryProbe() => Interlocked.Increment(ref Instances);

        public override void Initialize(AnalysisContext context) { }
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void AddBuiltInAnalyzers_EnumeratesEachExistingReferenceOnce()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.AddProject("Test").Projects.Single()
            .AddAnalyzerReference(new AnalyzerReference(typeof(FactoryProbe)));
        FactoryProbe.Instances = 0;
        var updated = project.AddBuiltInAnalyzers();

        Assert.Equal(1, FactoryProbe.Instances);
        Assert.Single(project.AnalyzerReferences);
        Assert.True(updated.AnalyzerReferences.Count > 1);
    }

    [Fact]
    public void AddBuiltInAnalyzers_WhenCalledMultipleTimes_DoesNotDuplicateReferences()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var solutionWithProject = workspace.CurrentSolution.AddProject("Test");
        var projectId = solutionWithProject.Projects.Single().Id;
        workspace.TryApplyChanges(solutionWithProject);

        var project = workspace.CurrentSolution.GetProject(projectId)!;
        project = project.AddBuiltInAnalyzers(enableSuggestions: true);
        workspace.TryApplyChanges(project.Solution);
        var countAfterFirstCall = workspace.CurrentSolution.GetProject(projectId)!.AnalyzerReferences.Count;

        project = workspace.CurrentSolution.GetProject(projectId)!;
        project = project.AddBuiltInAnalyzers(enableSuggestions: true);
        workspace.TryApplyChanges(project.Solution);
        var countAfterSecondCall = workspace.CurrentSolution.GetProject(projectId)!.AnalyzerReferences.Count;

        Assert.Equal(countAfterFirstCall, countAfterSecondCall);
    }

    [Fact]
    public void AddBuiltInAnalyzers_OnlyEnablesLikelyBugAnalyzersByDefault()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var solutionWithProject = workspace.CurrentSolution.AddProject("Test");
        var projectId = solutionWithProject.Projects.Single().Id;
        workspace.TryApplyChanges(solutionWithProject);

        var project = workspace.CurrentSolution.GetProject(projectId)!
            .AddBuiltInAnalyzers(enableSuggestions: true);

        var analyzerTypes = project.AnalyzerReferences
            .SelectMany(static reference => reference.GetAnalyzers())
            .Select(static analyzer => analyzer.GetType())
            .ToArray();

        Assert.Equal(
            [
                typeof(EventDelegateMustBeNullableAnalyzer),
                typeof(PreferIsNullOverEqualityAnalyzer),
                typeof(UninitializedPropertyAnalyzer),
                typeof(UninitializedFieldAnalyzer),
                typeof(ImmutableCollectionOperationResultAnalyzer),
                typeof(UnusedLocalAnalyzer),
                typeof(UnusedImportDirectiveAnalyzer),
                typeof(DisposableObjectAnalyzer),
                typeof(UnusedExpressionResultAnalyzer),
                typeof(UnawaitedTaskAnalyzer),
                typeof(UnsafeUnwrapAnalyzer),
            ],
            analyzerTypes);
    }

    [Fact]
    public void AddBuiltInAnalyzers_EnablesOptionalAnalyzersByConfiguredName()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var options = new CompilationOptions(OutputKind.ConsoleApplication)
            .WithEnabledAnalyzers(["MissingReturnTypeAnnotationAnalyzer", "UnusedVariableAnalyzer"]);
        var solutionWithProject = workspace.CurrentSolution.AddProject("Test", compilationOptions: options);
        var projectId = solutionWithProject.Projects.Single().Id;
        workspace.TryApplyChanges(solutionWithProject);

        var project = workspace.CurrentSolution.GetProject(projectId)!
            .AddBuiltInAnalyzers(enableSuggestions: true);

        var analyzers = project.AnalyzerReferences.SelectMany(static reference => reference.GetAnalyzers()).ToArray();
        analyzers.ShouldContain(static analyzer => analyzer is MissingReturnTypeAnnotationAnalyzer);
        analyzers.ShouldContain(static analyzer => analyzer is UnusedLocalAnalyzer);
        analyzers.ShouldContain(static analyzer => analyzer is UnusedParameterAnalyzer);
        analyzers.ShouldNotContain(static analyzer => analyzer is VarCanBeLetAnalyzer);
    }

    [Fact]
    public void AddBuiltInAnalyzers_EnablesOptionalAnalyzersByKind()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var options = new CompilationOptions(OutputKind.ConsoleApplication)
            .WithEnabledAnalyzers(["category:typing"]);
        var solutionWithProject = workspace.CurrentSolution.AddProject("Test", compilationOptions: options);
        var projectId = solutionWithProject.Projects.Single().Id;
        workspace.TryApplyChanges(solutionWithProject);

        var project = workspace.CurrentSolution.GetProject(projectId)!
            .AddBuiltInAnalyzers(enableSuggestions: true);

        var analyzers = project.AnalyzerReferences.SelectMany(static reference => reference.GetAnalyzers()).ToArray();
        analyzers.ShouldContain(static analyzer => analyzer is MissingReturnTypeAnnotationAnalyzer);
        analyzers.ShouldContain(static analyzer => analyzer is NonNullDeclarationsAnalyzer);
        analyzers.ShouldContain(static analyzer => analyzer is VarCanBeLetAnalyzer);
        analyzers.ShouldNotContain(static analyzer => analyzer is ThrowStatementUseResultAnalyzer);
        analyzers.ShouldNotContain(static analyzer => analyzer is UnusedParameterAnalyzer);
    }

    [Fact]
    public void AddBuiltInAnalyzers_AllEnablesEveryOptionalAnalyzer()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var options = new CompilationOptions(OutputKind.ConsoleApplication)
            .WithEnabledAnalyzers(["all"]);
        var solutionWithProject = workspace.CurrentSolution.AddProject("Test", compilationOptions: options);
        var projectId = solutionWithProject.Projects.Single().Id;
        workspace.TryApplyChanges(solutionWithProject);

        var project = workspace.CurrentSolution.GetProject(projectId)!
            .AddBuiltInAnalyzers(enableSuggestions: true);

        var analyzerTypes = project.AnalyzerReferences
            .SelectMany(static reference => reference.GetAnalyzers())
            .Select(static analyzer => analyzer.GetType())
            .ToArray();

        // External style policies are outside the built-in set even when "all" is enabled.
        Assert.Equal(
            [
                typeof(MissingReturnTypeAnnotationAnalyzer),
                typeof(EventDelegateMustBeNullableAnalyzer),
                typeof(VarCanBeLetAnalyzer),
                typeof(NonNullDeclarationsAnalyzer),
                typeof(PreferIsNullOverEqualityAnalyzer),
                typeof(UninitializedPropertyAnalyzer),
                typeof(UninitializedFieldAnalyzer),
                typeof(ImmutableCollectionOperationResultAnalyzer),
                typeof(UnusedPropertyAnalyzer),
                typeof(UnusedMethodAnalyzer),
                typeof(UnusedLocalAnalyzer),
                typeof(UnusedParameterAnalyzer),
                typeof(UnusedImportDirectiveAnalyzer),
                typeof(DisposableObjectAnalyzer),
                typeof(UnusedExpressionResultAnalyzer),
                typeof(UnawaitedTaskAnalyzer),
                typeof(UnsafeUnwrapAnalyzer),
                typeof(ThrowStatementUseResultAnalyzer),
                typeof(PreferDuLinqExtensionsAnalyzer),
                typeof(MemberCanBePrivateAnalyzer),
                typeof(MemberCanBeStaticAnalyzer),
            ],
            analyzerTypes);
    }

    [Fact]
    public void AddBuiltInAnalyzers_EnablesStrictNullCheckGuidance()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var solutionWithProject = workspace.CurrentSolution.AddProject("Test");
        var projectId = solutionWithProject.Projects.Single().Id;
        workspace.TryApplyChanges(solutionWithProject);

        var project = workspace.CurrentSolution.GetProject(projectId)!
            .AddBuiltInAnalyzers(enableSuggestions: true);

        var analyzers = project.AnalyzerReferences.SelectMany(static reference => reference.GetAnalyzers());
        analyzers.ShouldContain(static analyzer => analyzer is PreferIsNullOverEqualityAnalyzer);
    }

    [Fact]
    public void AddBuiltInAnalyzers_RespectsDisabledAnalyzerNames()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var options = new CompilationOptions(OutputKind.ConsoleApplication)
            .WithDisabledAnalyzers(["UnusedVariableAnalyzer"])
            .WithEnabledAnalyzers(["UnusedVariableAnalyzer", "VarCanBeLetAnalyzer"]);
        var solutionWithProject = workspace.CurrentSolution.AddProject(
            "Test",
            compilationOptions: options);
        var projectId = solutionWithProject.Projects.Single().Id;
        workspace.TryApplyChanges(solutionWithProject);

        var project = workspace.CurrentSolution.GetProject(projectId)!;
        project = project.AddBuiltInAnalyzers(enableSuggestions: true);

        var analyzers = project.AnalyzerReferences.SelectMany(static reference => reference.GetAnalyzers()).ToArray();
        analyzers.ShouldNotContain(static analyzer => analyzer is UnusedVariableAnalyzer);
        analyzers.ShouldNotContain(static analyzer => analyzer is UnusedLocalAnalyzer);
        analyzers.ShouldNotContain(static analyzer => analyzer is UnusedParameterAnalyzer);
        analyzers.ShouldContain(static analyzer => analyzer is VarCanBeLetAnalyzer);
    }
}
