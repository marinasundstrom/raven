using System.Linq;
using System.Threading;
using System.Threading.Tasks;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Workspaces;

public sealed class IncrementalBinderLifecycleTests(ITestOutputHelper output)
{
    private static readonly PrinterOptions s_treeDumpOptions = new()
    {
        IncludeNames = true,
        IncludeTokens = true,
        IncludeTrivia = true,
        IncludeSpans = true,
        IncludeLocations = false,
        Colorize = false,
        ExpandListsAsProperties = true
    };

    [Fact]
    public void LocalSymbolQueriesBeforeDiagnostics_DoNotLeaveActiveExecutionLocals()
    {
        const string source = """
            func Main() {
                var a = 1, b = 2
                (b, a) = (a, b)

                var e1 = 0, e2 = 0, e3 = 0
                [e1, e2, e3] = [3, 9, 10]
            }
            """;

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "binder-query-order",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var root = syntaxTree.GetRoot();
        var declarators = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();

        foreach (var declarator in declarators)
            model.GetDeclaredSymbol(declarator).ShouldBeAssignableTo<LocalSymbol>();

        var assignmentDesignations = root.DescendantNodes().OfType<SingleVariableDesignationSyntax>().ToArray();
        assignmentDesignations.ShouldNotBeEmpty();
        foreach (var designation in assignmentDesignations)
            model.GetDeclaredSymbol(designation).ShouldBeNull();

        var diagnostics = model.GetDiagnostics();

        diagnostics
            .Where(diagnostic => diagnostic.Id == CompilerDiagnostics.VariableShadowsPreviousDeclaration.Id)
            .Select(diagnostic => diagnostic.GetMessage())
            .ShouldBeEmpty();

        foreach (var assignment in root.DescendantNodes().OfType<AssignmentStatementSyntax>())
        {
            foreach (var identifier in assignment.Left.DescendantNodesAndSelf().OfType<IdentifierNameSyntax>())
            {
                model.GetSymbolInfo(identifier).Symbol.ShouldBeAssignableTo<LocalSymbol>();
            }
        }

        model.GetDiagnostics()
            .Where(diagnostic => diagnostic.Id == CompilerDiagnostics.VariableShadowsPreviousDeclaration.Id)
            .Select(diagnostic => diagnostic.GetMessage())
            .ShouldBeEmpty();

        foreach (var declarator in declarators)
        {
            var boundDeclarator = model.GetBoundNode(declarator).ShouldBeAssignableTo<BoundVariableDeclarator>();
            boundDeclarator.Local.ShouldBeSameAs(model.GetDeclaredSymbol(declarator));
            boundDeclarator.Initializer.ShouldNotBeNull();
        }
    }

    [Fact]
    public void SemanticQueriesBeforeDiagnostics_DoNotHideRealCompilerDiagnostics()
    {
        const string source = """
            func Main() -> unit {
                let value = missing
            }
            """;

        var syntaxTree = SyntaxTree.ParseText(source);
        var baselineCompilation = Compilation.Create(
            "binder-query-diagnostics-baseline",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var baselineDiagnostics = baselineCompilation.GetSemanticModel(syntaxTree).GetDocumentDiagnostics();
        baselineDiagnostics.ShouldContain(diagnostic =>
            diagnostic.Id == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id &&
            diagnostic.GetMessage().Contains("'missing' is not in scope", StringComparison.Ordinal));

        var compilation = Compilation.Create(
            "binder-query-diagnostics",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var root = syntaxTree.GetRoot();
        var missingIdentifier = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "missing");

        model.GetSymbolInfo(missingIdentifier).Symbol.ShouldBeNull();

        var diagnostics = model.GetDocumentDiagnostics();
        diagnostics
            .ShouldContain(diagnostic =>
                diagnostic.Id == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id &&
                diagnostic.GetMessage().Contains("'missing' is not in scope", StringComparison.Ordinal),
                string.Join(Environment.NewLine, diagnostics.Select(diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")));
    }

    [Fact]
    public void DocumentDiagnostics_ForExpressionTreeLambda_UsesSameFileTypeMembersWithoutCompletingSourceDeclarations()
    {
        var instrumentation = new PerformanceInstrumentation();
        const string source = """
            import System.*
            import System.Linq.Expressions.*

            class User(var Name: string, var Age: int, var IsActive: bool)

            func Main() -> unit {
                let minAge = 21
                let predicate: Expression<System.Func<User, bool>> =
                    user => user.IsActive && user.Age >= minAge
            }
            """;

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "binder-document-diagnostics",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication)
                .WithPerformanceInstrumentation(instrumentation));
        var before = instrumentation.DiagnosticBinding.CaptureSnapshot();
        var diagnostics = compilation.GetDocumentDiagnostics(
            syntaxTree,
            analyzerOptions: null,
            CancellationToken.None);
        var delta = DiagnosticBindingInstrumentation.Subtract(
            instrumentation.DiagnosticBinding.CaptureSnapshot(),
            before);

        diagnostics
            .Where(diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            .Select(diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")
            .ShouldBeEmpty();
        delta.IncrementalPasses.ShouldBe(1);
        delta.FullPasses.ShouldBe(0);
        compilation.SourceDeclarationsComplete.ShouldBeFalse();
    }

    [Fact]
    public void DocumentDiagnostics_ForCrossFileSignatureType_DeclaresProjectSourceTypesBeforeBindingDocument()
    {
        const string contextSource = """
            namespace Samples.VehicleCosts

            class VehicleDbContext {}
            """;
        const string seedSource = """
            namespace Samples.VehicleCosts

            static class VehicleSeedData {
                static func SeedAsync(db: VehicleDbContext) -> unit {
                }
            }
            """;

        var contextTree = SyntaxTree.ParseText(contextSource, path: "/workspace/src/Data/Db.rvn");
        var seedTree = SyntaxTree.ParseText(seedSource, path: "/workspace/src/Data/Seed.rvn");
        var compilation = Compilation.Create(
            "cross-file-signature-type-document-diagnostics",
            [contextTree, seedTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var diagnostics = compilation.GetDocumentDiagnostics(
            seedTree,
            analyzerOptions: null,
            CancellationToken.None);

        diagnostics
            .Where(diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            .Select(diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")
            .ShouldBeEmpty();
    }

    [Fact]
    public void DocumentDiagnostics_ForCrossFileSignatureType_SeedsTypeInfoForSemanticQueries()
    {
        const string contextSource = """
            namespace Samples.VehicleCosts

            class VehicleDbContext {}
            """;
        const string seedSource = """
            namespace Samples.VehicleCosts

            static class VehicleSeedData {
                static func SeedAsync(db: VehicleDbContext) -> unit {
                }
            }
            """;

        var contextTree = SyntaxTree.ParseText(contextSource, path: "/workspace/src/Data/Db.rvn");
        var seedTree = SyntaxTree.ParseText(seedSource, path: "/workspace/src/Data/Seed.rvn");
        var compilation = Compilation.Create(
            "cross-file-signature-type-semantic-query",
            [contextTree, seedTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(seedTree);

        var diagnostics = compilation.GetDocumentDiagnostics(
            seedTree,
            analyzerOptions: null,
            CancellationToken.None);
        diagnostics
            .Where(diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            .Select(diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")
            .ShouldBeEmpty();

        var parameter = seedTree.GetRoot()
            .DescendantNodes()
            .OfType<ParameterSyntax>()
            .Single(static parameter => parameter.Identifier.ValueText == "db");
        var typeSyntax = parameter.TypeAnnotation!.Type;

        var type = model.GetTypeInfo(typeSyntax).Type.ShouldBeAssignableTo<NamedTypeSymbol>();
        var symbol = model.GetSymbolInfo(typeSyntax).Symbol.ShouldBeAssignableTo<NamedTypeSymbol>();

        type.ShouldBeSameAs(symbol);
        type.Name.ShouldBe("VehicleDbContext");
        compilation.SourceDeclarationsComplete.ShouldBeFalse();
        model.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void SemanticQueriesBeforeDocumentDiagnostics_ForCrossFileSignatureType_KeepDiagnosticsClean()
    {
        const string contextSource = """
            namespace Samples.VehicleCosts

            class VehicleDbContext {}
            """;
        const string seedSource = """
            namespace Samples.VehicleCosts

            static class VehicleSeedData {
                static func SeedAsync(db: VehicleDbContext) -> unit {
                }
            }
            """;

        var contextTree = SyntaxTree.ParseText(contextSource, path: "/workspace/src/Data/Db.rvn");
        var seedTree = SyntaxTree.ParseText(seedSource, path: "/workspace/src/Data/Seed.rvn");
        var compilation = Compilation.Create(
            "cross-file-signature-type-query-before-diagnostics",
            [contextTree, seedTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(seedTree);
        var parameter = seedTree.GetRoot()
            .DescendantNodes()
            .OfType<ParameterSyntax>()
            .Single(static parameter => parameter.Identifier.ValueText == "db");
        var typeSyntax = parameter.TypeAnnotation!.Type;

        model.GetTypeInfo(typeSyntax).Type.ShouldBeAssignableTo<NamedTypeSymbol>()
            .Name.ShouldBe("VehicleDbContext");
        model.GetSymbolInfo(typeSyntax).Symbol.ShouldBeAssignableTo<NamedTypeSymbol>()
            .Name.ShouldBe("VehicleDbContext");

        var diagnostics = compilation.GetDocumentDiagnostics(
            seedTree,
            analyzerOptions: null,
            CancellationToken.None);
        diagnostics
            .Where(diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            .Select(diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")
            .ShouldBeEmpty();
        compilation.SourceDeclarationsComplete.ShouldBeFalse();
        model.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void DocumentDiagnostics_ForTargetTypedMemberInitializers_UseOwningTypeMemberBinder()
    {
        const string source = """
            enum Orientation { Vertical, Horizontal }

            class Product {}

            class Catalog {
                private var cachedProducts: Product[] = []
                var Products: Product[] { get; set; } = []
                var Orientation: Orientation = .Vertical
            }
            """;

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "target-typed-member-initializers",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDocumentDiagnostics(
            syntaxTree,
            analyzerOptions: null,
            CancellationToken.None);

        diagnostics
            .Where(diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            .Select(diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")
            .ShouldBeEmpty();
    }

    [Fact]
    public void TopLevelExecutionBinding_AfterDeclaredSymbolQuery_PreservesLocalInitializers()
    {
        const string source = """
            import System.Linq.*

            let values = [1, 2, 3]
            let selected = values.Where(value => value > 1)
            let callback = AddOne

            func AddOne(value: int) -> int => value + 1
            """;

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "top-level-execution-binding",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var root = syntaxTree.GetRoot();
        var declarators = root.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Where(declarator => declarator.Identifier.ValueText is "values" or "selected" or "callback")
            .ToArray();

        foreach (var declarator in declarators)
            model.GetDeclaredSymbol(declarator).ShouldBeAssignableTo<LocalSymbol>();

        var block = model.GetBoundNode(root).ShouldBeAssignableTo<BoundBlockStatement>();
        var boundDeclarators = block.Statements
            .OfType<BoundLocalDeclarationStatement>()
            .SelectMany(statement => statement.Declarators)
            .Where(declarator => declarator.Local.Name is "values" or "selected" or "callback")
            .ToArray();

        boundDeclarators.Length.ShouldBe(3);
        boundDeclarators
            .Where(declarator => declarator.Initializer is null)
            .Select(declarator => declarator.Local.Name)
            .ShouldBeEmpty();
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DocumentDiagnostics_HonorCancellationBeforeAccess(bool cached)
    {
        var tree = SyntaxTree.ParseText("let value = 1");
        var compilation = Compilation.Create("document-cancellation", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        if (cached)
            _ = model.GetDocumentDiagnostics();

        using var cancellation = new CancellationTokenSource();
        cancellation.Cancel();
        Assert.Throws<OperationCanceledException>(() => model.GetDocumentDiagnostics(cancellation.Token));
    }

    [Fact]
    public async Task DocumentDiagnosticsAndSymbolQueries_ForPatternLoop_DoNotCorruptBinderLocalState()
    {
        const string source = """
            import System.Console.*

            func Main() {
                let pairs = [("one", 1), ("two", 2), ("three", 3)]
                let doubled = [for let (key, value) in pairs if value >= 2 => key: value * 2]

                for let (key, value) in doubled {
                    WriteLine("$key: $value")
                }
            }
            """;

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "binder-concurrency",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var root = syntaxTree.GetRoot();
        var identifiers = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Where(identifier => identifier.Identifier.ValueText is "key" or "value" or "doubled")
            .ToArray();
        var start = new ManualResetEventSlim(false);
        var tasks = Enumerable.Range(0, 12)
            .Select(index => Task.Run(() =>
            {
                start.Wait();
                if (index % 3 == 0)
                {
                    _ = model.GetDocumentDiagnostics();
                    return;
                }

                foreach (var identifier in identifiers)
                {
                    _ = model.GetSymbolInfo(identifier);
                    _ = model.GetTypeInfo(identifier);
                }
            }))
            .ToArray();

        start.Set();
        await Task.WhenAll(tasks);

        var diagnostics = model.GetDocumentDiagnostics();

        diagnostics.ShouldNotContain(diagnostic => diagnostic.Id == CompilerDiagnostics.VariableShadowsPreviousDeclaration.Id);
    }

    [Fact]
    public void WorkspaceCompilation_TopLevelStatementEdit_IncrementalBinderBindsReferencesWithoutRootBinder()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.ConsoleApplication),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        var initialSource = """
            let first = 1
            let second = first + 1
            """;

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(initialSource),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var initialCompilation = workspace.GetCompilation(projectId);
        var initialTree = initialCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var initialModel = initialCompilation.GetSemanticModel(initialTree);
        var initialRoot = initialTree.GetRoot();
        var initialGlobals = initialRoot.DescendantNodes().OfType<GlobalStatementSyntax>().ToArray();
        var initialTopLevelBinder = initialModel.GetIncrementalSemanticQueryBinderForTesting(initialGlobals[0].Statement).ShouldBeAssignableTo<TopLevelBinder>();
        initialModel.RootBinderCreated.ShouldBeFalse();

        var initialFirstDeclarator = initialGlobals[0].DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var initialFirstLocal = initialTopLevelBinder.BindDeclaredSymbol(initialFirstDeclarator).ShouldBeAssignableTo<LocalSymbol>();
        initialFirstLocal.Name.ShouldBe("first");
        initialTopLevelBinder.GetLocalForTesting("first").ShouldBeSameAs(initialFirstLocal);
        initialTopLevelBinder.LocalStateVersionForTesting.ShouldBe(1);
        AssertSameLocalShape(
            initialTopLevelBinder.BindReferencedSymbol(GetIdentifier(initialGlobals[1], "first")).Symbol,
            initialFirstLocal);
        initialModel.RootBinderCreated.ShouldBeFalse();

        var editedDocument = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single(document => document.FilePath == "/tmp/edited.rav");
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            editedDocument.Id,
            SourceText.From(initialSource.Replace("first + 1", "first + 2", StringComparison.Ordinal)));

        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var updatedRoot = updatedTree.GetRoot();
        var updatedGlobals = updatedRoot.DescendantNodes().OfType<GlobalStatementSyntax>().ToArray();

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedModel.IsExecutableOwnerMarkedChangedForTesting(updatedGlobals[1]).ShouldBeTrue();
        updatedModel.RootBinderCreated.ShouldBeFalse();

        var updatedTopLevelBinder = updatedModel.GetIncrementalSemanticQueryBinderForTesting(updatedGlobals[0].Statement).ShouldBeAssignableTo<TopLevelBinder>();
        updatedModel.RootBinderCreated.ShouldBeFalse();
        var updatedFirstDeclarator = updatedGlobals[0].DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var updatedFirstLocal = updatedTopLevelBinder.BindDeclaredSymbol(updatedFirstDeclarator).ShouldBeAssignableTo<LocalSymbol>();
        updatedFirstLocal.ShouldNotBeSameAs(initialFirstLocal);
        updatedTopLevelBinder.GetLocalForTesting("first").ShouldBeSameAs(updatedFirstLocal);
        updatedTopLevelBinder.LocalStateVersionForTesting.ShouldBe(1);
        AssertSameLocalShape(
            updatedTopLevelBinder.BindReferencedSymbol(GetIdentifier(updatedGlobals[1], "first")).Symbol,
            updatedFirstLocal);
        updatedCompilation.SourceDeclarationsComplete.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void WorkspaceCompilation_RepeatedSameDocumentEdits_KeepSyntaxAndSemanticQueriesCurrent()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        var source = SourceText.From(
            """
            class Edited {
                func Stable(value: int) -> int {
                    let copy = value
                    return copy
                }
            }
            """);

        project = project.AddDocument("edited.rav", source, "/tmp/edited.rav").Project;
        workspace.TryApplyChanges(project.Solution);

        var initialCompilation = workspace.GetCompilation(projectId);
        var initialTree = initialCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var initialModel = initialCompilation.GetSemanticModel(initialTree);
        var initialRoot = initialTree.GetRoot();
        var initialCopyReference = GetIdentifier(initialRoot.DescendantNodes().OfType<ReturnStatementSyntax>().Single(), "copy");
        initialModel.GetSymbolInfo(initialCopyReference).Symbol.ShouldBeAssignableTo<LocalSymbol>().Name.ShouldBe("copy");
        initialModel.GetDocumentDiagnostics()
            .Where(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            .Select(static diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")
            .ShouldBeEmpty();
        initialModel.RootBinderCreated.ShouldBeFalse();

        source = ApplyAndAssertStep(
            workspace,
            projectId,
            source.Replace(
                source.ToString().IndexOf("return copy", StringComparison.Ordinal),
                "return copy".Length,
                "return copy + 1"),
            stepLabel: "edit 1",
            referenceName: "copy",
            expectedSymbolName: "copy",
            expectedType: "int");

        source = ApplyAndAssertStep(
            workspace,
            projectId,
            SourceText.From(source.ToString()
                .Replace("func Stable(value: int) -> int", "func Stable(value: string) -> string", StringComparison.Ordinal)
                .Replace("return copy + 1", "return copy", StringComparison.Ordinal)),
            stepLabel: "edit 2",
            referenceName: "copy",
            expectedSymbolName: "copy",
            expectedType: "string");

        _ = ApplyAndAssertStep(
            workspace,
            projectId,
            SourceText.From(source.ToString()
                .Replace("let copy = value", "let copy = value\n        let final = copy", StringComparison.Ordinal)
                .Replace("return copy", "return final", StringComparison.Ordinal)),
            stepLabel: "edit 3",
            referenceName: "final",
            expectedSymbolName: "final",
            expectedType: "string");
    }

    [Fact]
    public void WorkspaceCompilation_MalformedAndStructuralEditSequence_MatchesColdSemanticQueriesAtEverySnapshot()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        const string initialSource =
            """
            class Edited {
                func Compute(value: int) -> int {
                    let copy = value
                    return copy
                }

                func Stable(item: string) -> string {
                    return item
                }
            }
            """;
        string[] snapshots =
        [
            initialSource,
            initialSource.Replace("let copy = value", "let copy = ]value", StringComparison.Ordinal),
            initialSource,
            initialSource.Replace("        let copy = value\n", string.Empty, StringComparison.Ordinal),
            initialSource,
            initialSource.Replace("value: int", "text: string", StringComparison.Ordinal),
            initialSource
                .Replace("value: int", "text: string", StringComparison.Ordinal)
                .Replace("let copy = value", "let copy = text", StringComparison.Ordinal),
            initialSource
                .Replace("value: int", "text: string", StringComparison.Ordinal)
                .Replace(
                    "let copy = value\n        return copy",
                    "let result = copy\n        let copy = text\n        return result",
                    StringComparison.Ordinal),
            initialSource
                .Replace("value: int", "text: string", StringComparison.Ordinal)
                .Replace(
                    "let copy = value\n        return copy",
                    "let copy = text\n        let result = copy\n        return result",
                    StringComparison.Ordinal),
            initialSource
        ];

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(snapshots[0]),
            "/tmp/edited.rav").Project;
        workspace.TryApplyChanges(project.Solution);

        for (var index = 0; index < snapshots.Length; index++)
        {
            if (index > 0)
            {
                var document = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single();
                workspace.TryApplyChanges(workspace.CurrentSolution.WithDocumentText(
                    document.Id,
                    SourceText.From(snapshots[index])));
            }

            var incrementalCompilation = workspace.GetCompilation(projectId);
            var incrementalTree = incrementalCompilation.SyntaxTrees.Single();
            var incrementalModel = incrementalCompilation.GetSemanticModel(incrementalTree);
            var coldTree = SyntaxTree.ParseText(
                SourceText.From(snapshots[index]),
                incrementalTree.Options,
                incrementalTree.FilePath);
            var coldCompilation = Compilation.Create(
                $"cold-{index}",
                [coldTree],
                TestMetadataReferences.Default,
                incrementalCompilation.Options);
            var coldModel = coldCompilation.GetSemanticModel(coldTree);

            var incrementalSnapshot = CaptureSemanticSnapshot(
                incrementalModel,
                incrementalTree,
                diagnosticsFirst: index % 2 == 0);
            var coldSnapshot = CaptureSemanticSnapshot(
                coldModel,
                coldTree,
                diagnosticsFirst: index % 2 != 0);

            incrementalTree.GetRoot().GetSyntaxTreeRepresentation(s_treeDumpOptions)
                .ShouldBe(coldTree.GetRoot().GetSyntaxTreeRepresentation(s_treeDumpOptions), $"syntax snapshot {index}");
            incrementalSnapshot.ShouldBe(coldSnapshot, $"semantic snapshot {index}");
        }
    }

    [Fact]
    public void GetDeclaredSymbol_ForTopLevelLaterLocal_AfterEdit_UsesIncrementalBinderState()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.ConsoleApplication),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        var initialSource = """
            let first = 1
            let second = first + 1
            let third = second + 1
            """;

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(initialSource),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var initialCompilation = workspace.GetCompilation(projectId);
        var initialTree = initialCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var initialModel = initialCompilation.GetSemanticModel(initialTree);
        var initialRoot = initialTree.GetRoot();
        var initialThirdDeclarator = initialRoot.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(declarator => declarator.Identifier.ValueText == "third");
        var initialThirdLocal = initialModel.GetDeclaredSymbol(initialThirdDeclarator).ShouldBeAssignableTo<LocalSymbol>();
        initialThirdLocal.Name.ShouldBe("third");
        initialModel.RootBinderCreated.ShouldBeFalse();

        var editedDocument = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single(document => document.FilePath == "/tmp/edited.rav");
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            editedDocument.Id,
            SourceText.From(initialSource.Replace("second + 1", "second + 2", StringComparison.Ordinal)));

        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var updatedRoot = updatedTree.GetRoot();
        var updatedGlobals = updatedRoot.DescendantNodes().OfType<GlobalStatementSyntax>().ToArray();
        var updatedThirdDeclarator = updatedRoot.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(declarator => declarator.Identifier.ValueText == "third");

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedModel.IsExecutableOwnerMarkedChangedForTesting(updatedGlobals[2]).ShouldBeTrue();
        updatedModel.RootBinderCreated.ShouldBeFalse();

        var updatedThirdLocal = updatedModel.GetDeclaredSymbol(updatedThirdDeclarator).ShouldBeAssignableTo<LocalSymbol>();

        updatedThirdLocal.ShouldNotBeSameAs(initialThirdLocal);
        updatedThirdLocal.Name.ShouldBe("third");
        updatedThirdLocal.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedCompilation.SourceDeclarationsComplete.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();

        var updatedTopLevelBinder = updatedModel.GetIncrementalSemanticQueryBinderForTesting(updatedGlobals[2].Statement).ShouldBeAssignableTo<TopLevelBinder>();
        updatedTopLevelBinder.GetLocalForTesting("first").ShouldNotBeNull();
        updatedTopLevelBinder.GetLocalForTesting("second").ShouldNotBeNull();
        updatedTopLevelBinder.GetLocalForTesting("third").ShouldBeSameAs(updatedThirdLocal);
        updatedTopLevelBinder
            .BindReferencedSymbol(GetIdentifier(updatedGlobals[2], "second"))
            .Symbol
            .ShouldBeSameAs(updatedTopLevelBinder.GetLocalForTesting("second"));
        updatedTopLevelBinder.LocalStateVersionForTesting.ShouldBe(3);
        updatedModel.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void GetSymbolInfo_ForTopLevelReference_AfterEdit_UsesBinderOwnedStatementDeclarations()
    {
        var instrumentation = new PerformanceInstrumentation();
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.ConsoleApplication)
                .WithPerformanceInstrumentation(instrumentation),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        var initialSource = """
            let first = 1
            let second = first + 1
            let third = second + 1
            """;

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(initialSource),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var editedDocument = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single(document => document.FilePath == "/tmp/edited.rav");
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            editedDocument.Id,
            SourceText.From(initialSource.Replace("second + 1", "second + 2", StringComparison.Ordinal)));

        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var updatedRoot = updatedTree.GetRoot();
        var updatedGlobals = updatedRoot.DescendantNodes().OfType<GlobalStatementSyntax>().ToArray();
        var secondReference = GetIdentifier(updatedGlobals[2], "second");

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();
        instrumentation.BinderReentry.Reset();

        var symbol = updatedModel.GetSymbolInfo(secondReference).Symbol.ShouldBeAssignableTo<LocalSymbol>();

        symbol.Name.ShouldBe("second");
        symbol.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
        updatedModel.MemberSignaturesDeclared.ShouldBeFalse();
        var topLevelBinder = updatedModel.GetIncrementalSemanticQueryBinderForTesting(updatedGlobals[2].Statement).ShouldBeAssignableTo<TopLevelBinder>();
        topLevelBinder.GetLocalForTesting("first").ShouldNotBeNull();
        topLevelBinder.GetLocalForTesting("second").ShouldBeSameAs(symbol);
        updatedCompilation.SourceDeclarationsComplete.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();
        instrumentation.BinderReentry.TotalBindExecutions.ShouldBe(0);
    }

    [Fact]
    public void DocumentDiagnostics_ForTopLevelReferenceAfterFunctionMember_SeedsEarlierLocals()
    {
        const string source = """
            let app = 1

            func ping() -> int {
                return 2
            }

            let after = app + ping()
            """;

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "top-level-reference-after-function",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);

        var diagnostics = model.GetDocumentDiagnostics();

        diagnostics.ShouldNotContain(diagnostic =>
            diagnostic.Id == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id &&
            diagnostic.GetMessage().Contains("'app' is not in scope", StringComparison.Ordinal));
        compilation.SourceDeclarationsComplete.ShouldBeFalse();
        model.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void DocumentDiagnostics_ForTopLevelUseReferenceAfterFunctionMember_SeedsEarlierLocal()
    {
        const string source = """
            import System.*

            class App : IDisposable {
                public init() {}
                public func Dispose() -> unit {}
                public func Run() -> unit {}
            }

            use app = App()

            func ping() -> int {
                return 2
            }

            app.Run()
            """;

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "top-level-use-reference-after-function",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);

        var diagnostics = model.GetDocumentDiagnostics();

        diagnostics.ShouldNotContain(diagnostic =>
            diagnostic.Id == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id &&
            diagnostic.GetMessage().Contains("'app' is not in scope", StringComparison.Ordinal));
        compilation.SourceDeclarationsComplete.ShouldBeFalse();
        model.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void DocumentDiagnostics_ForTopLevelUseReferenceAfterFunctionMember_SeedsLocalForSymbolInfo()
    {
        const string source = """
            import System.*

            class App : IDisposable {
                public init() {}
                public func Dispose() -> unit {}
                public func Run() -> unit {}
            }

            use app = App()

            func ping() -> int {
                return 2
            }

            app.Run()
            """;

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "top-level-use-symbol-info-after-function",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);

        var diagnostics = model.GetDocumentDiagnostics();
        diagnostics.ShouldNotContain(diagnostic =>
            diagnostic.Id == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id &&
            diagnostic.GetMessage().Contains("'app' is not in scope", StringComparison.Ordinal));

        var root = syntaxTree.GetRoot();
        var declarator = root
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(static declarator => declarator.Identifier.ValueText == "app");
        var reference = root
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(static identifier => identifier.Identifier.ValueText == "app");

        var declared = model.GetDeclaredSymbol(declarator).ShouldBeAssignableTo<LocalSymbol>();
        var referenced = model.GetSymbolInfo(reference).Symbol.ShouldBeAssignableTo<LocalSymbol>();

        referenced.ShouldBeSameAs(declared);
        referenced.Type.Name.ShouldBe("App");
        compilation.SourceDeclarationsComplete.ShouldBeFalse();
        model.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void DocumentDiagnostics_AfterPresentationSemanticQueries_MatchDiagnosticsOnlyBaseline()
    {
        const string source = """
            import System.*

            record Person(val Name: string, val Age: int)

            let person = Person("Ada", 42)
            let app = person.Name

            func ping(name: string) -> string {
                return "pong $name"
            }

            func apply(value: int, projector: Func<int, int>) -> int {
                return projector(value)
            }

            let message = ping(app)

            if let (name, age when >= 18) = person {
                let routed = ping(name)
            }

            let projected = apply(1, value => value + app.Length)
            let after = app.Length + projected
            let unresolved = missingValue
            """;

        var expected = GetDocumentDiagnosticSignaturesAfterQueries(source, query: null);
        expected.ShouldContain(diagnostic =>
            diagnostic.Contains(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id, StringComparison.Ordinal) &&
            diagnostic.Contains("'missingValue' is not in scope", StringComparison.Ordinal));

        var queryOrders = new (string Name, Action<SemanticModel, CompilationUnitSyntax> Query)[]
        {
            ("local declared symbols", (model, root) =>
            {
                foreach (var declarator in root.DescendantNodes().OfType<VariableDeclaratorSyntax>())
                    _ = model.GetDeclaredSymbol(declarator);
            }),
            ("pattern declared symbols", (model, root) =>
            {
                foreach (var designation in root.DescendantNodes().OfType<SingleVariableDesignationSyntax>())
                    _ = model.GetDeclaredSymbol(designation);
            }),
            ("hover-like symbol and type info", (model, root) =>
            {
                foreach (var identifier in root.DescendantNodes().OfType<IdentifierNameSyntax>()
                    .Where(identifier => identifier.Identifier.ValueText is "app" or "name" or "value" or "missingValue"))
                {
                    _ = model.GetSymbolInfo(identifier);
                    _ = model.GetTypeInfo(identifier);
                }
            }),
            ("function parameter symbols", (model, root) =>
            {
                foreach (var parameter in root.DescendantNodes()
                    .OfType<FunctionExpressionSyntax>()
                    .SelectMany(GetFunctionExpressionParameters))
                {
                    _ = model.GetFunctionExpressionParameterSymbol(parameter);
                }
            }),
            ("bound invocation nodes", (model, root) =>
            {
                foreach (var invocation in root.DescendantNodes().OfType<InvocationExpressionSyntax>())
                {
                    _ = model.GetBoundNode(invocation);
                    _ = model.GetSymbolInfo(invocation);
                }
            })
        };

        foreach (var (name, query) in queryOrders)
        {
            var actual = GetDocumentDiagnosticSignaturesAfterQueries(source, query);

            actual.ShouldBe(
                expected,
                $"Document diagnostics changed after {name}:{Environment.NewLine}" +
                $"Expected:{Environment.NewLine}{string.Join(Environment.NewLine, expected)}{Environment.NewLine}" +
                $"Actual:{Environment.NewLine}{string.Join(Environment.NewLine, actual)}");
        }
    }

    [Fact]
    public void DocumentDiagnostics_AfterInlayShapedSemanticQueries_MatchDiagnosticsOnlyBaseline()
    {
        var cases = new (string Name, string Source)[]
        {
            ("pipe locals", """
                import System.*
                import System.Linq.*
                import System.Linq.Expressions.*

                class User(var Name: string, var Age: int, var IsActive: bool)

                class QueryOwner {
                    func Build(users: IQueryable<User>) -> unit {
                        let minAge = 21
                        let onlyActiveAdults: Expression<System.Func<User, bool>> =
                            user => user.IsActive && user.Age >= minAge

                        let query = users
                            |> Where(onlyActiveAdults)
                            |> OrderBy(user => user.Name)
                            |> Select(user => user.Name)
                    }
                }
                """),
            ("async lambda locals", """
                import System.*
                import System.Threading.Tasks.*

                class RequestContext {
                    public val Text: string = "body"
                }

                class App {
                    func Configure() -> unit {
                        Accept(async func (context: RequestContext) {
                            let content = await Task.FromResult(context.Text)
                            return "submitted: $content"
                        })
                    }

                    func Accept(handler: (RequestContext) -> Task<string>) -> unit { }
                }
                """)
        };

        foreach (var (name, source) in cases)
        {
            var expected = GetDocumentDiagnosticSignaturesAfterQueries(source, query: null);
            var actual = GetDocumentDiagnosticSignaturesAfterQueries(source, InlayShapedSemanticQueries);

            actual.ShouldBe(
                expected,
                $"Document diagnostics changed after inlay-shaped semantic queries for {name}:{Environment.NewLine}" +
                $"Expected:{Environment.NewLine}{string.Join(Environment.NewLine, expected)}{Environment.NewLine}" +
                $"Actual:{Environment.NewLine}{string.Join(Environment.NewLine, actual)}");
        }

        static void InlayShapedSemanticQueries(SemanticModel model, CompilationUnitSyntax root)
        {
            foreach (var declarator in root.DescendantNodes().OfType<VariableDeclaratorSyntax>())
                _ = model.GetDeclaredSymbol(declarator);

            foreach (var designation in root.DescendantNodes().OfType<SingleVariableDesignationSyntax>())
                _ = model.GetDeclaredSymbol(designation);

            foreach (var parameter in root.DescendantNodes()
                .OfType<FunctionExpressionSyntax>()
                .SelectMany(GetFunctionExpressionParameters))
            {
                _ = model.GetFunctionExpressionParameterSymbol(parameter);
            }

            foreach (var invocation in root.DescendantNodes().OfType<InvocationExpressionSyntax>())
            {
                _ = model.GetBoundNode(invocation);
                _ = model.GetTypeInfo(invocation);
            }
        }
    }

    [Fact]
    public void DocumentDiagnostics_AfterHoverShapedSemanticQueries_MatchDiagnosticsOnlyBaseline()
    {
        var cases = new (string Name, string Source)[]
        {
            ("namespace member invocation", """
                namespace App

                import Utilities.*

                let greeting = Format("Ada")
                let length = greeting.Length

                namespace Utilities

                func Format(name: string) -> string {
                    return "hello $name"
                }
                """),
            ("member and pipeline invocation", """
                import System.*
                import System.Linq.*

                class User(var Name: string, var Age: int)

                class QueryOwner {
                    func Build(users: IQueryable<User>) -> unit {
                        let query = users
                            |> Where(user => user.Age >= 18)
                            |> Select(user => user.Name)

                        let firstName = query.First()
                        let length = firstName.Length
                    }
                }
                """),
            ("constructor and async invocation", """
                import System.*
                import System.Threading.Tasks.*

                class RequestContext {
                    public val Text: string = "body"
                }

                class App {
                    func Configure() -> unit {
                        Accept(async func (context: RequestContext) {
                            let content = await Task.FromResult(context.Text)
                            return "submitted: $content"
                        })
                    }

                    func Accept(handler: (RequestContext) -> Task<string>) -> unit { }
                }
                """)
        };

        foreach (var (name, source) in cases)
        {
            var expected = GetDocumentDiagnosticSignaturesAfterQueries(source, query: null);
            var actual = GetDocumentDiagnosticSignaturesAfterQueries(source, HoverShapedSemanticQueries);

            actual.ShouldBe(
                expected,
                $"Document diagnostics changed after hover-shaped semantic queries for {name}:{Environment.NewLine}" +
                $"Expected:{Environment.NewLine}{string.Join(Environment.NewLine, expected)}{Environment.NewLine}" +
                $"Actual:{Environment.NewLine}{string.Join(Environment.NewLine, actual)}");
        }

        static void HoverShapedSemanticQueries(SemanticModel model, CompilationUnitSyntax root)
        {
            foreach (var invocation in root.DescendantNodes().OfType<InvocationExpressionSyntax>())
            {
                _ = model.TryGetAvailableInvocationCandidates(invocation, out _);
                _ = model.TryGetInvocationTargetSymbolInfo(invocation, out _);
                _ = model.GetSymbolInfo(invocation);
                _ = model.GetTypeInfo(invocation);

                if (invocation.Expression is SyntaxNode expression)
                    _ = model.GetSymbolInfo(expression);
            }

            foreach (var memberAccess in root.DescendantNodes().OfType<MemberAccessExpressionSyntax>())
            {
                _ = model.GetSymbolInfo(memberAccess);
                _ = model.GetTypeInfo(memberAccess);
                _ = model.GetSymbolInfo(memberAccess.Name);
                _ = model.GetTypeInfo(memberAccess.Expression);
            }

            foreach (var identifier in root.DescendantNodes().OfType<IdentifierNameSyntax>())
            {
                _ = model.GetSymbolInfo(identifier);
                _ = model.GetTypeInfo(identifier);
            }
        }
    }

    [Fact]
    public void DocumentDiagnostics_AfterCompletionShapedSemanticQueries_MatchDiagnosticsOnlyBaseline()
    {
        var cases = new (string Name, string Source, Func<string, int[]> Positions)[]
        {
            ("member access", """
                import System.Collections.Generic.*
                import System.Linq.*

                class User(var Name: string, var Age: int)

                func Main() -> unit {
                    let users = List<User>()
                    let query = users.Where(user => user.Age >= 18)
                    query.
                }
                """,
                source => [source.LastIndexOf("query.", StringComparison.Ordinal) + "query.".Length]),
            ("pipe extension", """
                import System.Collections.Generic.*
                import System.Linq.*

                class User(var Name: string, var Age: int)

                func Main() -> unit {
                    let users = List<User>()
                    let adults = users |> Wh
                }
                """,
                source => [source.LastIndexOf("Wh", StringComparison.Ordinal) + "Wh".Length]),
            ("local and namespace prefix", """
                import Utilities.*

                let greeting = Format("Ada")
                let length = greeting.Len

                namespace Utilities

                func Format(name: string) -> string {
                    return "hello $name"
                }
                """,
                source =>
                [
                    source.LastIndexOf("greeting.Len", StringComparison.Ordinal) + "greeting.Len".Length,
                    source.LastIndexOf("Format", StringComparison.Ordinal)
                ])
        };

        foreach (var (name, source, positions) in cases)
        {
            var expected = GetDocumentDiagnosticSignaturesAfterCompilationQueries(source, query: null);
            var actual = GetDocumentDiagnosticSignaturesAfterCompilationQueries(
                source,
                (compilation, syntaxTree) =>
                {
                    var service = new CompletionService();
                    foreach (var position in positions(source))
                        _ = service.GetCompletions(compilation, syntaxTree, position).ToList();
                });

            actual.ShouldBe(
                expected,
                $"Document diagnostics changed after completion-shaped semantic queries for {name}:{Environment.NewLine}" +
                $"Expected:{Environment.NewLine}{string.Join(Environment.NewLine, expected)}{Environment.NewLine}" +
                $"Actual:{Environment.NewLine}{string.Join(Environment.NewLine, actual)}");
        }
    }

    [Fact]
    public void DocumentDiagnostics_AfterSemanticTokenShapedQueries_MatchDiagnosticsOnlyBaseline()
    {
        var cases = new (string Name, string Source)[]
        {
            ("top level generic invocation", """
                let foo = Foo("Marina")
                let options = Options()
                let str = Serializer.Serialize(foo, options)
                let obj = Serializer.Deserialize<Foo>(str, options)

                record Foo(Name: string)

                class Options {}

                static class Serializer {
                    static func Serialize(foo: Foo, options: Options) -> string {
                        return foo.Name
                    }

                    static func Deserialize<T>(str: string, options: Options) -> T {
                        return default
                    }
                }
                """),
            ("target typed union case", """
                import System.*

                let foo = Foo(
                    Name: "Foo",
                    Status: .OnMaintenance(.UtcNow, "Test"),
                    Item: "Foo"
                )

                record Foo(
                    val Name: string,
                    val Status: Status
                    val Item: string
                )

                union Status {
                    case Active(Date: DateTimeOffset)
                    case OnMaintenance(Date: DateTimeOffset, Reason: string)
                }
                """),
            ("member and pipe invocations", """
                import System.*
                import System.Linq.*

                class User(var Name: string, var Age: int)

                class QueryOwner {
                    func Build(users: IQueryable<User>) -> unit {
                        let query = users
                            |> Where(user => user.Age >= 18)
                            |> Select(user => user.Name)

                        let firstName = query.First()
                        let length = firstName.Length
                    }
                }
                """)
        };

        foreach (var (name, source) in cases)
        {
            var expected = GetDocumentDiagnosticSignaturesAfterQueries(source, query: null);
            var actual = GetDocumentDiagnosticSignaturesAfterQueries(source, SemanticTokenShapedQueries);

            actual.ShouldBe(
                expected,
                $"Document diagnostics changed after semantic-token-shaped queries for {name}:{Environment.NewLine}" +
                $"Expected:{Environment.NewLine}{string.Join(Environment.NewLine, expected)}{Environment.NewLine}" +
                $"Actual:{Environment.NewLine}{string.Join(Environment.NewLine, actual)}");
        }

        static void SemanticTokenShapedQueries(SemanticModel model, CompilationUnitSyntax root)
        {
            _ = SemanticClassifier.Classify(root, model, allowBinding: false);

            foreach (var invocation in root.DescendantNodes().OfType<InvocationExpressionSyntax>())
            {
                _ = model.GetSymbolInfo(invocation);
                _ = model.GetSymbolInfo(invocation.Expression);
            }
        }
    }

    [Fact]
    public void GetSymbolInfo_ForTopLevelInvocation_AfterPriorEdit_BindsContextualStatementRoot()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.ConsoleApplication),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        const string initialSource = """
            let text: string? = null
            System.Console.WriteLine(text)
            """;

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(initialSource),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var document = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single(document => document.FilePath == "/tmp/edited.rav");
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            document.Id,
            SourceText.From(initialSource.Replace("null", "\"updated\"", StringComparison.Ordinal)));

        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var updatedRoot = updatedTree.GetRoot();
        var updatedGlobals = updatedRoot.DescendantNodes().OfType<GlobalStatementSyntax>().ToArray();
        var invocation = updatedGlobals[1]
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();
        var textReference = GetIdentifier(updatedGlobals[1], "text");

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();

        var symbolInfo = updatedModel.GetSymbolInfo(invocation);

        var method = symbolInfo.Symbol.ShouldBeAssignableTo<MethodSymbol>();
        method.Name.ShouldBe("WriteLine");
        updatedModel.GetSymbolInfo(textReference).Symbol.ShouldBeAssignableTo<LocalSymbol>().Name.ShouldBe("text");
        updatedModel.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void GetDeclaredSymbol_ForMemberDeclarations_AfterBodyEdit_UsesSourceDeclarationFastPath()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        var initialSource = """
            class Edited {
                val Name: string = "A"

                func Changed() -> int {
                    return 1
                }
            }
            """;

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(initialSource),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var editedDocument = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single(document => document.FilePath == "/tmp/edited.rav");
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            editedDocument.Id,
            SourceText.From(initialSource.Replace("return 1", "return 2", StringComparison.Ordinal)));

        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var updatedRoot = updatedTree.GetRoot();
        var updatedType = updatedRoot.DescendantNodes().OfType<TypeDeclarationSyntax>().Single();
        var updatedProperty = updatedRoot.DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        var updatedMethod = updatedRoot.DescendantNodes().OfType<MethodDeclarationSyntax>().Single();

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();

        var typeSymbol = updatedModel.GetDeclaredSymbol(updatedType).ShouldBeAssignableTo<NamedTypeSymbol>();
        var propertySymbol = updatedModel.GetDeclaredSymbol(updatedProperty).ShouldBeAssignableTo<PropertySymbol>();
        var methodSymbol = updatedModel.GetDeclaredSymbol(updatedMethod).ShouldBeAssignableTo<MethodSymbol>();

        typeSymbol.Name.ShouldBe("Edited");
        propertySymbol.Name.ShouldBe("Name");
        methodSymbol.Name.ShouldBe("Changed");
        updatedModel.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void WorkspaceCompilation_EventAccessorBodyEdit_UsesIncrementalSemanticBinder()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        const string initialSource = """
            class Button {
                event Clicked: System.Action {
                    add {
                        let marker = 1
                    }
                    remove { }
                }
            }
            """;
        project = project.AddDocument(
            "edited.rav",
            SourceText.From(initialSource),
            "/tmp/edited.rav").Project;
        workspace.TryApplyChanges(project.Solution);

        var initialCompilation = workspace.GetCompilation(projectId);
        var initialTree = initialCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var initialModel = initialCompilation.GetSemanticModel(initialTree);
        var initialAccessor = initialTree.GetRoot().DescendantNodes().OfType<AccessorDeclarationSyntax>().First();
        var initialBlock = initialAccessor.Body!;
        var initialBinder = initialModel.GetIncrementalSemanticQueryBinderForTesting(initialBlock);
        initialModel.GetDeclaredSymbol(initialAccessor).ShouldBeAssignableTo<MethodSymbol>().Name.ShouldBe("add_Clicked");
        initialModel.GetDeclaredSymbol(initialBlock.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single())
            .ShouldBeAssignableTo<LocalSymbol>()
            .Type.SpecialType.ShouldBe(SpecialType.System_Int32);

        var document = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single();
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            document.Id,
            SourceText.From(initialSource.Replace("let marker = 1", "let marker = \"edited\"", StringComparison.Ordinal)));
        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var updatedAccessor = updatedTree.GetRoot().DescendantNodes().OfType<AccessorDeclarationSyntax>().First();
        var updatedBlock = updatedAccessor.Body!;
        var updatedBinder = updatedModel.GetIncrementalSemanticQueryBinderForTesting(updatedBlock);

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedModel.IsExecutableOwnerMarkedChangedForTesting(updatedAccessor).ShouldBeTrue();
        updatedBinder.ShouldNotBeSameAs(initialBinder);
        updatedBinder.ContainingSymbol.ShouldBeAssignableTo<MethodSymbol>().Name.ShouldBe("add_Clicked");
        updatedModel.GetDeclaredSymbol(updatedAccessor).ShouldBeSameAs(updatedBinder.ContainingSymbol);
        updatedModel.GetDeclaredSymbol(updatedBlock.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single())
            .ShouldBeAssignableTo<LocalSymbol>()
            .Type.SpecialType.ShouldBe(SpecialType.System_String);
        updatedModel.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void SemanticModel_RemoveCachedBinder_DiscardsBinderOwnedLocalState()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                class Edited {
                    func Stable(value: int) -> int {
                        let copy = value
                        return copy
                    }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var compilation = workspace.GetCompilation(projectId);
        var tree = compilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var model = compilation.GetSemanticModel(tree);
        var block = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var declarator = block.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();

        var initialBinder = model.GetIncrementalSemanticQueryBinderForTesting(block).ShouldBeAssignableTo<BlockBinder>();
        var initialLocal = initialBinder.BindDeclaredSymbol(declarator).ShouldBeAssignableTo<LocalSymbol>();
        initialBinder.GetLocalForTesting("copy").ShouldBeSameAs(initialLocal);
        initialBinder.LocalStateVersionForTesting.ShouldBe(1);
        model.GetBinderLifecycleSnapshotForTesting(initialBinder).BinderType.ShouldBe("MethodBodyBinder");

        model.RemoveCachedBinder(block);

        Should.Throw<InvalidOperationException>(() => model.GetBinderLifecycleSnapshotForTesting(initialBinder));

        var reboundBinder = model.GetIncrementalSemanticQueryBinderForTesting(block).ShouldBeAssignableTo<BlockBinder>();
        reboundBinder.ShouldNotBeSameAs(initialBinder);
        reboundBinder.GetLocalForTesting("copy").ShouldBeNull();
        reboundBinder.LocalStateVersionForTesting.ShouldBe(0);

        var reboundLocal = reboundBinder.BindDeclaredSymbol(declarator).ShouldBeAssignableTo<LocalSymbol>();
        reboundLocal.ShouldNotBeSameAs(initialLocal);
        reboundBinder.GetLocalForTesting("copy").ShouldBeSameAs(reboundLocal);
        reboundBinder.LocalStateVersionForTesting.ShouldBe(1);
        AssertSameLocalShape(
            reboundBinder.BindReferencedSymbol(GetIdentifier(block, "copy")).Symbol,
            reboundLocal);
    }

    [Fact]
    public void GetDeclaredSymbol_ForErrorLocal_StoresErrorLocalInOwningBlockBinder()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                class Edited {
                    func Stable() -> unit {
                        let broken = missingValue
                    }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var compilation = workspace.GetCompilation(projectId);
        var tree = compilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var model = compilation.GetSemanticModel(tree);
        var block = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var declarator = block.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();

        model.RootBinderCreated.ShouldBeFalse();

        var declaredSymbol = model.GetDeclaredSymbol(declarator);
        declaredSymbol.ShouldNotBeNull();
        var brokenLocal = declaredSymbol!.ShouldBeAssignableTo<LocalSymbol>();

        brokenLocal.Name.ShouldBe("broken");
        brokenLocal.Type.ShouldNotBeNull();
        brokenLocal.Type.TypeKind.ShouldBe(TypeKind.Error);
        var blockBinder = model.GetIncrementalSemanticQueryBinderForTesting(block).ShouldBeAssignableTo<BlockBinder>();
        AssertSameLocalShape(blockBinder.GetLocalForTesting("broken"), brokenLocal);
        blockBinder.LocalStateVersionForTesting.ShouldBe(1);
        model.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void GetDeclaredSymbol_ForGenericFunctionValueLocal_ReturnsLocalWithoutRootBinder()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                class Edited {
                    func Stable() -> unit {
                        let identity = func<T>(value: T) -> T {
                            value
                        }
                    }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var compilation = workspace.GetCompilation(projectId);
        var tree = compilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(declarator => declarator.Identifier.ValueText == "identity");

        model.RootBinderCreated.ShouldBeFalse();

        var identityLocal = model.GetDeclaredSymbol(declarator).ShouldBeAssignableTo<LocalSymbol>();

        identityLocal.Name.ShouldBe("identity");
        identityLocal.Type.TypeKind.ShouldNotBe(TypeKind.Error);
        model.GetDeclaredSymbol(declarator).ShouldBeAssignableTo<LocalSymbol>().Name.ShouldBe("identity");
        model.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void GetDeclaredSymbol_ForPatternDesignation_StoresPatternLocalInOwningBlockBinder()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                class Edited {
                    func Stable(input: (string, int)) -> unit {
                        if let (key, value) = input {
                            let copy = value
                        }
                    }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var compilation = workspace.GetCompilation(projectId);
        var tree = compilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var model = compilation.GetSemanticModel(tree);
        var block = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().First();
        var valueDesignation = block.DescendantNodes()
            .OfType<SingleVariableDesignationSyntax>()
            .Single(designation => designation.Identifier.ValueText == "value");
        var keyDesignation = block.DescendantNodes()
            .OfType<SingleVariableDesignationSyntax>()
            .Single(designation => designation.Identifier.ValueText == "key");

        model.RootBinderCreated.ShouldBeFalse();

        var valueLocal = model.GetDeclaredSymbol(valueDesignation).ShouldBeAssignableTo<LocalSymbol>();

        valueLocal.Name.ShouldBe("value");
        valueLocal.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
        var blockBinder = model.GetIncrementalSemanticQueryBinderForTesting(block).ShouldBeAssignableTo<BlockBinder>();
        blockBinder.GetLocalForTesting("value").ShouldBeSameAs(valueLocal);
        var keyLocal = blockBinder.GetLocalForTesting("key");
        keyLocal.ShouldNotBeNull();
        var patternScopeKey = blockBinder.GetLocalScopeKeyForTesting(valueLocal);
        patternScopeKey.ShouldNotBeNull();
        patternScopeKey.ShouldStartWith("IfPatternStatement@");
        blockBinder.GetLocalScopeKeyForTesting(keyLocal!).ShouldBe(patternScopeKey);
        blockBinder.GetDeclaredLocalsForTesting().Count(local => local.Name == "value").ShouldBe(1);
        blockBinder.GetDeclaredLocalsForTesting().Count(local => local.Name == "key").ShouldBe(1);
        var localStateVersion = blockBinder.LocalStateVersionForTesting;

        model.GetDiagnostics()
            .Where(diagnostic => diagnostic.Id == CompilerDiagnostics.VariableShadowsPreviousDeclaration.Id)
            .Select(diagnostic => diagnostic.GetMessage())
            .ShouldBeEmpty();

        AssertSameLocalShape(model.GetDeclaredSymbol(valueDesignation), valueLocal);
        AssertSameLocalShape(model.GetDeclaredSymbol(keyDesignation), keyLocal!);
        blockBinder.LocalStateVersionForTesting.ShouldBe(localStateVersion);
        blockBinder.GetDeclaredLocalsForTesting().Count(local => local.Name == "value").ShouldBe(1);
        blockBinder.GetDeclaredLocalsForTesting().Count(local => local.Name == "key").ShouldBe(1);
    }

    [Fact]
    public void WorkspaceCompilation_TypedConditionalBindingRename_PublishesFreshSemanticIdentity()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        const string initialSource = """
            class Edited {
                func Length(input: string?) -> int {
                    if let text: string = input {
                        return text.Length
                    }

                    return 0
                }
            }
            """;
        project = project.AddDocument(
            "edited.rav",
            SourceText.From(initialSource),
            "/tmp/edited.rav").Project;
        workspace.TryApplyChanges(project.Solution);

        var initialCompilation = workspace.GetCompilation(projectId);
        var initialTree = initialCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var initialModel = initialCompilation.GetSemanticModel(initialTree);
        var initialDesignation = initialTree.GetRoot().DescendantNodes()
            .OfType<SingleVariableDesignationSyntax>()
            .Single();
        var initialLocal = initialModel.GetDeclaredSymbol(initialDesignation).ShouldBeAssignableTo<LocalSymbol>();
        initialLocal.Name.ShouldBe("text");
        initialLocal.Type.SpecialType.ShouldBe(SpecialType.System_String);

        var document = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single();
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            document.Id,
            SourceText.From(initialSource.Replace("text", "content", StringComparison.Ordinal)));
        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var updatedRoot = updatedTree.GetRoot();
        var updatedDesignation = updatedRoot.DescendantNodes().OfType<SingleVariableDesignationSyntax>().Single();
        var updatedReference = updatedRoot.DescendantNodes().OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "content");

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        var updatedLocal = updatedModel.GetDeclaredSymbol(updatedDesignation).ShouldBeAssignableTo<LocalSymbol>();
        updatedLocal.ShouldNotBeSameAs(initialLocal);
        updatedLocal.Name.ShouldBe("content");
        updatedLocal.Type.SpecialType.ShouldBe(SpecialType.System_String);
        updatedLocal.Type.IsNullable.ShouldBeFalse();
        updatedModel.GetSymbolInfo(updatedReference).Symbol.ShouldBeSameAs(updatedLocal);
        updatedModel.GetTypeInfo(updatedReference).Type.ShouldBeSameAs(updatedLocal.Type);

        updatedModel.GetDiagnostics().Where(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error).ShouldBeEmpty();
        updatedModel.GetDeclaredSymbol(updatedDesignation).ShouldBeSameAs(updatedLocal);
        updatedModel.GetSymbolInfo(updatedReference).Symbol.ShouldBeSameAs(updatedLocal);
    }

    [Fact]
    public void GetDeclaredSymbol_ForPatternDeclarationAssignment_UsesStatementForBindingAndBlockForScope()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                class Edited {
                    func Stable(input: (string, int)) -> unit {
                        let (key, value) = input
                        let copy = value
                    }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var compilation = workspace.GetCompilation(projectId);
        var tree = compilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var model = compilation.GetSemanticModel(tree);
        var block = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var valueDesignation = block.DescendantNodes()
            .OfType<SingleVariableDesignationSyntax>()
            .Single(designation => designation.Identifier.ValueText == "value");
        var copyReference = block.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "value");

        var valueLocal = model.GetDeclaredSymbol(valueDesignation).ShouldBeAssignableTo<LocalSymbol>();

        valueLocal.Name.ShouldBe("value");
        valueLocal.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
        var blockBinder = model.GetIncrementalSemanticQueryBinderForTesting(block).ShouldBeAssignableTo<BlockBinder>();
        blockBinder.GetLocalForTesting("value").ShouldBeSameAs(valueLocal);
        blockBinder.GetLocalScopeKeyForTesting(valueLocal).ShouldStartWith("BlockStatement@");
        blockBinder.BindReferencedSymbol(copyReference).Symbol.ShouldBeSameAs(valueLocal);
        blockBinder.GetDeclaredLocalsForTesting().Count(local => local.Name == "value").ShouldBe(1);
        model.RootBinderCreated.ShouldBeFalse();

        model.GetDiagnostics()
            .Where(diagnostic =>
                diagnostic.Id == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id &&
                diagnostic.GetMessage().Contains("'value' is not in scope", StringComparison.Ordinal))
            .Select(diagnostic => diagnostic.GetMessage())
            .ShouldBeEmpty();
    }

    [Fact]
    public void GetDeclaredSymbol_ForLaterLocal_RestoresPrecedingLocalsInOwningBlockBinder()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                import System.*
                import System.Linq.*
                import System.Linq.Expressions.*

                class User(var Name: string, var Age: int, var IsActive: bool)

                class QueryOwner {
                    func Build(users: IQueryable<User>) {
                        let minAge = 21
                        let onlyActiveAdults: Expression<System.Func<User, bool>> =
                            user => user.IsActive && user.Age >= minAge

                        let query = users
                            |> Where(onlyActiveAdults)
                            |> OrderBy(user => user.Name)
                            |> Select(user => user.Name)
                    }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var compilation = workspace.GetCompilation(projectId);
        var tree = compilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var block = root.DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var blockBinder = model.GetIncrementalSemanticQueryBinderForTesting(block).ShouldBeAssignableTo<BlockBinder>();
        var onlyActiveAdultsDeclarator = root.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(declarator => declarator.Identifier.ValueText == "onlyActiveAdults");
        var queryDeclarator = root.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(declarator => declarator.Identifier.ValueText == "query");
        var onlyActiveAdultsReference = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "onlyActiveAdults");

        blockBinder.LocalStateVersionForTesting.ShouldBe(0);

        var onlyActiveAdultsLocal = model.GetDeclaredSymbol(onlyActiveAdultsDeclarator).ShouldBeAssignableTo<LocalSymbol>();

        onlyActiveAdultsLocal.Name.ShouldBe("onlyActiveAdults");
        blockBinder.GetLocalForTesting("minAge").ShouldNotBeNull();
        blockBinder.GetLocalForTesting("onlyActiveAdults").ShouldBeSameAs(onlyActiveAdultsLocal);
        blockBinder.GetLocalForTesting("query").ShouldBeNull();
        var stateVersionBeforeQuery = blockBinder.LocalStateVersionForTesting;

        var queryLocal = model.GetDeclaredSymbol(queryDeclarator).ShouldBeAssignableTo<LocalSymbol>();

        queryLocal.Name.ShouldBe("query");
        blockBinder.LocalStateVersionForTesting.ShouldBe(stateVersionBeforeQuery + 1);
        blockBinder.GetLocalForTesting("minAge").ShouldNotBeNull();
        blockBinder.GetLocalForTesting("onlyActiveAdults").ShouldNotBeNull();
        blockBinder.GetLocalForTesting("query").ShouldBeSameAs(queryLocal);
        blockBinder.BindReferencedSymbol(onlyActiveAdultsReference).Symbol?.Name.ShouldBe("onlyActiveAdults");
        model.GetDeclaredSymbol(queryDeclarator).ShouldBeSameAs(queryLocal);
        blockBinder.LocalStateVersionForTesting.ShouldBe(stateVersionBeforeQuery + 1);
        model.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void BindReferencedSymbol_ForLaterStatement_RestoresPrecedingLocalsOnce()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                class QueryOwner {
                    func Build() {
                        let first = 1
                        let second = first + 1
                        let third = second + 1
                    }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var compilation = workspace.GetCompilation(projectId);
        var tree = compilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var block = root.DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var blockBinder = model.GetIncrementalSemanticQueryBinderForTesting(block).ShouldBeAssignableTo<BlockBinder>();
        var secondReference = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "second");

        blockBinder.LocalStateVersionForTesting.ShouldBe(0);
        blockBinder.StatementDeclarationProgressCountForTesting.ShouldBe(0);
        blockBinder.ActiveLocalLookupCountForTesting.ShouldBe(0);

        var secondSymbol = blockBinder.BindReferencedSymbol(secondReference).Symbol.ShouldBeAssignableTo<LocalSymbol>();

        secondSymbol.Name.ShouldBe("second");
        blockBinder.LocalStateVersionForTesting.ShouldBe(2);
        blockBinder.StatementDeclarationProgressCountForTesting.ShouldBe(0);
        blockBinder.ActiveLocalLookupCountForTesting.ShouldBe(0);
        blockBinder.GetLocalForTesting("first").ShouldNotBeNull();
        AssertSameLocalShape(blockBinder.GetLocalForTesting("second"), secondSymbol);
        blockBinder.GetLocalForTesting("third").ShouldBeNull();

        AssertSameLocalShape(blockBinder.BindReferencedSymbol(secondReference).Symbol, secondSymbol);
        blockBinder.LocalStateVersionForTesting.ShouldBe(2);
        blockBinder.StatementDeclarationProgressCountForTesting.ShouldBe(0);
        blockBinder.ActiveLocalLookupCountForTesting.ShouldBe(0);
        model.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void GetSymbolInfo_ForLocalReference_AfterBodyEdit_UsesAvailableBinderStateWithoutCompletingDeclarations()
    {
        var instrumentation = new PerformanceInstrumentation();
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
                .WithPerformanceInstrumentation(instrumentation),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        var initialSource = """
            class Edited {
                func Stable(value: int) -> int {
                    let copy = value
                    return copy
                }
            }
            """;

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(initialSource),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var editedDocument = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single(document => document.FilePath == "/tmp/edited.rav");
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            editedDocument.Id,
            SourceText.From(initialSource.Replace("let copy = value", "let copy = value + 1", StringComparison.Ordinal)));

        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var root = updatedTree.GetRoot();
        var updatedBlock = root.DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var copyReference = updatedBlock.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "copy");

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();
        var setupBefore = instrumentation.Setup.CaptureSnapshot();

        var symbol = updatedModel.GetSymbolInfo(copyReference).Symbol.ShouldBeAssignableTo<LocalSymbol>();
        var setupDelta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            setupBefore);

        symbol.Name.ShouldBe("copy");
        symbol.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
        setupDelta.EnsureSourceDeclarationsCompleteCalls.ShouldBe(0);
        updatedModel.MemberSignaturesDeclared.ShouldBeFalse();
        var blockBinder = updatedModel.GetIncrementalSemanticQueryBinderForTesting(updatedBlock).ShouldBeAssignableTo<BlockBinder>();
        blockBinder.GetLocalForTesting("copy").ShouldBeSameAs(symbol);
        updatedCompilation.SourceDeclarationsComplete.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void GetDeclaredSymbol_ForLocalInAsyncFunctionExpression_UsesFunctionExpressionBinderState()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                import System.*
                import System.Threading.Tasks.*

                class RequestContext {
                    public val Text: string = "body"
                }

                class App {
                    func Configure() -> unit {
                        Accept(async func (context: RequestContext) {
                            let content = await Task.FromResult(context.Text)
                            return "submitted: $content"
                        })
                    }

                    func Accept(handler: (RequestContext) -> Task<string>) -> unit { }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var compilation = workspace.GetCompilation(projectId);
        var tree = compilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var functionExpression = root.DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        var functionBody = functionExpression.Body!;
        functionBody.ShouldNotBeNull();
        var contentDeclarator = functionBody.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(declarator => declarator.Identifier.ValueText == "content");

        var contentLocal = model.GetDeclaredSymbol(contentDeclarator).ShouldBeAssignableTo<LocalSymbol>();

        contentLocal.Type.SpecialType.ShouldBe(SpecialType.System_String);
        var functionBinder = model.GetIncrementalSemanticQueryBinderForTesting(functionBody).ShouldBeAssignableTo<FunctionExpressionBinder>();
        functionBinder.LookupSymbol("context").ShouldBeAssignableTo<ParameterSymbol>();
        functionBinder.GetLocalForTesting("content").ShouldBeSameAs(contentLocal);
        model.GetDiagnostics()
            .Where(diagnostic =>
                diagnostic.Descriptor.Id is "RAV2700" or "RAV1900" ||
                diagnostic.Descriptor.Id == "RAV0103" &&
                diagnostic.GetMessage().Contains("'context' is not in scope", StringComparison.Ordinal))
            .Select(diagnostic => $"{diagnostic.Descriptor.Id}: {diagnostic.GetMessage()}")
            .ShouldBeEmpty();
    }

    [Fact]
    public void GetDeclaredSymbol_ForLocalInTopLevelAsyncFunctionExpression_UsesExecutableContext()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.ConsoleApplication),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                import System.*
                import System.Threading.Tasks.*

                class RequestContext {
                    public val Text: string = "body"
                }

                func Accept(handler: (RequestContext) -> Task<string>) -> unit { }

                Accept(async func (context: RequestContext) {
                    let content = await Task.FromResult(context.Text)
                    return "submitted: $content"
                })
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var compilation = workspace.GetCompilation(projectId);
        var tree = compilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var functionExpression = root.DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        var acceptInvocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(invocation => invocation.Expression is IdentifierNameSyntax { Identifier.ValueText: "Accept" });
        functionExpression.Body.ShouldNotBeNull();
        var functionBody = functionExpression.Body!;
        var contentDeclarator = functionBody.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(declarator => declarator.Identifier.ValueText == "content");

        var functionRebindDescriptor = model.GetFunctionExpressionRebindRootDescriptorForTesting(functionExpression);
        functionRebindDescriptor.Kind.ShouldBe(SyntaxKind.ExpressionStatement);
        var contextualDescriptor = model.GetContextualBindingRootDescriptorForTesting(acceptInvocation);
        contextualDescriptor.Kind.ShouldNotBe(SyntaxKind.CompilationUnit);
        var contentLocal = model.GetDeclaredSymbol(contentDeclarator).ShouldBeAssignableTo<LocalSymbol>();

        contentLocal.Type.SpecialType.ShouldBe(SpecialType.System_String);
        var functionBinder = model.GetIncrementalSemanticQueryBinderForTesting(functionBody).ShouldBeAssignableTo<FunctionExpressionBinder>();
        functionBinder.LookupSymbol("context").ShouldBeAssignableTo<ParameterSymbol>();
        functionBinder.GetLocalForTesting("content").ShouldBeSameAs(contentLocal);
        model.GetDiagnostics()
            .Where(diagnostic =>
                diagnostic.Descriptor.Id is "RAV2700" or "RAV1900" ||
                diagnostic.Descriptor.Id == "RAV0103" &&
                diagnostic.GetMessage().Contains("'context' is not in scope", StringComparison.Ordinal))
            .Select(diagnostic => $"{diagnostic.Descriptor.Id}: {diagnostic.GetMessage()}")
            .ShouldBeEmpty();
    }

    [Fact]
    public void WorkspaceCompilation_BodyEdit_IncrementalSemanticQueryBinderCreatesFreshChildWithMethodParent()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                class Edited {
                    func Stable(value: int) -> int {
                        let copy = value
                        return copy
                    }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var initialCompilation = workspace.GetCompilation(projectId);
        var initialTree = initialCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var initialModel = initialCompilation.GetSemanticModel(initialTree);
        var initialBlock = initialTree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var initialBinder = initialModel.GetIncrementalSemanticQueryBinderForTesting(initialBlock);
        var initialLifecycle = initialModel.GetBinderLifecycleSnapshotForTesting(initialBinder);
        var initialBlockBinder = initialBinder.ShouldBeAssignableTo<BlockBinder>();
        var initialDeclarator = initialBlock.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var initialCopyLocal = initialBlockBinder.BindDeclaredSymbol(initialDeclarator).ShouldBeAssignableTo<LocalSymbol>();
        initialCopyLocal.Name.ShouldBe("copy");
        initialCopyLocal.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
        initialBlockBinder.GetLocalForTesting("copy").ShouldBeSameAs(initialCopyLocal);
        initialBlockBinder.GetDeclaredLocalsForTesting().Single().ShouldBeSameAs(initialCopyLocal);
        initialBlockBinder.LocalStateVersionForTesting.ShouldBe(1);
        AssertSameLocalShape(initialBlockBinder.BindDeclaredSymbol(initialDeclarator), initialCopyLocal);
        initialBlockBinder.LocalStateVersionForTesting.ShouldBe(1);
        initialBlockBinder
            .BindReferencedSymbol(GetIdentifier(initialBlock, "value"))
            .Symbol
            .ShouldBeAssignableTo<ParameterSymbol>()
            .Name
            .ShouldBe("value");
        AssertSameLocalShape(
            initialBlockBinder.BindReferencedSymbol(GetIdentifier(initialBlock, "copy")).Symbol,
            initialCopyLocal);

        var editedDocument = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single(document => document.FilePath == "/tmp/edited.rav");
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            editedDocument.Id,
            SourceText.From(
                """
                class Edited {
                    func Stable(value: int) -> int {
                        let copy = value + 1
                        return copy
                    }
                }
                """));

        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var updatedMethod = updatedTree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var updatedBlock = updatedMethod.DescendantNodes().OfType<BlockStatementSyntax>().Single();

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedModel.IsExecutableOwnerMarkedChangedForTesting(updatedMethod).ShouldBeTrue();

        var updatedBinder = updatedModel.GetIncrementalSemanticQueryBinderForTesting(updatedBlock);
        var updatedLifecycle = updatedModel.GetBinderLifecycleSnapshotForTesting(updatedBinder);

        updatedBinder.ShouldNotBeSameAs(initialBinder);
        updatedBinder.GetType().Name.ShouldBe("MethodBodyBinder");
        updatedBinder.ContainingSymbol.ShouldBeAssignableTo<MethodSymbol>().Name.ShouldBe("Stable");
        updatedBinder.ParentBinder.ShouldNotBeNull();
        var updatedMethodBinder = updatedBinder.ParentBinder.ShouldBeAssignableTo<MethodBinder>();
        updatedMethodBinder.GetType().Name.ShouldBe("MethodBinder");
        updatedMethodBinder.ContainingSymbol.ShouldBeSameAs(updatedBinder.ContainingSymbol);
        updatedMethodBinder.ParentBinder.ShouldNotBeNull();
        updatedMethodBinder.ParentBinder!.ContainingSymbol.ShouldBeAssignableTo<NamedTypeSymbol>().Name.ShouldBe("Edited");
        updatedCompilation.SourceDeclarationsComplete.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();
        updatedLifecycle.BinderType.ShouldBe("MethodBodyBinder");
        updatedLifecycle.NodeKind.ShouldBe(updatedBlock.Kind);
        updatedLifecycle.CacheKind.ShouldBe("ExactNode");
        updatedLifecycle.IsStructuralCacheable.ShouldBeFalse();
        updatedLifecycle.ContainingSymbolKey.ShouldBe(initialLifecycle.ContainingSymbolKey);
        updatedLifecycle.ParentBinderType.ShouldBe("MethodBinder");
        updatedLifecycle.ParentContainingSymbolKey.ShouldBe(initialLifecycle.ParentContainingSymbolKey);

        updatedMethodBinder.ScopeStateBuildCountForTesting.ShouldBe(0);
        var parameterFromLookup = updatedMethodBinder.LookupSymbol("value").ShouldBeAssignableTo<ParameterSymbol>();
        var parameterSyntax = updatedMethod.ParameterList!.Parameters.Single();
        var parameterFromDeclaredSymbol = updatedMethodBinder.BindDeclaredSymbol(parameterSyntax).ShouldBeAssignableTo<ParameterSymbol>();
        parameterFromDeclaredSymbol.ShouldBeSameAs(parameterFromLookup);
        updatedMethodBinder.GetCachedParametersForTesting().Single().ShouldBeSameAs(parameterFromLookup);
        updatedMethodBinder.ScopeStateBuildCountForTesting.ShouldBe(1);
        updatedMethodBinder.LookupSymbol("value").ShouldBeSameAs(parameterFromLookup);
        updatedMethodBinder.ScopeStateBuildCountForTesting.ShouldBe(1);

        var updatedBlockBinder = updatedBinder.ShouldBeAssignableTo<BlockBinder>();
        updatedBlockBinder.LocalStateVersionForTesting.ShouldBe(0);
        updatedBlockBinder.GetLocalForTesting("copy").ShouldBeNull();
        var updatedDeclarator = updatedBlock.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var copyLocalFromDeclarator = updatedBlockBinder.BindDeclaredSymbol(updatedDeclarator).ShouldBeAssignableTo<LocalSymbol>();
        copyLocalFromDeclarator.ShouldNotBeSameAs(initialCopyLocal);
        updatedBlockBinder.GetLocalForTesting("copy").ShouldBeSameAs(copyLocalFromDeclarator);
        updatedBlockBinder.GetDeclaredLocalsForTesting().Single().ShouldBeSameAs(copyLocalFromDeclarator);
        updatedBlockBinder.LocalStateVersionForTesting.ShouldBe(1);
        AssertSameLocalShape(updatedBlockBinder.BindDeclaredSymbol(updatedDeclarator), copyLocalFromDeclarator);
        updatedBlockBinder.LocalStateVersionForTesting.ShouldBe(1);
        updatedBlockBinder
            .BindReferencedSymbol(GetIdentifier(updatedBlock, "value"))
            .Symbol
            .ShouldBeSameAs(parameterFromLookup);
        AssertSameLocalShape(
            updatedBlockBinder.BindReferencedSymbol(GetIdentifier(updatedBlock, "copy")).Symbol,
            copyLocalFromDeclarator);

        _ = updatedBlockBinder.GetOrBind(updatedBlock);
        var copyLocal = updatedBlockBinder
            .GetDeclaredLocalsForTesting()
            .Single(local => local.Name == "copy");
        AssertSameLocalShape(copyLocal, copyLocalFromDeclarator);
        copyLocal.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
        copyLocal.IsMutable.ShouldBeFalse();
    }

    [Fact]
    public void WorkspaceCompilation_UnrelatedBodyEdit_KeepsStableBodyBinderLifecycleCheapAndLocal()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                class Edited {
                    func Changed() -> int {
                        return 1
                    }

                    func Stable(value: int) -> int {
                        let copy = value
                        return copy
                    }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var initialCompilation = workspace.GetCompilation(projectId);
        var initialTree = initialCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var initialModel = initialCompilation.GetSemanticModel(initialTree);
        var initialStableMethod = initialTree.GetRoot()
            .DescendantNodes()
            .OfType<MethodDeclarationSyntax>()
            .Single(method => method.Identifier.ValueText == "Stable");
        var initialBlock = initialStableMethod.DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var initialBinder = initialModel.GetIncrementalSemanticQueryBinderForTesting(initialBlock);
        var initialLifecycle = initialModel.GetBinderLifecycleSnapshotForTesting(initialBinder);
        var initialBlockBinder = initialBinder.ShouldBeAssignableTo<BlockBinder>();
        var initialDeclarator = initialBlock.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var initialLocal = initialBlockBinder.BindDeclaredSymbol(initialDeclarator).ShouldBeAssignableTo<LocalSymbol>();
        initialBlockBinder.GetLocalForTesting("copy").ShouldBeSameAs(initialLocal);
        initialBlockBinder.LocalStateVersionForTesting.ShouldBe(1);
        initialModel.RootBinderCreated.ShouldBeFalse();

        var editedDocument = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single(document => document.FilePath == "/tmp/edited.rav");
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            editedDocument.Id,
            SourceText.From(
                """
                class Edited {
                    func Changed() -> int {
                        return 2
                    }

                    func Stable(value: int) -> int {
                        let copy = value
                        return copy
                    }
                }
                """));

        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var updatedMethods = updatedTree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().ToArray();
        var updatedChangedMethod = updatedMethods.Single(method => method.Identifier.ValueText == "Changed");
        var updatedStableMethod = updatedMethods.Single(method => method.Identifier.ValueText == "Stable");
        var updatedBlock = updatedStableMethod.DescendantNodes().OfType<BlockStatementSyntax>().Single();

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedModel.IsExecutableOwnerMarkedChangedForTesting(updatedChangedMethod).ShouldBeTrue();
        updatedModel.IsExecutableOwnerMarkedChangedForTesting(updatedStableMethod).ShouldBeFalse();
        updatedModel.GetMatchedExecutableOwnerForTesting(updatedBlock).ShouldNotBeNull();
        updatedModel.RootBinderCreated.ShouldBeFalse();

        var updatedBinder = updatedModel.GetIncrementalSemanticQueryBinderForTesting(updatedBlock);
        var updatedLifecycle = updatedModel.GetBinderLifecycleSnapshotForTesting(updatedBinder);
        updatedBinder.ShouldNotBeSameAs(initialBinder);
        updatedLifecycle.BinderType.ShouldBe("MethodBodyBinder");
        updatedLifecycle.ContainingSymbolKey.ShouldBe(initialLifecycle.ContainingSymbolKey);
        updatedLifecycle.ParentBinderType.ShouldBe("MethodBinder");
        updatedLifecycle.ParentContainingSymbolKey.ShouldBe(initialLifecycle.ParentContainingSymbolKey);
        updatedModel.RootBinderCreated.ShouldBeFalse();

        var updatedMethodBinder = updatedBinder.ParentBinder.ShouldBeAssignableTo<MethodBinder>();
        updatedMethodBinder.ScopeStateBuildCountForTesting.ShouldBe(0);
        var updatedParameter = updatedMethodBinder.LookupSymbol("value").ShouldBeAssignableTo<ParameterSymbol>();
        updatedMethodBinder.GetCachedParametersForTesting().Single().ShouldBeSameAs(updatedParameter);
        updatedMethodBinder.ScopeStateBuildCountForTesting.ShouldBe(1);

        var updatedBlockBinder = updatedBinder.ShouldBeAssignableTo<BlockBinder>();
        updatedBlockBinder.LocalStateVersionForTesting.ShouldBe(0);
        updatedBlockBinder.GetLocalForTesting("copy").ShouldBeNull();
        var updatedDeclarator = updatedBlock.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var updatedLocal = updatedBlockBinder.BindDeclaredSymbol(updatedDeclarator).ShouldBeAssignableTo<LocalSymbol>();
        updatedLocal.ShouldNotBeSameAs(initialLocal);
        updatedBlockBinder.GetLocalForTesting("copy").ShouldBeSameAs(updatedLocal);
        updatedBlockBinder.LocalStateVersionForTesting.ShouldBe(1);
        updatedBlockBinder
            .BindReferencedSymbol(GetIdentifier(updatedBlock, "value"))
            .Symbol
            .ShouldBeSameAs(updatedParameter);
        AssertSameLocalShape(
            updatedBlockBinder.BindReferencedSymbol(GetIdentifier(updatedBlock, "copy")).Symbol,
            updatedLocal);
        updatedCompilation.SourceDeclarationsComplete.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();
    }

    [Fact]
    public void WorkspaceCompilation_MethodSignatureEdit_ChangesBodyBinderLifecycleContainingSymbol()
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework);
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            targetFramework: TestMetadataReferences.TargetFramework);
        var project = workspace.CurrentSolution.GetProject(projectId)!;

        foreach (var reference in TestMetadataReferences.Default)
            project = project.AddMetadataReference(reference);

        project = project.AddDocument(
            "edited.rav",
            SourceText.From(
                """
                class Edited {
                    func Stable(value: int) -> int {
                        let copy = value
                        return copy
                    }
                }
                """),
            "/tmp/edited.rav").Project;

        workspace.TryApplyChanges(project.Solution);

        var initialCompilation = workspace.GetCompilation(projectId);
        var initialTree = initialCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var initialModel = initialCompilation.GetSemanticModel(initialTree);
        var initialBlock = initialTree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var initialBinder = initialModel.GetIncrementalSemanticQueryBinderForTesting(initialBlock);
        var initialLifecycle = initialModel.GetBinderLifecycleSnapshotForTesting(initialBinder);
        var initialMethodBinder = initialBinder.ParentBinder.ShouldBeAssignableTo<MethodBinder>();
        var initialParameter = initialMethodBinder.LookupSymbol("value").ShouldBeAssignableTo<ParameterSymbol>();
        initialParameter.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("int");
        var initialBlockBinder = initialBinder.ShouldBeAssignableTo<BlockBinder>();
        var initialDeclarator = initialBlock.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var initialCopyLocal = initialBlockBinder.BindDeclaredSymbol(initialDeclarator).ShouldBeAssignableTo<LocalSymbol>();
        initialCopyLocal.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("int");
        initialBlockBinder
            .BindReferencedSymbol(GetIdentifier(initialBlock, "value"))
            .Symbol
            .ShouldBeSameAs(initialParameter);
        AssertSameLocalShape(
            initialBlockBinder.BindReferencedSymbol(GetIdentifier(initialBlock, "copy")).Symbol,
            initialCopyLocal);

        var editedDocument = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single(document => document.FilePath == "/tmp/edited.rav");
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            editedDocument.Id,
            SourceText.From(
                """
                class Edited {
                    func Stable(value: string) -> string {
                        let copy = value
                        return copy
                    }
                }
                """));

        workspace.TryApplyChanges(updatedSolution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        var updatedTree = updatedCompilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var updatedModel = updatedCompilation.GetSemanticModel(updatedTree);
        var updatedMethod = updatedTree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var updatedBlock = updatedMethod.DescendantNodes().OfType<BlockStatementSyntax>().Single();

        updatedCompilation.SourceDeclarationsDeclared.ShouldBeFalse();
        updatedModel.IsExecutableOwnerMarkedChangedForTesting(updatedMethod).ShouldBeTrue();

        var updatedBinder = updatedModel.GetIncrementalSemanticQueryBinderForTesting(updatedBlock);
        var updatedLifecycle = updatedModel.GetBinderLifecycleSnapshotForTesting(updatedBinder);

        updatedBinder.GetType().Name.ShouldBe("MethodBodyBinder");
        updatedBinder.ContainingSymbol.ShouldBeAssignableTo<MethodSymbol>().Name.ShouldBe("Stable");
        var updatedMethodBinder = updatedBinder.ParentBinder.ShouldBeAssignableTo<MethodBinder>();
        var updatedParameter = updatedMethodBinder.LookupSymbol("value").ShouldBeAssignableTo<ParameterSymbol>();
        updatedParameter.ShouldNotBeSameAs(initialParameter);
        updatedParameter.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("string");
        updatedMethodBinder.GetCachedParametersForTesting().Single().ShouldBeSameAs(updatedParameter);
        updatedMethodBinder.ScopeStateBuildCountForTesting.ShouldBe(1);
        var updatedBlockBinder = updatedBinder.ShouldBeAssignableTo<BlockBinder>();
        var updatedDeclarator = updatedBlock.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var updatedCopyLocal = updatedBlockBinder.BindDeclaredSymbol(updatedDeclarator).ShouldBeAssignableTo<LocalSymbol>();
        updatedCopyLocal.ShouldNotBeSameAs(initialCopyLocal);
        updatedCopyLocal.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("string");
        updatedBlockBinder.GetLocalForTesting("copy").ShouldBeSameAs(updatedCopyLocal);
        updatedBlockBinder.LocalStateVersionForTesting.ShouldBe(1);
        updatedBlockBinder
            .BindReferencedSymbol(GetIdentifier(updatedBlock, "value"))
            .Symbol
            .ShouldBeSameAs(updatedParameter);
        AssertSameLocalShape(
            updatedBlockBinder.BindReferencedSymbol(GetIdentifier(updatedBlock, "copy")).Symbol,
            updatedCopyLocal);
        updatedLifecycle.BinderType.ShouldBe("MethodBodyBinder");
        updatedLifecycle.NodeKind.ShouldBe(updatedBlock.Kind);
        updatedLifecycle.CacheKind.ShouldBe("ExactNode");
        updatedLifecycle.ContainingSymbolKey.ShouldNotBe(initialLifecycle.ContainingSymbolKey);
        updatedLifecycle.ParentBinderType.ShouldBe("MethodBinder");
        updatedLifecycle.ParentContainingSymbolKey.ShouldNotBe(initialLifecycle.ParentContainingSymbolKey);
        updatedCompilation.SourceDeclarationsComplete.ShouldBeFalse();
        updatedModel.RootBinderCreated.ShouldBeFalse();
    }

    private SourceText ApplyAndAssertStep(
        RavenWorkspace workspace,
        ProjectId projectId,
        SourceText source,
        string stepLabel,
        string referenceName,
        string expectedSymbolName,
        string expectedType)
    {
        var document = workspace.CurrentSolution.GetProject(projectId)!.Documents.Single(document => document.FilePath == "/tmp/edited.rav");
        var updatedSolution = workspace.CurrentSolution.WithDocumentText(document.Id, source);
        workspace.TryApplyChanges(updatedSolution);

        var compilation = workspace.GetCompilation(projectId);
        var tree = compilation.SyntaxTrees.Single(tree => tree.FilePath == "/tmp/edited.rav");
        var root = tree.GetRoot();
        var expectedTree = SyntaxTree.ParseText(source, tree.Options, tree.FilePath);

        output.WriteLine($"==== {stepLabel} source ====");
        output.WriteLine(source.ToString());
        output.WriteLine($"==== {stepLabel} workspace syntax tree ====");
        output.WriteLine(root.GetSyntaxTreeRepresentation(s_treeDumpOptions));

        root.ToFullString().ShouldBe(source.ToString());
        root.NormalizeWhitespace().ToFullString().ShouldBe(expectedTree.GetRoot().NormalizeWhitespace().ToFullString());

        var model = compilation.GetSemanticModel(tree);
        var returnStatement = root.DescendantNodes().OfType<ReturnStatementSyntax>().Single();
        var reference = GetIdentifier(returnStatement, referenceName);
        var symbol = model.GetSymbolInfo(reference).Symbol.ShouldBeAssignableTo<LocalSymbol>();
        symbol.Name.ShouldBe(expectedSymbolName);
        symbol.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe(expectedType);

        var diagnostics = model.GetDocumentDiagnostics()
            .Where(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            .Select(static diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")
            .ToArray();
        diagnostics.ShouldBeEmpty(string.Join(Environment.NewLine, diagnostics));

        var coldTree = SyntaxTree.ParseText(source, tree.Options, tree.FilePath);
        var coldCompilation = Compilation.Create(
            "cold",
            [coldTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var coldModel = coldCompilation.GetSemanticModel(coldTree);
        var coldReference = GetIdentifier(
            coldTree.GetRoot().DescendantNodes().OfType<ReturnStatementSyntax>().Single(),
            referenceName);
        var coldSymbol = coldModel.GetSymbolInfo(coldReference).Symbol.ShouldBeAssignableTo<LocalSymbol>();

        coldSymbol.Name.ShouldBe(symbol.Name);
        coldSymbol.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe(
            symbol.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        model.RootBinderCreated.ShouldBeFalse();

        return source;
    }

    private static string[] CaptureSemanticSnapshot(
        SemanticModel model,
        SyntaxTree tree,
        bool diagnosticsFirst)
    {
        var root = tree.GetRoot();
        string[]? diagnosticsBeforeQueries = diagnosticsFirst ? GetDiagnostics() : null;
        var entries = new List<string>();

        foreach (var method in root.DescendantNodes().OfType<MethodDeclarationSyntax>())
            entries.Add($"method@{method.Span}:{GetSymbolShape(model.GetDeclaredSymbol(method))}");

        foreach (var parameter in root.DescendantNodes().OfType<ParameterSyntax>())
            entries.Add($"parameter@{parameter.Span}:{GetSymbolShape(model.GetDeclaredSymbol(parameter))}");

        foreach (var declarator in root.DescendantNodes().OfType<VariableDeclaratorSyntax>())
            entries.Add($"declarator@{declarator.Span}:{GetSymbolShape(model.GetDeclaredSymbol(declarator))}");

        foreach (var identifier in root.DescendantNodes().OfType<IdentifierNameSyntax>())
        {
            var symbolInfo = model.GetSymbolInfo(identifier);
            var candidates = symbolInfo.CandidateSymbols
                .Select(GetSymbolShape)
                .OrderBy(static candidate => candidate, StringComparer.Ordinal);
            var typeInfo = model.GetTypeInfo(identifier);
            entries.Add(
                $"identifier@{identifier.Span}:{identifier.Identifier.ValueText}" +
                $":symbol={GetSymbolShape(symbolInfo.Symbol)}" +
                $":reason={symbolInfo.CandidateReason}" +
                $":candidates=[{string.Join(",", candidates)}]" +
                $":type={GetTypeShape(typeInfo.Type)}" +
                $":converted={GetTypeShape(typeInfo.ConvertedType)}");
        }

        var diagnosticsAfterQueries = GetDiagnostics();
        if (diagnosticsBeforeQueries is not null)
            diagnosticsAfterQueries.ShouldBe(diagnosticsBeforeQueries);

        entries.AddRange(diagnosticsAfterQueries.Select(static diagnostic => $"diagnostic:{diagnostic}"));
        return entries.ToArray();

        string[] GetDiagnostics() => model.GetDocumentDiagnostics()
            .Select(static diagnostic =>
                $"{diagnostic.Id}@{diagnostic.Location.SourceSpan}:{diagnostic.GetMessage()}")
            .OrderBy(static diagnostic => diagnostic, StringComparer.Ordinal)
            .ToArray();

        static string GetSymbolShape(Symbol? symbol)
        {
            if (symbol is null)
                return "<null>";

            var type = symbol switch
            {
                LocalSymbol local => local.Type,
                ParameterSymbol parameter => parameter.Type,
                MethodSymbol method => method.ReturnType,
                _ => null
            };
            return $"{symbol.Kind}:{symbol.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)}:{GetTypeShape(type)}";
        }

        static string GetTypeShape(TypeSymbol? type)
            => type?.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat) ?? "<null>";
    }

    private static void AssertSameLocalShape(Symbol? actualSymbol, LocalSymbol expectedLocal)
    {
        var actualLocal = actualSymbol.ShouldBeAssignableTo<LocalSymbol>();
        actualLocal.Name.ShouldBe(expectedLocal.Name);
        actualLocal.Type.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat).ShouldBe(
            expectedLocal.Type.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));
    }

    private static string[] GetDocumentDiagnosticSignaturesAfterQueries(
        string source,
        Action<SemanticModel, CompilationUnitSyntax>? query)
    {
        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "diagnostic-query-order",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var root = syntaxTree.GetRoot().ShouldBeAssignableTo<CompilationUnitSyntax>();

        query?.Invoke(model, root);

        return model.GetDocumentDiagnostics()
            .Select(static diagnostic =>
            {
                var span = diagnostic.Location.GetLineSpan();
                return $"{diagnostic.Id}@{span.StartLinePosition}-{span.EndLinePosition}:{diagnostic.GetMessage()}";
            })
            .OrderBy(static diagnostic => diagnostic, StringComparer.Ordinal)
            .ToArray();
    }

    private static string[] GetDocumentDiagnosticSignaturesAfterCompilationQueries(
        string source,
        Action<Compilation, SyntaxTree>? query)
    {
        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "diagnostic-compilation-query-order",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        query?.Invoke(compilation, syntaxTree);

        return compilation.GetDocumentDiagnostics(
                syntaxTree,
                analyzerOptions: null,
                CancellationToken.None)
            .Select(static diagnostic =>
            {
                var span = diagnostic.Location.GetLineSpan();
                return $"{diagnostic.Id}@{span.StartLinePosition}-{span.EndLinePosition}:{diagnostic.GetMessage()}";
            })
            .OrderBy(static diagnostic => diagnostic, StringComparer.Ordinal)
            .ToArray();
    }

    private static IEnumerable<ParameterSyntax> GetFunctionExpressionParameters(FunctionExpressionSyntax functionExpression)
    {
        switch (functionExpression)
        {
            case SimpleFunctionExpressionSyntax simple:
                yield return simple.Parameter;
                break;

            case ParenthesizedFunctionExpressionSyntax parenthesized:
                foreach (var parameter in parenthesized.ParameterList.Parameters)
                    yield return parameter;
                break;
        }
    }

    private static IdentifierNameSyntax GetIdentifier(SyntaxNode node, string name)
        => node.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == name);
}
