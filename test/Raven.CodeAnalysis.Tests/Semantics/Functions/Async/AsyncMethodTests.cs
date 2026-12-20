using System;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class AsyncMethodTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("async func Make() -> Task<int> => 1", "function 'Make'")]
    [InlineData("async func Make() -> Task<int> { return 1 }", "function 'Make'")]
    [InlineData("class Data { public static async func Make() -> Task<int> => 1 }", "method 'Make'")]
    [InlineData("class Data { func Run() { async func Make() -> Task<int> => 1 } }", "local function 'Make'")]
    [InlineData("class Data { func Run() { async func Make() -> Task<int> { return 1 } } }", "local function 'Make'")]
    [InlineData("class Data { val Value: Task<int> { async get => 1 } }", "getter for 'Value'")]
    [InlineData("class Data { val Value: Task<int> { async get { return 1 } } }", "getter for 'Value'")]
    [InlineData("class Data { var Value: int { get => 1; async set { } } }", "setter for 'Value'")]
    [InlineData("class Data { var self[i: int]: Task<int> { async get => i } }", "indexer getter")]
    [InlineData("class Data { func Run() { let f: Func<Task<int>> = async () => 1 } }", "lambda expression")]
    public void MissingAwaitNamesSourceMemberAndHighlightsKeyword(string declaration, string description)
    {
        var source = "import System.*\nimport System.Threading.Tasks.*\n" + declaration;
        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
        var warning = Assert.Single(diagnostics.Where(d => d.Id == "RAV2706"));
        Assert.Equal(DiagnosticSeverity.Warning, warning.Severity);
        Assert.Same(tree, warning.Location.SourceTree);
        Assert.Equal(source.IndexOf("async", StringComparison.Ordinal), warning.Location.SourceSpan.Start);
        Assert.Equal("async".Length, warning.Location.SourceSpan.Length);
        Assert.Contains($"This async {description} has no 'await'", warning.GetMessage());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AsyncFunction_WithForwardUnionResult_ResolvesAcrossSourceOrder(bool reverse)
    {
        var function = SyntaxTree.ParseText("""
            import System.Threading.Tasks.*
            import Result.*
            async func Make() -> Task<Result<unit, MappingError>> { return Ok(()) }
            """);
        var types = SyntaxTree.ParseText("""
            union MappingError { case Schema(message: string) }
            union Result<T, E> { case Ok(value: T); case Error(error: E) }
            """);
        var compilation = CreateCompilation(reverse ? [types, function] : [function, types]);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var declaration = function.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(function).GetDeclaredSymbol(declaration));
        var task = Assert.IsAssignableFrom<NamedTypeSymbol>(method.ReturnType);
        Assert.Equal(SpecialType.System_Threading_Tasks_Task_T, task.OriginalDefinition.SpecialType);
        var result = Assert.IsAssignableFrom<NamedTypeSymbol>(Assert.Single(task.TypeArguments));
        Assert.Equal("MappingError", result.TypeArguments[1].Name);
    }

    [Fact]
    public void AsyncFunction_WithUnresolvedReturnType_StillReportsDiagnostic()
    {
        var (compilation, _) = CreateCompilation("async func Make() -> MissingTask { }");
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0103");
    }

    [Theory]
    [InlineData("Task")]
    [InlineData("ValueTask")]
    public void AsyncNonGenericTask_WithUnitReturn_ReportsDiagnostic(string taskType)
    {
        var source = $$"""
import System.Threading.Tasks.*
class C {
    async func Finish() -> {{taskType}} {
        await Task.Yield()
        return ()
    }
}
""";
        var (compilation, _) = CreateCompilation(source);
        Assert.Contains(compilation.GetDiagnostics(), diagnostic =>
            diagnostic.Descriptor == CompilerDiagnostics.AsyncTaskReturnCannotHaveExpression);
    }

    [Fact]
    public void AsyncMethod_WithoutReturnType_DefaultsToTask()
    {
        const string source = """
class C {
    async func f() {}
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var method = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = (MethodSymbol)model.GetDeclaredSymbol(method)!;
        Assert.True(symbol.IsAsync);
        Assert.Equal(SpecialType.System_Threading_Tasks_Task, symbol.ReturnType.SpecialType);
    }

    [Fact]
    public void AsyncMethod_WithoutReturnType_WithReturnExpression_ReportsTaskReturnDiagnostic()
    {
        const string source = """
class C {
    async func f() {
        return 42;
    }
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var method = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = (MethodSymbol)model.GetDeclaredSymbol(method)!;

        Assert.True(symbol.IsAsync);
        Assert.Equal(SpecialType.System_Threading_Tasks_Task, symbol.ReturnType.SpecialType);
        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.AsyncTaskReturnCannotHaveExpression);
    }

    [Fact]
    public void AsyncMethod_WithExplicitNonTaskReturnType_ReportsDiagnostic()
    {
        const string source = """
        class C {
            async func f() -> int {
                return 1;
            }
        }
        """;
        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Descriptor == CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike));
        Assert.Equal(CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike, diagnostic.Descriptor);
        Assert.Contains("int", diagnostic.GetMessage(), StringComparison.OrdinalIgnoreCase);
        Assert.Contains("Task<int>", diagnostic.GetMessage(), StringComparison.OrdinalIgnoreCase);
    }

    [Fact]
    public void AsyncMethod_WithExplicitNonTaskReturnTypeAndBareReturn_ReportsSingleDiagnostic()
    {
        const string source = """
        class C {
            async func f() -> int {
                return;
            }
        }
        """;
        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Descriptor == CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike));
        Assert.Equal(CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike, diagnostic.Descriptor);
    }

    [Fact]
    public void AsyncTaskMethod_WithReturnExpression_ReportsDiagnostic()
    {
        const string source = """
        import System.Threading.Tasks.*

        class C {
            async func f() {
                return Task.CompletedTask;
            }
        }
        """;
        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Descriptor == CompilerDiagnostics.AsyncLacksAwait));
        Assert.Equal(CompilerDiagnostics.AsyncLacksAwait, diagnostic.Descriptor);
    }

    [Fact]
    public void AsyncMethod_ExpressionBody_WithReturnValue_InferredTaskOfResult()
    {
        const string source = """
import System.Threading.Tasks.*

class C {
    async func f() -> Task<int> => await Task.FromResult(5);
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var method = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = (MethodSymbol)model.GetDeclaredSymbol(method)!;

        Assert.Equal(SpecialType.System_Threading_Tasks_Task_T, symbol.ReturnType.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void AsyncTaskOfIntMethod_WithIncompatibleReturnExpression_ReportsDiagnostic()
    {
        const string source = """
        import System.Threading.Tasks.*

        class C {
            async func f() -> Task<Int32> {
                return "oops";
            }
        }
        """;
        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(
            diagnostics,
            diagnostic =>
                diagnostic.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType ||
                diagnostic.Descriptor == CompilerDiagnostics.AsyncLacksAwait);
    }

    [Fact]
    public void AsyncTaskOfResult_BlockBody_AllowsTailExpressionWithoutReturn()
    {
        const string source = """
import System.Threading.Tasks.*

union Result<T, E> {
    case Ok(value: T)
    case Error(data: E)
}

class C {
    async func f(v: int) -> Task<Result<int, string>> {
        await Task.Yield()
        if v < 0 {
            return .Error("neg")
        }

        .Ok(v)
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void TopLevelAwait_PromotesSynthesizedMainToAsyncTask()
    {
        const string source = """
import System.Threading.Tasks.*

await Task.CompletedTask
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var program = GetSynthesizedProgram(compilation);
        var main = GetSynthesizedProgramMethod(program, "Main");
        var asyncMain = GetSynthesizedProgramMethod(program, "MainAsync");

        Assert.False(main.IsAsync);
        Assert.Equal(SpecialType.System_Unit, main.ReturnType.SpecialType);

        // Task belongs to a referenced framework assembly, not the source assembly.
        Assert.Null(program.ContainingAssembly.GetTypeByMetadataName("System.Threading.Tasks.Task"));
        Assert.Same(compilation.GetTypeByMetadataName("System.Threading.Tasks.Task"), asyncMain.ReturnType);
        Assert.True(asyncMain.IsAsync);
        Assert.Equal(SpecialType.System_Threading_Tasks_Task, asyncMain.ReturnType.SpecialType);

        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void TopLevelAwait_InVariableInitializer_PromotesSynthesizedMainToAsyncTask()
    {
        const string source = """
import System.Threading.Tasks.*

let value = await Task.FromResult(1)
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var program = GetSynthesizedProgram(compilation);
        var main = GetSynthesizedProgramMethod(program, "Main");
        var asyncMain = GetSynthesizedProgramMethod(program, "MainAsync");

        Assert.False(main.IsAsync);
        Assert.Equal(SpecialType.System_Unit, main.ReturnType.SpecialType);

        Assert.True(asyncMain.IsAsync);
        Assert.Equal(SpecialType.System_Threading_Tasks_Task, asyncMain.ReturnType.SpecialType);

        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void TopLevelAwait_InInvocationArgument_PromotesSynthesizedMainToAsyncTask()
    {
        const string source = """
import System.*
import System.Threading.Tasks.*

func Use(value: Int32) -> Int32 {
    return value
}

let result = Use(await Task.FromResult(1))
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var program = GetSynthesizedProgram(compilation);
        var main = GetSynthesizedProgramMethod(program, "Main");
        var asyncMain = GetSynthesizedProgramMethod(program, "MainAsync");

        Assert.False(main.IsAsync);
        Assert.Equal(SpecialType.System_Unit, main.ReturnType.SpecialType);

        Assert.True(asyncMain.IsAsync);
        Assert.Equal(SpecialType.System_Threading_Tasks_Task, asyncMain.ReturnType.SpecialType);

        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void TopLevelWithoutAwait_DoesNotProduceAsyncImplementation()
    {
        const string source = "let x = 0";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var program = GetSynthesizedProgram(compilation);
        var main = GetSynthesizedProgramMethod(program, "Main");

        Assert.False(main.IsAsync);
        Assert.Equal(SpecialType.System_Unit, main.ReturnType.SpecialType);
        Assert.Empty(program.GetMembers("MainAsync"));
    }

    [Fact]
    public void TopLevelAwait_WithReturnExpression_SynthesizesTaskOfInt()
    {
        const string source = """
import System.Threading.Tasks.*

return await Task.FromResult(1)
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var program = GetSynthesizedProgram(compilation);
        var main = GetSynthesizedProgramMethod(program, "Main");
        var asyncMain = GetSynthesizedProgramMethod(program, "MainAsync");

        Assert.Equal(SpecialType.System_Int32, main.ReturnType.SpecialType);
        var asyncReturn = Assert.IsAssignableFrom<NamedTypeSymbol>(asyncMain.ReturnType);
        Assert.Equal("Task`1", asyncReturn.MetadataName);
        var containingNamespace = Assert.IsAssignableFrom<NamespaceSymbol>(asyncReturn.ContainingNamespace);
        Assert.EndsWith("Tasks", containingNamespace.ToDisplayString(), StringComparison.Ordinal);
        Assert.Single(asyncReturn.TypeArguments);
        Assert.Equal(SpecialType.System_Int32, asyncReturn.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void TopLevelReturnUnit_SynthesizesUnitMain()
    {
        const string source = "return ()";

        var (compilation, _) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        compilation.EnsureSetup();

        var program = GetSynthesizedProgram(compilation);
        var main = GetSynthesizedProgramMethod(program, "Main");

        Assert.Equal(SpecialType.System_Unit, main.ReturnType.SpecialType);
        Assert.Empty(program.GetMembers("MainAsync"));
    }

    [Fact]
    public void TopLevelAwait_WithReturnUnit_SynthesizesTaskMain()
    {
        const string source = """
import System.Threading.Tasks.*

await Task.CompletedTask
return ()
""";

        var (compilation, _) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        compilation.EnsureSetup();

        var program = GetSynthesizedProgram(compilation);
        var main = GetSynthesizedProgramMethod(program, "Main");
        var asyncMain = GetSynthesizedProgramMethod(program, "MainAsync");

        Assert.Equal(SpecialType.System_Unit, main.ReturnType.SpecialType);
        Assert.Equal(SpecialType.System_Threading_Tasks_Task, asyncMain.ReturnType.SpecialType);
    }

    [Fact]
    public void TopLevelReturnWithoutExpression_ReportsExpressionExpected()
    {
        const string source = "return";

        var (compilation, _) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, d => d.Descriptor == CompilerDiagnostics.ExpressionExpected);
    }

    [Fact]
    public void AsyncFunction_WithExplicitNonTaskReturnType_ReportsDiagnostic()
    {
        const string source = """
        async func outer() -> string {
            return "done";
        }
        """;
        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Descriptor == CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike));
        Assert.Equal(CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike, diagnostic.Descriptor);
        Assert.Contains("string", diagnostic.GetMessage(), StringComparison.OrdinalIgnoreCase);
        Assert.Contains("Task<string>", diagnostic.GetMessage(), StringComparison.OrdinalIgnoreCase);
    }

    [Fact]
    public void AsyncFunction_WithIAsyncEnumerableReturnType_IsAccepted()
    {
        const string source = """
import System.Collections.Generic.*

async func Stream() -> IAsyncEnumerable<int> {
    yield 1
}
""";

        var (compilation, _) = CreateCompilation(source);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Descriptor == CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike);
    }

    [Fact]
    public void AsyncPropertyGetter_WithNonTaskType_ReportsDiagnostic()
    {
        const string source = """
import System.Threading.Tasks.*

class C {
    val Value: Int32 {
        async get { return 1 }
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, d => d.Descriptor == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext);
        var asyncDiagnostic = Assert.Single(diagnostics.Where(d => d.Descriptor == CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike));
        Assert.Contains("Int32", asyncDiagnostic.GetMessage(), StringComparison.OrdinalIgnoreCase);
    }

    [Fact]
    public void AsyncPropertyGetter_WithTaskType_IsAccepted()
    {
        const string source = """
import System.Threading.Tasks.*

class C {
    val Value: Task<int> {
        async get => await Task.FromResult(1)
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void AsyncPropertyGetter_WithUnresolvedType_ReportsAsyncDiagnostic()
    {
        const string source = """
class C {
    val Value: MissingTask {
        async get { return }
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, d => d.Descriptor == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext);
        var asyncDiagnostic = Assert.Single(diagnostics.Where(d => d.Descriptor == CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike));
        Assert.Contains("MissingTask", asyncDiagnostic.GetMessage(), StringComparison.OrdinalIgnoreCase);
    }

    [Fact]
    public void AsyncIndexerGetter_WithUnresolvedType_ReportsAsyncDiagnostic()
    {
        const string source = """
class C {
    var self[i: int]: MissingTask {
        async get { return }
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, d => d.Descriptor == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext);
        var asyncDiagnostic = Assert.Single(diagnostics.Where(d => d.Descriptor == CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike));
        Assert.Contains("MissingTask", asyncDiagnostic.GetMessage(), StringComparison.OrdinalIgnoreCase);
    }

    [Fact]
    public void AsyncExpressionBodiedGetter_WithCompletedTaskExpression_IsAccepted()
    {
        const string source = """
import System.Threading.Tasks.*

class C {
    val Value: Task {
        async get {
            return Task.CompletedTask
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);

        var model = compilation.GetSemanticModel(tree);
        var accessorSyntax = tree
            .GetRoot()
            .DescendantNodes()
            .OfType<AccessorDeclarationSyntax>()
            .Single();

        var accessorSymbol = Assert.IsType<SourceMethodSymbol>(model.GetDeclaredSymbol(accessorSyntax));
        Assert.True(accessorSymbol.IsAsync);
        Assert.Empty(compilation.GetDiagnostics(tree));
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void AsyncMethod_UseDeclaration_AcceptsAsyncDisposableAndSyncFallback()
    {
        const string source = """
import System.*
import System.Threading.Tasks.*

class C {
    async func Run() -> Task {
        use asyncOnly = AsyncOnly()
        use syncOnly = SyncOnly()
        await Task.CompletedTask
    }
}

class AsyncOnly : IAsyncDisposable {
    public func DisposeAsync() -> ValueTask => ValueTask.CompletedTask
}

class SyncOnly : IDisposable {
    public func Dispose() -> unit {}
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var method = tree.GetRoot()
            .DescendantNodes()
            .OfType<MethodDeclarationSyntax>()
            .Single(m => m.Identifier.ValueText == "Run");
        var body = Assert.IsType<BoundBlockStatement>(model.GetBoundNode(method.Body!));

        Assert.Equal(
            ["asyncOnly", "syncOnly"],
            body.LocalsToDispose.Select(local => local.Name));
    }

    private static NamedTypeSymbol GetSynthesizedProgram(Compilation compilation)
    {
        return Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.SourceGlobalNamespace
                .GetMembers("Program")
                .First(symbol => symbol.Locations.Any(static location => location.IsInSource)));
    }

    private static MethodSymbol GetSynthesizedProgramMethod(NamedTypeSymbol program, string methodName)
    {
        return Assert.IsAssignableFrom<MethodSymbol>(
            program.GetMembers(methodName)
                .First(symbol => symbol.Locations.Any(static location => location.IsInSource)));
    }
}
