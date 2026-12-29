using System;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class FunctionTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("func F(value: int) -> int => value", false)]
    [InlineData("func F(value: int) -> int => value", true)]
    [InlineData("let n = F(1)\nfunc F(value: int) -> int => value", false)]
    [InlineData("let n = F(1)\nfunc F(value: int) -> int => value", true)]
    [InlineData("class C { func M() { func F(value: int) -> int => value } }", false)]
    [InlineData("class C { func M() { func F(value: int) -> int => value } }", true)]
    [InlineData("class C { class D { func M() { func F(value: int) -> int => value } } }", false)]
    [InlineData("class C { class D { func M() { func F(value: int) -> int => value } } }", true)]
    public void FunctionParameterSharesMethodContainer(string source, bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));
        var parameter = Assert.Single(method.Parameters);
        Assert.NotNull(method.ContainingType);
        Assert.Same(method, parameter.ContainingSymbol);
        Assert.Same(method.ContainingType, parameter.ContainingType);
        Assert.Same(method.ContainingNamespace, parameter.ContainingNamespace);
        Assert.Same(parameter, model.GetDeclaredSymbol(declaration.ParameterList.Parameters[0]));
    }

    [Fact]
    public void Function_WithDiscardParameters_BindsParameterSlots()
    {
        var source = """
func ignore(_: int, _: string) { }
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var function = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(function));

        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        Assert.Equal(2, symbol.Parameters.Length);
        Assert.All(symbol.Parameters, parameter => Assert.Equal("_", parameter.Name));
        Assert.All(
            function.ParameterList.Parameters,
            parameter => Assert.IsAssignableFrom<ParameterSymbol>(model.GetDeclaredSymbol(parameter)));
    }

    [Fact]
    public void Function_WithoutReturnType_DefaultsToVoid()
    {
        var source = """
func outer() {
    func inner() { }
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var inner = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single(l => l.Identifier.Text == "inner");
        var symbol = (MethodSymbol)model.GetDeclaredSymbol(inner)!;
        Assert.Equal(SpecialType.System_Unit, symbol.ReturnType.SpecialType);
    }

    [Fact]
    public void AsyncFunction_WithoutReturnType_DefaultsToTask()
    {
        var source = """
func outer() {
    async func inner() { }
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var inner = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single(l => l.Identifier.Text == "inner");
        var symbol = (MethodSymbol)model.GetDeclaredSymbol(inner)!;
        Assert.True(symbol.IsAsync);
        Assert.Equal(SpecialType.System_Threading_Tasks_Task, symbol.ReturnType.SpecialType);
    }

    [Fact]
    public void AsyncFunction_WithoutReturnType_WithReturnExpression_DefaultsToTask()
    {
        var source = """
func outer() {
    async func inner() {
        return 1
    }
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var inner = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single(l => l.Identifier.Text == "inner");
        var symbol = (MethodSymbol)model.GetDeclaredSymbol(inner)!;

        Assert.True(symbol.IsAsync);
        Assert.Equal(
            "class System.Threading.Tasks.Task",
            symbol.ReturnType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == CompilerDiagnostics.AsyncLacksAwait.Id);
    }

    [Fact]
    public void Function_WithTupleAndFunctionSignature_BindsWithBindTypeSyntaxPath()
    {
        var source = """
func outer() {
    func inner(callback: (int, string) -> bool) -> (left: int, right: string) {
        return (1, "ok")
    }
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var inner = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single(l => l.Identifier.Text == "inner");
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(inner));

        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var parameter = Assert.Single(symbol.Parameters);
        var callbackType = Assert.IsAssignableFrom<NamedTypeSymbol>(parameter.Type);
        Assert.Equal(TypeKind.Delegate, callbackType.TypeKind);
        var invoke = callbackType.GetDelegateInvokeMethod();
        Assert.NotNull(invoke);
        Assert.Equal(SpecialType.System_Boolean, invoke!.ReturnType.SpecialType);
        Assert.Equal(2, invoke.Parameters.Length);
        Assert.Equal(SpecialType.System_Int32, invoke.Parameters[0].Type.SpecialType);
        Assert.Equal(SpecialType.System_String, invoke.Parameters[1].Type.SpecialType);

        var tupleReturn = Assert.IsAssignableFrom<TupleTypeSymbol>(symbol.ReturnType);
        Assert.Equal(2, tupleReturn.TupleElements.Length);
        Assert.Equal("left", tupleReturn.TupleElements[0].Name);
        Assert.Equal(SpecialType.System_Int32, tupleReturn.TupleElements[0].Type.SpecialType);
        Assert.Equal("right", tupleReturn.TupleElements[1].Name);
        Assert.Equal(SpecialType.System_String, tupleReturn.TupleElements[1].Type.SpecialType);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("class")]
    [InlineData("struct")]
    [InlineData("record")]
    [InlineData("record struct")]
    public void LocalTypeHasOneParameterlessConstructor(string kind)
    {
        var (compilation, tree) = CreateCompilation($"func outer() {{ {kind} Local {{ }} }}");
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var declaration = tree.GetRoot().DescendantNodes().OfType<TypeDeclarationSyntax>().Single();
        var model = compilation.GetSemanticModel(tree);
        var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        Assert.Single(symbol.InstanceConstructors, constructor => constructor.Parameters.IsEmpty);
    }

    [Fact]
    public void Function_LocalStructDeclaration_IsVisibleToAdjacentLocalFunction_AndBinds()
    {
        const string source = """
func outer() -> int {
    func makeBox() -> CounterBox {
        return CounterBox(42)
    }

    struct CounterBox(public val value: int) { }

    let box = makeBox()
    return box.value
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var localStruct = tree.GetRoot().DescendantNodes().OfType<StructDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(localStruct));
        Assert.Equal(TypeKind.Struct, symbol.TypeKind);
    }

    [Fact]
    public void GenericFunction_CanInferTypeArgumentsForInvocation()
    {
        var source = """
import System.Threading.Tasks.*

async func Test<T>(value: T) -> Task<T> {
    await Task.Delay(10)
    return value
}

async func Outer() -> Task<int> {
    let result = await Test(42)
    return result
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);

        var functions = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().ToArray();
        var testFunction = functions.Single(f => f.Identifier.Text == "Test");
        var testSymbol = Assert.IsType<SourceMethodSymbol>(model.GetDeclaredSymbol(testFunction));
        Assert.True(testSymbol.IsGenericMethod);
        Assert.Single(testSymbol.TypeParameters);
        Assert.Equal("T", testSymbol.TypeParameters[0].Name);
        Assert.Equal(
            "class System.Threading.Tasks.Task<T>",
            testSymbol.ReturnType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));

        var invocation = tree
            .GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(i => i.Expression is IdentifierNameSyntax id && id.Identifier.Text == "Test");
        var symbolInfo = model.GetSymbolInfo(invocation);
        var invokedSymbol = Assert.IsAssignableFrom<MethodSymbol>(symbolInfo.Symbol);
        Assert.Equal(testSymbol, invokedSymbol.OriginalDefinition);
        Assert.Single(invokedSymbol.TypeArguments);
        Assert.Equal(
            compilation.GetSpecialType(SpecialType.System_Int32),
            invokedSymbol.TypeArguments[0]);

        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error && d.Id != CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id);
    }

    [Fact]
    public void DuplicateFunction_DiagnosticReported()
    {
        var source = """
func test() {}
func test() {}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var funcs = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().ToArray();
        _ = model.GetDeclaredSymbol(funcs[0]);
        _ = model.GetDeclaredSymbol(funcs[1]);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Descriptor == CompilerDiagnostics.FunctionAlreadyDefined);
    }

    [Fact]
    public void Function_WithAttribute_BindsDeclaredAttributes()
    {
        var source = """
[System.Obsolete]
func test() {}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var function = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var symbol = Assert.IsType<SourceMethodSymbol>(model.GetDeclaredSymbol(function));
        var attributes = symbol.GetAttributes();

        Assert.Contains(attributes, static a => a.AttributeClass?.Name is "ObsoleteAttribute");
    }

    [Fact]
    public void FunctionStatement_CapturesOuterLocal_ByDefault()
    {
        const string source = """
func Main() {
    let x: int = 2

    func Foo() {
        let v = x
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var function = tree.GetRoot()
            .DescendantNodes()
            .OfType<FunctionStatementSyntax>()
            .Single(f => f.Identifier.ValueText == "Foo");

        var captures = model.GetCapturedVariables(function);
        Assert.Contains(captures, static s => s is LocalSymbol { Name: "x" });
    }

    [Fact]
    public void TopLevelFunctionStatement_WithoutTopLevelExecutableStatements_CaptureQuery_DoesNotBindBodyOrCompleteSourceDeclarations()
    {
        const string source = """
func Main() {
    let point = (5, 1)
    let text = DescribePoint(point)
}

func DescribePoint(point: (int, int)) -> string {
    return "$point"
}
""";

        var tree = SyntaxTree.ParseText(source);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.ConsoleApplication,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options);
        var model = compilation.GetSemanticModel(tree);
        var function = tree.GetRoot()
            .DescendantNodes()
            .OfType<FunctionStatementSyntax>()
            .Single(f => f.Identifier.ValueText == "DescribePoint");

        Assert.False(compilation.SourceDeclarationsComplete);
        var before = instrumentation.Setup.CaptureSnapshot();

        var capturesBySyntax = model.GetCapturedVariables(function);

        var delta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            before);
        Assert.Empty(capturesBySyntax);
        Assert.Equal(0, delta.EnsureSourceDeclarationsCompleteCalls);
        Assert.False(compilation.SourceDeclarationsComplete);

        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(function));
        Assert.False(compilation.SourceDeclarationsComplete);
        before = instrumentation.Setup.CaptureSnapshot();

        var capturesBySymbol = model.GetCapturedVariables(symbol);

        delta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            before);
        Assert.Empty(capturesBySymbol);
        Assert.Equal(0, delta.EnsureSourceDeclarationsCompleteCalls);
    }

    [Fact]
    public void TopLevelFunctionStatement_WithTopLevelExecutableStatements_CanCaptureTopLevelLocal()
    {
        const string source = """
let prefix = "point"

func DescribePoint(point: (int, int)) -> string {
    return "$prefix $point"
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var function = tree.GetRoot()
            .DescendantNodes()
            .OfType<FunctionStatementSyntax>()
            .Single(f => f.Identifier.ValueText == "DescribePoint");

        var captures = model.GetCapturedVariables(function);

        Assert.Contains(captures, static symbol => symbol is LocalSymbol { Name: "prefix" });
    }

    [Fact]
    public void TopLevelFunctionStatement_InFileScopedNamespaceWithExecutableStatements_CanCaptureTopLevelLocal()
    {
        const string source = """
namespace App

let prefix = "point"

func DescribePoint(point: (int, int)) -> string {
    return "$prefix $point"
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var function = tree.GetRoot()
            .DescendantNodes()
            .OfType<FunctionStatementSyntax>()
            .Single(f => f.Identifier.ValueText == "DescribePoint");

        var captures = model.GetCapturedVariables(function);

        Assert.Contains(captures, static symbol => symbol is LocalSymbol { Name: "prefix" });
    }

    [Fact]
    public void StaticFunctionStatement_DoesNotCaptureOuterLocal()
    {
        const string source = """
func Main() {
    let x: int = 2

    static func Foo() {
        let v = x
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);

        Assert.Contains(
            compilation.GetDiagnostics(),
            static d => d.Descriptor == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext &&
                        d.GetMessage().Contains("'x' is not in scope."));
    }

    [Fact]
    public void StaticMember_SelfExpression_ProducesDiagnostic()
    {
        const string source = """
class Program {
    static func Main() -> int {
        return self.value
    }

    val value: int {
        get => 1
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");

        Assert.Contains(
            compilation.GetDiagnostics(),
            static d => d.Descriptor == CompilerDiagnostics.SelfNotAvailableInStaticContext);
    }

    [Fact]
    public void StaticFunctionStatement_SelfExpression_ProducesDiagnostic()
    {
        const string source = """
class Program {
    func Main() -> int {
        static func Inner() -> int {
            return self.value
        }

        return Inner()
    }

    val value: int {
        get => 1
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");

        Assert.Contains(
            compilation.GetDiagnostics(),
            static d => d.Descriptor == CompilerDiagnostics.SelfNotAvailableInStaticContext);
    }

    [Fact]
    public void FunctionStatement_InMethodBody_CapturesOuterLocal()
    {
        const string source = """
class Program {
    public static func Run() -> int {
        let x: int = 2

        func Foo() -> int {
            return x
        }

        return Foo()
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var function = tree.GetRoot()
            .DescendantNodes()
            .OfType<FunctionStatementSyntax>()
            .Single(f => f.Identifier.ValueText == "Foo");

        var captures = model.GetCapturedVariables(function);
        Assert.Contains(captures, static s => s is LocalSymbol { Name: "x" });
    }

    [Fact]
    public void FunctionStatement_DoesNotCaptureLocalsDeclaredInNestedFunctionExpression()
    {
        const string source = """
class Program {
    static func Run() -> () {
        let f = func Fib(n: int) -> int {
            let x = if n < 2
                n
            else
                Fib(n - 1) + Fib(n - 2)
            x
        }
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var run = tree.GetRoot()
            .DescendantNodes()
            .OfType<MethodDeclarationSyntax>()
            .Single(f => f.Identifier.ValueText == "Run");
        var runSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(run));

        var captures = model.GetCapturedVariables(runSymbol);
        Assert.DoesNotContain(captures, static s => s is LocalSymbol { Name: "x" });
    }

    [Fact]
    public void CapturedLocal_InMethodBody_IsReportedAsCapturedVariable()
    {
        const string source = """
class Program {
    public static func Run() -> int {
        let x: int = 2

        func Foo() -> int {
            return x
        }

        return Foo()
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var localDeclarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(d => d.Identifier.ValueText == "x");
        var localSymbol = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(localDeclarator));

        Assert.True(model.IsCapturedVariable(localSymbol));
    }

    [Fact]
    public void TopLevelFunctionLocalDeclaration_HasFunctionContainingSymbol()
    {
        const string source = """
func GetConnectionString() -> string {
    let trimmed = "value"
    return trimmed
}
""";

        var tree = SyntaxTree.ParseText(source);
        var instrumentation = new PerformanceInstrumentation();
        var compilation = CreateCompilation(
            tree,
            new CompilationOptions(
                OutputKind.ConsoleApplication,
                performanceInstrumentation: instrumentation));
        var model = compilation.GetSemanticModel(tree);
        var localDeclarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(d => d.Identifier.ValueText == "trimmed");

        var before = instrumentation.Setup.CaptureSnapshot();
        var localSymbol = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(localDeclarator));
        var delta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            before);
        var containingMethod = Assert.IsAssignableFrom<MethodSymbol>(localSymbol.ContainingSymbol);

        Assert.Equal("GetConnectionString", containingMethod.Name);
        Assert.Equal(0, delta.EnsureSourceDeclarationsDeclaredCalls);
        Assert.Equal(0, delta.EnsureSourceDeclarationsCompleteCalls);
        Assert.False(compilation.SourceDeclarationsDeclared);
        Assert.False(compilation.SourceDeclarationsComplete);
    }

    [Fact]
    public void SemanticModel_ReportsCapturedVariable_ForIdentifier()
    {
        const string source = """
func Main() {
    let x: int = 2

    func Foo() {
        let v = x
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);

        var xIdentifier = tree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(id => id.Identifier.ValueText == "x");

        var symbol = model.GetSymbolInfo(xIdentifier).Symbol;
        Assert.NotNull(symbol);
        Assert.True(model.IsCapturedVariable(symbol!));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void LocalFunction_DoesNotLeakOutOfNestedBlock(bool diagnosticsFirst)
    {
        const string source = """
            func Main() -> int {
                let inside = {
                    func Hidden(value: int) -> int { value }
                    Hidden(1)
                }

                Hidden(2)
            }
            """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var model = compilation.GetSemanticModel(tree);
        var invocations = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
            .Where(static invocation => invocation.Expression.ToString() == "Hidden")
            .ToArray();

        var outsideInfo = model.GetSymbolInfo(invocations[1]);
        Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(invocations[0]).Symbol);
        Assert.Null(outsideInfo.Symbol);
        Assert.Contains(
            compilation.GetDiagnostics(),
            static diagnostic => diagnostic.Descriptor == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext);
    }
}
