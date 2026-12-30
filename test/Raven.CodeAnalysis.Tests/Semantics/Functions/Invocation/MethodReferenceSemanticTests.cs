using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class MethodReferenceSemanticTests : CompilationTestBase
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData("Probe.F", false)]
    [InlineData("(Probe.F)", true)]
    [InlineData("Probe.Id", false)]
    [InlineData("Probe.Id", true)]
    [InlineData("Probe.Wrong", false)]
    [InlineData("Probe.Wrong", true)]
    [InlineData("Probe.Id", false, true)]
    [InlineData("Probe.Wrong", false, true)]
    public void DotNet_CastOperandReportsDelegateSelection(string operand, bool diagnosticsFirst, bool tryFirst = false)
    {
        var source = $$"""
            class Probe {
                static func F(x: int) -> int => x
                static func F(x: string) -> string => x
                static func Id<T>(x: T) -> T => x
                static func Wrong(x: string) -> string => x
            }

            func Main() -> unit {
                let callback = (System.Func<int, int>){{operand}}
            }
            """;
        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var model = compilation.GetSemanticModel(tree);
        var access = GetMemberAccess(tree, operand.Trim('(', ')'));
        SymbolInfo info;
        if (tryFirst)
            Assert.True(model.TryGetSymbolInfo(access, out info));
        else
            info = model.GetSymbolInfo(access);
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        if (operand == "Probe.Wrong")
        {
            Assert.Equal("RAV2203", Assert.Single(errors).Id);
            Assert.Null(info.Symbol);
            Assert.Equal(CandidateReason.OverloadResolutionFailure, info.CandidateReason);
            Assert.Single(info.CandidateSymbols);
        }
        else
        {
            Assert.Empty(errors);
            var method = Assert.IsAssignableFrom<MethodSymbol>(info.Symbol);
            Assert.Equal(SpecialType.System_Int32, Assert.Single(method.Parameters).Type.SpecialType);
            Assert.Equal(SpecialType.System_Int32, method.ReturnType.SpecialType);
            Assert.Equal(CandidateReason.None, info.CandidateReason);
        }
        Assert.True(model.TryGetSymbolInfo(access, out var cached));
        Assert.Equal(info.CandidateReason, cached.CandidateReason);
        Assert.True(SymbolEqualityComparer.Default.Equals(info.Symbol, cached.Symbol));
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DotNet_TargetTypedMethodGroupSelectsOverloadAcrossQueryOrder(bool tryFirst, bool diagnosticsFirst)
    {
        const string source = """
            class Logger {
                static func Log(value: int) -> unit {}
                static func Log(value: string) -> unit {}
            }

            func Main() -> unit {
                let callback: System.Action<string> = Logger.Log
            }
            """;
        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var access = GetMemberAccess(tree, "Logger.Log");
        if (tryFirst)
        {
            Assert.True(model.TryGetSymbolInfo(access, out var first));
            Assert.Equal("Logger.Log(string)", FormatSignature(Assert.IsAssignableFrom<MethodSymbol>(first.Symbol)));
        }

        var selected = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(access).Symbol);
        Assert.Equal("Logger.Log(string)", FormatSignature(selected));
        Assert.True(model.TryGetSymbolInfo(access, out var info));
        Assert.True(SymbolEqualityComparer.Default.Equals(selected, info.Symbol));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void MethodGroupWithoutTargetContext_ReportsCandidates()
    {
        const string source = """
class Logger {
    public static func Log(value: string) -> unit {}
    public static func Log(value: int) -> unit {}
}

func Main() -> () {
    Logger.Log
}
""";

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var memberAccess = GetMemberAccess(tree, "Logger.Log");

        var bound = model.GetBoundNode(memberAccess);
        Assert.IsType<BoundMethodGroupExpression>(bound);

        var methodGroup = (BoundMethodGroupExpression)bound;
        Assert.Null(methodGroup.SelectedMethod);
        Assert.Equal(2, methodGroup.Methods.Length);

        var info = model.GetSymbolInfo(memberAccess);

        Assert.Null(info.Symbol);
        Assert.Equal(CandidateReason.OverloadResolutionFailure, info.CandidateReason);

        var candidates = info.CandidateSymbols
            .OfType<MethodSymbol>()
            .Select(FormatSignature)
            .OrderBy(value => value)
            .ToArray();

        Assert.Equal(new[] { "Logger.Log(int)", "Logger.Log(string)" }, candidates);
    }

    [Fact]
    public void TopLevelFunctionInvocation_WithOverloads_ReportsCandidatesWithoutDiagnostics()
    {
        const string source = """
class Payload {
}

func Foo() -> unit {
}

func Foo(value: Payload) -> unit {
}

func Main() -> unit {
    Foo()
}
""";

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var info = model.GetSymbolInfo(invocation);

        Assert.NotNull(info.Symbol);
        Assert.Equal("NamespaceMembers.Foo()", FormatSignature((MethodSymbol)info.Symbol!));

        var candidates = info.CandidateSymbols
            .OfType<MethodSymbol>()
            .Select(FormatSignature)
            .OrderBy(value => value)
            .ToArray();

        Assert.Equal(new[] { "NamespaceMembers.Foo()", "NamespaceMembers.Foo(Payload)" }, candidates);
    }

    [Fact]
    public void MethodGroupWithExplicitDelegate_ReturnsSelectedMethod()
    {
        const string source = """
import System.*

class Logger {
    public static func Log(value: string) -> unit {}
    public static func Log(value: int) -> unit {}
}

func Main() -> () {
    let callback: System.Action<string> = Logger.Log
}
""";

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var memberAccess = GetMemberAccess(tree, "Logger.Log");

        var bound = model.GetBoundNode(memberAccess);
        var delegateCreation = Assert.IsType<BoundDelegateCreationExpression>(bound);
        var methodGroup = Assert.IsType<BoundMethodGroupExpression>(delegateCreation.MethodGroup);
        Assert.Equal(2, methodGroup.Methods.Length);
        Assert.NotNull(delegateCreation.Method);

        var info = model.GetSymbolInfo(memberAccess);

        Assert.Equal(CandidateReason.None, info.CandidateReason);
        Assert.NotNull(info.Symbol);
        Assert.Equal("Logger.Log(string)", FormatSignature((MethodSymbol)info.Symbol!));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void MethodGroupConversion_PrefersEquivalentNonGenericMethod(
        bool reverseDeclarations,
        bool diagnosticsFirst)
    {
        var methods = reverseDeclarations
            ? """
                static func Project<T>(value: T) -> T { value }
                static func Project(value: int) -> int { value }
                """
            : """
                static func Project(value: int) -> int { value }
                static func Project<T>(value: T) -> T { value }
                """;
        var source = $$"""
            import System.*

            class Calculator {
                {{methods}}
            }

            func Main() -> () {
                let callback: Func<int, int> = Calculator.Project
            }
            """;

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));
        if (diagnosticsFirst)
            Assert.Empty(compilation.GetDiagnostics());

        var model = compilation.GetSemanticModel(tree);
        var memberAccess = GetMemberAccess(tree, "Calculator.Project");
        var creation = Assert.IsType<BoundDelegateCreationExpression>(model.GetBoundNode(memberAccess));
        var selected = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(memberAccess).Symbol);

        Assert.Same(creation.Method, selected);
        Assert.False(selected.IsGenericMethod);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(selected.Parameters).Type.SpecialType);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ImportedNamespaceFunctionReference_RetainsGenericAndNonGenericOverloadSet(bool diagnosticsFirst)
    {
        var membersTree = SyntaxTree.ParseText("""
            namespace Utilities

            public func Project(value: int) -> int { value }
            public func Project<T>(value: T) -> T { value }
            """);
        var consumerTree = SyntaxTree.ParseText("""
            import System.*
            import Utilities.*

            func Main() -> unit {
                let callback: Func<int, int> = Project
            }
            """);
        var compilation = CreateCompilation(
            [membersTree, consumerTree],
            options: new CompilationOptions(OutputKind.ConsoleApplication));
        if (diagnosticsFirst)
            Assert.Empty(compilation.GetDiagnostics());

        var model = compilation.GetSemanticModel(consumerTree);
        var reference = consumerTree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "Project");
        var info = model.GetSymbolInfo(reference);
        var selected = Assert.IsAssignableFrom<MethodSymbol>(info.Symbol);
        var candidates = info.CandidateSymbols.OfType<MethodSymbol>().ToArray();

        Assert.False(selected.IsGenericMethod);
        Assert.Equal(2, candidates.Length);
        Assert.Single(candidates, static method => !method.IsGenericMethod);
        Assert.Single(candidates, static method => method.IsGenericMethod);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void MethodGroupWithSingleCandidate_InferredDelegateReturnsMethod()
    {
        const string source = """
class Calculator {
    public static func Add(x: int, y: int) -> int { x + y }
}

func Main() -> () {
    let add = Calculator.Add
}
""";

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var memberAccess = GetMemberAccess(tree, "Calculator.Add");

        var bound = model.GetBoundNode(memberAccess);
        Assert.IsType<BoundDelegateCreationExpression>(bound);

        var delegateCreation = (BoundDelegateCreationExpression)bound;
        Assert.NotNull(delegateCreation.Method);
        Assert.Equal("Calculator.Add(int, int)", FormatSignature(delegateCreation.Method!));

        var info = model.GetSymbolInfo(memberAccess);

        Assert.Equal(CandidateReason.None, info.CandidateReason);
        Assert.NotNull(info.Symbol);
        Assert.Equal("Calculator.Add(int, int)", FormatSignature((MethodSymbol)info.Symbol!));

        var candidate = Assert.Single(info.CandidateSymbols.OfType<MethodSymbol>());
        Assert.Equal("Calculator.Add(int, int)", FormatSignature(candidate));
    }

    [Fact]
    public void TopLevelFunctionReference_WithSingleCandidate_InferredDelegateCanBeInvoked()
    {
        const string source = """
let project = Project
let result = project(2)

func Project(value: int) -> int {
    value + 1
}
""";

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(System.Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var projectReference = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "Project");

        var bound = model.GetBoundNode(projectReference);
        var delegateCreation = Assert.IsType<BoundDelegateCreationExpression>(bound);
        Assert.NotNull(delegateCreation.Method);
        Assert.Equal("Program.Project(int)", FormatSignature(delegateCreation.Method!));

        var info = model.GetSymbolInfo(projectReference);
        Assert.Equal(CandidateReason.None, info.CandidateReason);
        Assert.Equal("Program.Project(int)", FormatSignature(Assert.IsAssignableFrom<MethodSymbol>(info.Symbol)));

        var invocation = root.DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        Assert.Equal(SpecialType.System_Int32, boundInvocation.Type.SpecialType);

        var resultDeclarator = root.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(declarator => declarator.Identifier.ValueText == "result");
        var resultLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(resultDeclarator));
        Assert.Equal(SpecialType.System_Int32, resultLocal.Type.SpecialType);
    }

    private static string FormatSignature(MethodSymbol method)
    {
        var containingType = method.ContainingType?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat) ?? method.Name;
        var parameters = string.Join(", ", method.Parameters.Select(parameter => parameter.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat)));
        return parameters.Length == 0
            ? $"{containingType}.{method.Name}()"
            : $"{containingType}.{method.Name}({parameters})";
    }

    private static MemberAccessExpressionSyntax GetMemberAccess(SyntaxTree tree, string text)
    {
        return tree
            .GetRoot()
            .DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Single(node => node.ToString() == text);
    }
}
