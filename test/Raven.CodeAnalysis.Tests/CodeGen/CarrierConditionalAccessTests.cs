using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class CarrierConditionalAccessTests
{
    [Theory]
    [InlineData("\n")]
    [InlineData("\r\n")]
    [Trait("Target", "Shared")]
    public void MemberContinuationSurvivesFormatting(string newline)
    {
        foreach (var separator in new[] { "", newline, " // next" + newline + "   ", newline + "/* next */" + newline })
        {
            var source = "let item = source()?" + separator + ".Next()?" + separator + ".Name?";
            var root = SyntaxTree.ParseText(source).GetRoot();
            foreach (var text in new[] { source, Formatter.Format(root).ToFullString() })
            {
                var tree = SyntaxTree.ParseText(text);
                Assert.Empty(tree.GetDiagnostics());
                var nodes = tree.GetRoot().DescendantNodes().ToArray();
                Assert.Equal(2, nodes.OfType<ConditionalAccessExpressionSyntax>().Count());
                Assert.IsType<ConditionalAccessExpressionSyntax>(Assert.Single(nodes.OfType<PropagateExpressionSyntax>()).Expression);
            }
        }
    }

    [Theory]
    [InlineData("let x = (source()?).Name")]
    [InlineData("let x = source()?;\n.Name")]
    [InlineData("let x = source()?\nlet y = 1")]
    [InlineData("let x = source()?\n(1)")]
    [InlineData("let x = source()?\n[1]")]
    [Trait("Target", "Shared")]
    public void StandaloneQuestionPropagates(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        var nodes = tree.GetRoot().DescendantNodes().ToArray();
        Assert.Single(nodes.OfType<PropagateExpressionSyntax>());
        Assert.Empty(nodes.OfType<ConditionalAccessExpressionSyntax>());
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void MemberTypeDeterminesWhetherToCompose()
    {
        const string code = """
            import System.*
            class User {
                public val Name: string = ""
                public val Account: Result<int, string> = .Ok(1)
                public val Item: Optional<int> = .None
                public func AccountWithError() -> Result<int, int> => .Failure(42)
                public func Nested() -> Result<Result<int, string>, string> => .Failure("outer")
            }
            extension UserExtensions for User {
                func Read<T>(value: T) -> Result<T, string> => .Ok(value)
            }
            func Check(user: Result<User, string>, maybe: Optional<User>) {
                val a: Result<string, string> = user?.Name
                val b: Result<int, string> = user?.Account
                val c: Result<int, string> = user?.Read(42)
                val d: Result<Result<int, int>, string> = user?.AccountWithError()
                val e: Result<Optional<int>, string> = user?.Item
                val f: Optional<int> = maybe?.Item
                val g: Optional<Result<int, string>> = maybe?.Read(42)
                val h: Result<Result<int, string>, string> = user?.Nested()
            }
            """;
        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("types", [tree], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        Assert.True(!errors.Any(), string.Join(Environment.NewLine, errors));
        var model = compilation.GetSemanticModel(tree);
        var declarations = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>()
            .Where(d => d.Initializer?.Value is ConditionalAccessExpressionSyntax).ToArray();
        Assert.Equal(8, declarations.Length);
        foreach (var declaration in declarations)
        {
            var local = Assert.IsAssignableFrom<ILocalSymbol>(model.GetDeclaredSymbol(declaration));
            var operation = model.GetOperation(declaration.Initializer!.Value);
            Assert.Equal(OperationKind.ConditionalAccess, operation!.Kind);
            Assert.True(SymbolEqualityComparer.Default.Equals(local.Type, operation.Type));
        }
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void OptionalPropertyComposesSomeAndNone()
    {
        const string code = """
            import System.*
            class Account {
                public var Id: Optional<int> = .None
                public static func Check() -> bool {
                    let account = Account()
                    var input: Optional<Account> = .None
                    if input?.Id is not .None { return false }
                    input = .Some(account)
                    if input?.Id is not .None { return false }
                    account.Id = .Some(42)
                    return input?.Id is .Some(42)
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("optionals", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        Assert.Equal(true, loaded.Assembly.GetType("Account")!.GetMethod("Check")!.Invoke(null, null));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    [Trait("Target", "DotNet")]
    public void ResultChainSkipsLaterCallsAndPreservesFailure(bool propagate)
    {
        var code = $$"""
            import System.*
            class Route {
                public static var Trace: int = 0
                private static func Mark(n: int) -> int {
                    Trace = Trace * 10 + n
                    return n
                }
                private static func Start(fail: int) -> Result<Route, int> {
                    _ = Mark(1)
                    if fail == 1 { return .Failure(1) }
                    return .Ok(Route())
                }
                private func Step(n: int, fail: int) -> Result<Route, int> {
                    _ = Mark(n)
                    if n == fail { return .Failure(n) }
                    return .Ok(self)
                }
                private static func Run(fail: int) -> Result<int, int> {
                    let chain = Start(fail)?
                        .Step(Mark(2), fail)?
                        .Step(Mark(3), fail)?
                        .Step(Mark(4), fail)?
                        .Step(Mark(5), fail){{(propagate ? "?" : "")}}
                    _ = Mark(6)
                    {{(propagate ? "" : "if chain is .Failure(let n) { return .Failure(n) }")}}
                    return .Ok(0)
                }
                public static func Check(fail: int) -> bool {
                    Trace = 0
                    let value = Run(fail)
                    if fail == 0 { return value is .Ok(0) }
                    return value is .Failure(let n) && n == fail
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("routes", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        var route = loaded.Assembly.GetType("Route", true)!;
        var traces = propagate ? new[] { 1223344556, 1, 122, 12233, 1223344, 122334455 }
            : new[] { 1223344556, 16, 1226, 122336, 12233446, 1223344556 };
        for (var fail = 0; fail < traces.Length; fail++)
        {
            Assert.Equal(true, route.GetMethod("Check")!.Invoke(null, [fail]));
            Assert.Equal(traces[fail], route.GetProperty("Trace")!.GetValue(null));
        }
    }
}
