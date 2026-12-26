using System;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using Shouldly;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class ForStatementSemanticTests : CompilationTestBase
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData("IEnumerable", false)]
    [InlineData("IEnumerable", true)]
    [InlineData("IAsyncEnumerable", false)]
    [InlineData("IAsyncEnumerable", true)]
    public void DotNet_LoopVariableUsesEnumeratorElementDespiteSequenceNameCollision(string name, bool diagnosticsFirst)
    {
        var source = $$"""
            class {{name}}<T> {
                func GetEnumerator() -> System.Collections.Generic.List<int>.Enumerator {
                    return System.Collections.Generic.List<int>().GetEnumerator()
                }
            }

            class Runner {
                func Run(values: {{name}}<string>) {
                    for item in values {
                        let copy = item
                    }
                }
            }
            """;
        var (compilation, tree) = CreateCompilation(source);
        if (diagnosticsFirst)
            compilation.GetDiagnostics().ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var reference = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "item" && identifier.Parent is not ForStatementSyntax);
        model.TryGetSymbolInfo(reference, out var info).ShouldBeTrue();
        info.Symbol.ShouldBeAssignableTo<LocalSymbol>().Type.SpecialType.ShouldBe(SpecialType.System_Int32);
        model.GetTypeInfo(reference).Type!.SpecialType.ShouldBe(SpecialType.System_Int32);
        compilation.GetDiagnostics().ShouldBeEmpty();
        model.GetSymbolInfo(reference).Symbol.ShouldBeAssignableTo<LocalSymbol>().Type.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Fact]
    public void For_WithDiscardTarget_DoesNotCreateLocal()
    {
        const string source = """
import System.Collections.Generic.*

let numbers = List<System.Int32>()

for _ in numbers {
    let value = 0
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();

        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        boundFor.Local.ShouldBeNull();
        boundFor.Iteration.ElementType.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Fact]
    public void For_WithExplicitLetDiscardTarget_DoesNotCreateLocal()
    {
        const string source = """
import System.Collections.Generic.*

let numbers = List<System.Int32>()

for let _ in numbers {
    let value = 0
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();

        forStatement.BindingKeyword.Kind.ShouldBe(SyntaxKind.LetKeyword);

        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        boundFor.Local.ShouldBeNull();
        boundFor.Iteration.ElementType.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Fact]
    public void For_WithoutTarget_DoesNotCreateLocal()
    {
        const string source = """
import System.Collections.Generic.*

let numbers = List<System.Int32>()

for in numbers {
    let value = 0
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();

        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        boundFor.Local.ShouldBeNull();
        boundFor.Iteration.ElementType.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Fact]
    public void For_WithExplicitLetIdentifierTarget_CreatesLocal()
    {
        const string source = """
import System.Collections.Generic.*

let numbers = List<System.Int32>()

for let number in numbers {
    let copy = number
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();

        forStatement.BindingKeyword.Kind.ShouldBe(SyntaxKind.LetKeyword);

        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        boundFor.Local.ShouldNotBeNull();
        boundFor.Local!.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Fact]
    public void For_WithTypedIdentifierTarget_UsesAnnotatedLocalType()
    {
        const string source = """
let numbers = [|1, 2, 3|]

for number: long in numbers {
    let copy = number
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var designation = forStatement.Target!
            .DescendantNodesAndSelf()
            .OfType<SingleVariableDesignationSyntax>()
            .Single();

        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        boundFor.Local.ShouldNotBeNull();
        boundFor.Local!.Type.SpecialType.ShouldBe(SpecialType.System_Int64);

        var declared = model.GetDeclaredSymbol(designation).ShouldBeOfType<SourceLocalSymbol>();
        declared.Type.SpecialType.ShouldBe(SpecialType.System_Int64);
    }

    [Fact]
    public void For_WithOuterLetTypedIdentifierTarget_UsesAnnotatedLocalType()
    {
        const string source = """
let numbers = [|1, 2, 3|]

for let number: long in numbers {
    let copy = number
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();

        forStatement.BindingKeyword.Kind.ShouldBe(SyntaxKind.LetKeyword);

        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        boundFor.Local.ShouldNotBeNull();
        boundFor.Local!.Type.SpecialType.ShouldBe(SpecialType.System_Int64);
    }

    [Fact]
    public void For_WithIncompatibleTypedIdentifierTarget_ReportsDiagnostic()
    {
        const string source = """
let numbers = [|1, 2, 3|]

for number: string in numbers {
    number
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.Select(d => d.Id).ShouldContain("RAV1504");
    }

    [Fact]
    public void For_PatternStorageDoesNotShadowSourceNames()
    {
        const string source = """
            let __forPattern0 = "outer"
            let persons = [(1, "Ada", 20)]
            for let (1, name, _) in persons {
                __forPattern0.Length
            }
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        compilation.GetDiagnostics().ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var use = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "__forPattern0");
        var local = model.GetSymbolInfo(use).Symbol.ShouldBeAssignableTo<LocalSymbol>();
        local.Type.SpecialType.ShouldBe(SpecialType.System_String);
    }

    [Fact]
    public void For_WithOuterLetPatternTarget_BindsImplicitPatternCaptures()
    {
        const string source = """
let persons = [(1, "Ada", 20)]

for let (1, name, _) in persons {
    name.Length
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var designation = tree.GetRoot()
            .DescendantNodes()
            .OfType<SingleVariableDesignationSyntax>()
            .Single(d => d.Identifier.ValueText == "name");

        var symbol = model.GetDeclaredSymbol(designation).ShouldBeOfType<SourceLocalSymbol>();
        symbol.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("string");
    }

    [Fact]
    public void For_WithOuterVarPatternTarget_BindsMutableImplicitCaptures()
    {
        const string source = """
let persons = [(1, "Ada", 20)]

for var (1, name, _) in persons {
    name = name + "!"
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var designation = tree.GetRoot()
            .DescendantNodes()
            .OfType<SingleVariableDesignationSyntax>()
            .Single(d => d.Identifier.ValueText == "name");

        var symbol = model.GetDeclaredSymbol(designation).ShouldBeOfType<SourceLocalSymbol>();
        symbol.IsMutable.ShouldBeTrue();
        symbol.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("string");
    }

    [Fact]
    public void For_WithTrailingWholePatternDesignation_BindsIterationElement()
    {
        const string source = """
let points: (int, double)[] = [(2, 1.0), (2, 0.25)]

for let (2, > 0.5) point in points {
    point.Item1
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var designation = tree.GetRoot()
            .DescendantNodes()
            .OfType<SingleVariableDesignationSyntax>()
            .Single(d => d.Identifier.ValueText == "point");

        var symbol = model.GetDeclaredSymbol(designation).ShouldBeOfType<SourceLocalSymbol>();
        symbol.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("(int, double)");
        symbol.IsMutable.ShouldBeFalse();
    }

    [Fact]
    public void For_WithNestedCaseNominalSequenceAndWholeDesignation_BindsAllLocals()
    {
        const string source = """
import Optional.*

union Optional<T> {
    case Some(value: T)
    case None
}

class C {
    func Test(inputs: Optional<(string, int)>[]) {
        for let Some((first, >= 18)) whole in inputs {
            first.Length
            whole
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);

        var first = model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<SingleVariableDesignationSyntax>().Single(d => d.Identifier.ValueText == "first")).ShouldBeOfType<SourceLocalSymbol>();
        var whole = model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<SingleVariableDesignationSyntax>().Single(d => d.Identifier.ValueText == "whole")).ShouldBeOfType<SourceLocalSymbol>();

        first.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("string");
        whole.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("Some<(string, int)>");
    }

    [Fact]
    public void For_WithNamedTypedPatternTargetWithoutInlineBinding_ReportsDiagnostic()
    {
        const string source = """
record class Person(Name: string, Age: int)

let people = [Person("Ada", 42)]

for let (Name: name: string, Age: age: int) in people {
    _ = name
    _ = age
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var allDiagnostics = compilation.GetDiagnostics();
        var diagnostics = allDiagnostics
            .Where(d => d.Id == CompilerDiagnostics.PatternTypedBindingRequiresKeyword.Id)
            .ToArray();

        allDiagnostics.Where(d => d.Id != CompilerDiagnostics.PatternTypedBindingRequiresKeyword.Id).ShouldBeEmpty();
        diagnostics.Length.ShouldBe(2);
        diagnostics.ShouldContain(d => d.GetMessage().Contains("name: string", StringComparison.Ordinal));
        diagnostics.ShouldContain(d => d.GetMessage().Contains("age: int", StringComparison.Ordinal));
    }

    [Fact]
    public void For_WithExplicitVarIdentifierTarget_ReportsDiagnostic()
    {
        const string source = """
import System.Collections.Generic.*

let numbers = List<System.Int32>()

for var number in numbers {
    number
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.Select(d => d.Id).ShouldContain("RAV0343");
    }

    [Fact]
    public void ForRange_UsesRangeIteration()
    {
        const string source = """
import System.Console.*

for i in 2..=5 {
    WriteLine(i * 2)
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();

        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        boundFor.Iteration.Kind.ShouldBe(ForIterationKind.Range);
        boundFor.Iteration.ElementType.SpecialType.ShouldBe(SpecialType.System_Int32);

        boundFor.Iteration.Range.ShouldNotBeNull();

        var range = boundFor.Iteration.Range!;
        range.Left.ShouldNotBeNull();
        range.Right.ShouldNotBeNull();

        range.Left!.Value.ShouldBeOfType<BoundLiteralExpression>().Value.ShouldBe(2);
        range.Right!.Value.ShouldBeOfType<BoundLiteralExpression>().Value.ShouldBe(5);
    }

    [Fact]
    public void ForRange_WithExclusiveUpperBound_UsesExclusiveIteration()
    {
        const string source = """
for i in 2..5 {
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();

        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        boundFor.Iteration.Kind.ShouldBe(ForIterationKind.Range);
        boundFor.Iteration.RangeUpperExclusive.ShouldBeTrue();
        boundFor.Iteration.Range.ShouldNotBeNull();
        boundFor.Iteration.Range!.IsUpperExclusive.ShouldBeTrue();
    }

    [Fact]
    public void ForRange_FromEndBoundaryNotSupported()
    {
        const string source = """
for i in ^1..=^0 {
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.Select(d => d.Id).ShouldBe(new[] { "RAV2603" });
    }

    [Fact]
    public void ForRange_MissingEndReportsDiagnostic()
    {
        const string source = """
for i in 1.. {
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.Select(d => d.Id).ShouldContain("RAV1503");
    }

    [Fact]
    public void ForRange_WithCharBounds_UsesCharIterationType()
    {
        const string source = """
for c in 'a'..='z' {
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();

        boundFor.Iteration.Kind.ShouldBe(ForIterationKind.Range);
        boundFor.Iteration.ElementType.SpecialType.ShouldBe(SpecialType.System_Char);
    }

    [Fact]
    public void ForRange_WithDecimalBounds_UsesDecimalIterationType()
    {
        const string source = """
let start: decimal = 1
let end: decimal = 3

for value in start..=end {
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();

        boundFor.Iteration.Kind.ShouldBe(ForIterationKind.Range);
        boundFor.Iteration.ElementType.SpecialType.ShouldBe(SpecialType.System_Decimal);
    }

    [Fact]
    public void ForRange_WithUnsupportedBoundaryType_ReportsDiagnostic()
    {
        const string source = """
for value in true..=false {
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.Select(d => d.Id).ShouldContain("RAV1503");
    }

    [Fact]
    public void ForRange_WithByClause_BindsStepExpression()
    {
        const string source = """
for x in 0..=10 by 2 {
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();

        boundFor.Iteration.RangeStep.ShouldNotBeNull();
        boundFor.Iteration.RangeStep.ShouldBeOfType<BoundLiteralExpression>().Value.ShouldBe(2);
    }

    [Theory]
    [InlineData("0")]
    [InlineData("(0)")]
    [InlineData("2 - 2")]
    [InlineData("Zero")]
    public void ForRange_ByClauseZeroStep_ReportsDiagnostic(string step)
    {
        var source = $$"""
            const Zero: int = 0
            for x in 0..=10 by {{step}} {
            }
            """;

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostic = compilation.GetDiagnostics().Single(d => d.Id == "RAV2604");
        diagnostic.Location.SourceSpan.Start.ShouldBe(source.LastIndexOf(step, StringComparison.Ordinal));
        diagnostic.Location.SourceSpan.Length.ShouldBe(step.Length);
    }

    [Fact]
    public void ForRange_ByClauseNonzeroConstant_IsAccepted()
    {
        const string source = """
            const Step: int = 3
            for x in 0..=10 by Step - 1 {
            }
            """;

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();
        compilation.GetDiagnostics().ShouldBeEmpty();
    }

    [Fact]
    public void For_WithByClause_ReportsDiagnostic()
    {
        const string source = """
import System.Collections.Generic.*

let items = List<int>()
for x in items by 2 {
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.Select(d => d.Id).ShouldContain("RAV2605");
    }

    [Fact]
    public void AwaitFor_BindsAsyncIteration()
    {
        const string source = """
import System.Collections.Generic.*
import System.Threading.Tasks.*

class C {
    async func Run(values: IAsyncEnumerable<int>) -> Task {
        await for item in values {
            _ = item
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();

        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        boundFor.Iteration.Kind.ShouldBe(ForIterationKind.Async);
        boundFor.Iteration.MoveNextAsyncMethod.ShouldNotBeNull();
        boundFor.Iteration.GetEnumeratorMethod.ShouldNotBeNull();
        boundFor.Iteration.CurrentGetter.ShouldNotBeNull();
        boundFor.Iteration.ElementType.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false, "private ", "", "")]
    [InlineData(true, "private ", "", "")]
    [InlineData(false, "", "private ", "")]
    [InlineData(true, "", "private ", "")]
    [InlineData(false, "", "", "<T>")]
    [InlineData(true, "", "", "<T>")]
    public void EnumerationPatternRequiresCallableMembers(bool asynchronous, string moveAccess, string currentAccess, string generic)
    {
        var factory = asynchronous ? "GetAsyncEnumerator" : "GetEnumerator";
        var move = asynchronous ? "MoveNextAsync" : "MoveNext";
        var result = asynchronous ? "Task<bool>" : "bool";
        var value = asynchronous ? "Task.FromResult(false)" : "false";
        var prefix = asynchronous ? "await " : "";
        var source = $$"""
            import System.Threading.Tasks.*

            class Items {
                func {{factory}}() -> Cursor => Cursor()
            }

            class Cursor {
                {{currentAccess}}val Current: int => 1

                {{moveAccess}}func {{move}}{{generic}}() -> {{result}} => {{value}}
            }

            async func Read() -> Task {
                {{prefix}}for item in Items() {}
            }
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var loop = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        var diagnostic = Assert.Single(errors);
        Assert.Equal("RAV1503", diagnostic.Id);
        Assert.Equal(loop.Expression.Span, diagnostic.Location.SourceSpan);
    }

    [Fact]
    public void For_PrefersInstanceGetEnumeratorPattern()
    {
        const string source = """
import System.Collections.Generic.*

class Counter {
    private var _values = List<int>()

    func Add(value: int) {
        _values.Add(value)
    }

    func GetEnumerator() -> List<int>.Enumerator {
        return _values.GetEnumerator()
    }
}

class Runner {
    func Run() {
        let counter = Counter()
        counter.Add(1)
        counter.Add(2)

        for item in counter {
            let value = item
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();

        boundFor.Iteration.GetEnumeratorMethod.ShouldNotBeNull();
        boundFor.Iteration.GetEnumeratorMethod!.ContainingType.Name.ShouldBe("Counter");
        boundFor.Iteration.GetEnumeratorMethod.IsExtensionMethod.ShouldBeFalse();
        boundFor.Iteration.ElementType.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Fact]
    public void For_UsesExtensionGetEnumeratorPattern_WhenInstanceMissing()
    {
        const string source = """
import System.Collections.Generic.*

class Counter {
    private var _values = List<int>()

    func Add(value: int) {
        _values.Add(value)
    }

    func Values() -> List<int> {
        return _values
    }
}

extension CounterExt for Counter {
    func GetEnumerator() -> List<int>.Enumerator {
        return self.Values().GetEnumerator()
    }
}

class Runner {
    func Run() {
        let counter = Counter()
        counter.Add(1)
        counter.Add(2)

        for item in counter {
            let value = item
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();

        boundFor.Iteration.GetEnumeratorMethod.ShouldNotBeNull();
        boundFor.Iteration.GetEnumeratorMethod!.IsExtensionMethod.ShouldBeTrue();
        boundFor.Iteration.ElementType.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Fact]
    public void For_WithNonEnumerableCollection_ReportsDiagnostic()
    {
        const string source = """
let number = 42

for item in number {
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.Select(d => d.Id).ShouldContain("RAV1503");
    }

    [Fact]
    public void For_WithPatternTarget_LowersBodyToPatternGuard()
    {
        const string source = """
let points = [(0, 0), (1, 0), (1, 1)]

for (let x, 0) in points {
    _ = x
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();

        boundFor.Local.ShouldNotBeNull();
        var guard = boundFor.Body.ShouldBeOfType<BoundIfStatement>();
        var isPattern = guard.Condition.ShouldBeOfType<BoundIsPatternExpression>();
        isPattern.Expression.ShouldBeOfType<BoundLocalAccess>()
            .Local.ShouldBe(boundFor.Local);
        isPattern.Pattern.ShouldBeOfType<BoundPositionalPattern>();
    }

    [Fact]
    public void For_WithGuardedPatternTarget_BindsGuardedPatternAndCaptures()
    {
        const string source = """
let orders = [Order(1001, 120), Order(1002, 80)]

for let (id, amount when > 100) in orders {
    _ = id
    _ = amount
}

record Order(Id: int, Amount: int)
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var forStatement = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var boundFor = model.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        var guard = boundFor.Body.ShouldBeOfType<BoundIfStatement>();
        var isPattern = guard.Condition.ShouldBeOfType<BoundIsPatternExpression>();
        var deconstructPattern = isPattern.Pattern.ShouldBeOfType<BoundDeconstructPattern>();
        deconstructPattern.ReceiverType.Name.ShouldBe("Order");
        var guardedAmount = deconstructPattern.Arguments[1].ShouldBeOfType<BoundGuardedPattern>();

        guardedAmount.Pattern.ShouldBeOfType<BoundDeclarationPattern>();
        var comparison = guardedAmount.GuardPattern.ShouldBeOfType<BoundComparisonPattern>();
        comparison.InputType.SpecialType.ShouldBe(SpecialType.System_Int32);
        comparison.Value.ShouldBeOfType<BoundLiteralExpression>().Value.ShouldBe(100);

        var root = tree.GetRoot();
        var id = model.GetDeclaredSymbol(root.DescendantNodes().OfType<SingleVariableDesignationSyntax>().Single(d => d.Identifier.ValueText == "id")).ShouldBeOfType<SourceLocalSymbol>();
        var amount = model.GetDeclaredSymbol(root.DescendantNodes().OfType<SingleVariableDesignationSyntax>().Single(d => d.Identifier.ValueText == "amount")).ShouldBeOfType<SourceLocalSymbol>();

        id.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
        amount.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
        id.IsMutable.ShouldBeFalse();
        amount.IsMutable.ShouldBeFalse();
    }

    [Fact]
    public void For_WithImplicitTypedPatternTargetMismatch_ReportsDiagnosticOnTypeAnnotation()
    {
        const string source = """
let pairs = [("one", 1), ("two", 2), ("three", 3)]
let doubled = [for let (key, value) in pairs if value >= 2 => key: value * 2]

for let (key: string, value: string) in doubled {
    _ = key
    _ = value
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostic = compilation.GetDiagnostics()
            .Single(d => d.Id == CompilerDiagnostics.CannotConvertFromTypeToType.Id);
        var expectedStart = source.IndexOf("value: string", StringComparison.Ordinal) + "value: ".Length;

        diagnostic.Location.SourceSpan.Start.ShouldBe(expectedStart);
        tree.GetText()!.ToString(diagnostic.Location.SourceSpan).ShouldBe("string");
    }

    [Fact]
    public void For_WithImplicitTypedPatternTargetMismatchOnImmutableDictionary_ReportsDiagnosticOnValueTypeAnnotation()
    {
        const string source = """
import System.Collections.Immutable.*

let doubled: ImmutableDictionary<string, int> = ["two": 4]

for let (key: string, value: string) in doubled {
    _ = key
    _ = value
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostic = compilation.GetDiagnostics()
            .Single(d => d.Id == CompilerDiagnostics.CannotConvertFromTypeToType.Id);
        var expectedStart = source.IndexOf("value: string", StringComparison.Ordinal) + "value: ".Length;

        diagnostic.Location.SourceSpan.Start.ShouldBe(expectedStart);
        tree.GetText()!.ToString(diagnostic.Location.SourceSpan).ShouldBe("string");
    }

    [Fact]
    public void ForStatement_SingleStatementBody_BindsAsStatement()
    {
        var code = """
class C {
    func Test(values: int[]) {
        for x in values
            return
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var forStmt = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().First();
        var bound = (BoundForStatement)model.GetBoundNode(forStmt);

        Assert.IsType<BoundReturnStatement>(bound.Body);
    }

    [Fact]
    public void ForStatement_BindsAsStatement()
    {
        var code = """
class C {
    func Test(items: int[]) {
        for item in items {
            ()
        }
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var forStmt = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().First();
        var bound = model.GetBoundNode(forStmt);

        Assert.IsType<BoundForStatement>(bound);
    }
}
