using System;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class PointerTypeSemanticTests : CompilationTestBase
{
    private static string FormatDiagnostic(Diagnostic diagnostic)
    {
        var span = diagnostic.Location.GetLineSpan();
        return $"{span.StartLinePosition.Line + 1}:{span.StartLinePosition.Character + 1}: {diagnostic}";
    }

    [Fact]
    public void PointerTypeSyntax_BindsToPointerTypeSymbol()
    {
        const string source = """
class C {
    unsafe static func Test() {
        let value = 0
        let pointer: *int = &value
    }
}
""";
        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(d => d.Identifier.Text == "pointer");

        var typeInfo = model.GetTypeInfo(declarator.TypeAnnotation!.Type);
        var pointerType = Assert.IsAssignableFrom<PointerTypeSymbol>(typeInfo.Type);
        Assert.Equal(SpecialType.System_Int32, pointerType.PointedAtType.SpecialType);
    }

    [Fact]
    public void AddressOfInitializer_DefaultsToByRefType()
    {
        const string source = """
class C {
    static func Test() {
        var value = 0
        let alias = &value
    }
}
""";
        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(d => d.Identifier.Text == "alias");

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        var refType = Assert.IsType<RefTypeSymbol>(local.Type);
        Assert.Equal(SpecialType.System_Int32, refType.ElementType.SpecialType);
    }

    [Fact]
    public void AddressOfInitializer_WithPointerAnnotation_RemainsPointer()
    {
        const string source = """
class C {
    unsafe static func Test() {
        var value = 0
        let alias: *int = &value
    }
}
""";
        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(d => d.Identifier.Text == "alias");

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        var pointer = Assert.IsAssignableFrom<PointerTypeSymbol>(local.Type);
        Assert.Equal(SpecialType.System_Int32, pointer.PointedAtType.SpecialType);
    }

    [Fact]
    public void AddressOfInstanceField_ProducesErrorTypeLocal()
    {
        const string source = """
class Buffer {
    var head: int = 0

    static func Pin(storage: &Buffer) {
        var alias = &storage.head
        alias = 5
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics);

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(d => d.Identifier.Text == "alias");
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        Assert.IsType<ErrorTypeSymbolImplementation>(local.Type);
    }

    [Fact]
    public void AddressOfStaticField_ProducesErrorTypeLocal()
    {
        const string source = """
class Counter {
    static var total: int = 0

    static func Pin() {
        var alias = &Counter.total
        alias = 1
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics);

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(d => d.Identifier.Text == "alias");
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        Assert.IsType<ErrorTypeSymbolImplementation>(local.Type);
    }

    [Fact]
    public void AddressOfArrayElement_ProducesByRefLocal()
    {
        const string source = """
class Data {
    static func Pin() {
        var numbers: int[] = [1, 2, 3]
        var slot = &numbers[0]
        slot = 42
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(d => d.Identifier.Text == "slot");
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        var refType = Assert.IsType<RefTypeSymbol>(local.Type);
        Assert.Equal(SpecialType.System_Int32, refType.ElementType.SpecialType);
    }

    [Fact]
    public void PointerTypeSyntax_WithoutUnsafe_ReportsDiagnostic()
    {
        const string source = """
let value = 0
let pointer: *int = &value
""";

        var options = new CompilationOptions(OutputKind.ConsoleApplication).WithAllowUnsafe(false);
        var (compilation, _) = CreateCompilation(source, options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(
            diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error),
            d => d.Id == CompilerDiagnostics.PointerTypeRequiresUnsafe.Id);
    }

    [Fact]
    public void GlobalUnsafeMode_ReportsWarningDiagnostic()
    {
        const string source = "let value = 0";

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(true);
        var (compilation, _) = CreateCompilation(source, options);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, d =>
            d.Id == CompilerDiagnostics.UnsafeModeEnabled.Id &&
            d.Severity == DiagnosticSeverity.Warning);
    }

    [Fact]
    public void PointerDereference_ReadAndWrite_BindsWithoutErrors()
    {
        const string source = """
class Test {
    unsafe static func Run() -> int {
        var value = 41
        let pointer: *int = &value
        *pointer = 42
        return *pointer
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var dereference = tree.GetRoot()
            .DescendantNodes()
            .OfType<PrefixOperatorExpressionSyntax>()
            .First(u => u.Kind == SyntaxKind.DereferenceExpression);

        var typeInfo = model.GetTypeInfo(dereference);
        Assert.Equal(SpecialType.System_Int32, typeInfo.Type?.SpecialType);
    }

    [Fact]
    public void PointerDereferenceAssignment_InTopLevelUnsafeBlock_BindsWithoutErrors()
    {
        const string source = """
import System.*
import System.Console.*

unsafe {
    let x = 13
    let ptr: *int = &x
    WriteLine(ptr)
    WriteLine(*ptr)
    *ptr = 42
    WriteLine(*ptr)
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();

        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics.Select(FormatDiagnostic)));
    }

    [Theory]
    [InlineData("use pointer = fixed value", "RAV1919", "value")]
    [InlineData("let result = *value", "RAV1913", "*value")]
    public void InvalidPointerOperand_ReportsAtOffendingExpression(string statement, string id, string expectedSpan)
    {
        var source = $$"""
            class Test {
                unsafe static func Run() {
                    var value = 41
                    {{statement}}
                }
            }
            """;

        var (compilation, tree) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics(), d => d.Id == id);
        Assert.Equal(expectedSpan, tree.GetText().ToString(diagnostic.Location.SourceSpan));
    }

    [Fact]
    public void FixedUseInitializer_InfersPointerType()
    {
        const string source = """
class Test {
    unsafe static func Run() {
        var value = 41
        use pointer = fixed &value
        *pointer = 42
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(d => d.Identifier.Text == "pointer");
        var local = (LocalSymbol)model.GetDeclaredSymbol(declarator)!;
        var pointerType = Assert.IsAssignableFrom<PointerTypeSymbol>(local.Type);
        Assert.Equal(SpecialType.System_Int32, pointerType.PointedAtType.SpecialType);
    }

    [Fact]
    public void StackAlloc_ExplicitPointerTargetBindsToElementType()
    {
        const string source = """
class Test {
    unsafe static func Run(count: int) {
        let pointer: *int = stackalloc int[count]
        *pointer = 42
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(d => d.Identifier.Text == "pointer");
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        var pointerType = Assert.IsAssignableFrom<PointerTypeSymbol>(local.Type);
        Assert.Equal(SpecialType.System_Int32, pointerType.PointedAtType.SpecialType);
    }

    [Fact]
    public void StackAlloc_WithoutPointerTargetInfersSpanInSafeCode()
    {
        const string source = """
class Test {
    static func Run(count: int) {
        let values = stackalloc int[count]
    }
}
""";

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(d => d.Identifier.Text == "values");
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        var spanType = Assert.IsAssignableFrom<NamedTypeSymbol>(local.Type);
        Assert.Equal("Span", spanType.Name);
        Assert.Equal("System", spanType.ContainingNamespace?.ToDisplayString());
        Assert.Equal(SpecialType.System_Int32, spanType.TypeArguments.Single().SpecialType);
    }

    [Fact]
    public void StackAlloc_TargetsReadOnlySpanInSafeCode()
    {
        const string source = """
class Test {
    static func Run(count: int) {
        let values: System.ReadOnlySpan<int> = stackalloc int[count]
    }
}
""";

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var stackAlloc = tree.GetRoot().DescendantNodes().OfType<StackAllocExpressionSyntax>().Single();
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(stackAlloc).Type);
        Assert.Equal("ReadOnlySpan", type.Name);
        Assert.Equal(SpecialType.System_Int32, type.TypeArguments.Single().SpecialType);
    }

    [Fact]
    public void StackAlloc_RequiresUnsafeContext()
    {
        const string source = """
class Test {
    static func Run() {
        let pointer: *int = stackalloc int[4]
    }
}
""";

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false);
        var (compilation, _) = CreateCompilation(source, options: options);

        Assert.Contains(compilation.GetDiagnostics(), d => d.Descriptor == CompilerDiagnostics.PointerTypeRequiresUnsafe);
    }

    [Fact]
    public void StackAlloc_RejectsManagedElementType()
    {
        const string source = """
class Test {
    unsafe static func Run() {
        let pointer = stackalloc string[4]
    }
}
""";

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(compilation.GetDiagnostics(), d => d.Descriptor == CompilerDiagnostics.StackAllocElementTypeMustBeUnmanaged);
    }

    [Fact]
    public void StackAlloc_RejectsNonIntegerCount()
    {
        const string source = """
class Test {
    unsafe static func Run() {
        let pointer = stackalloc int["four"]
    }
}
""";

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(compilation.GetDiagnostics(), d => d.Descriptor == CompilerDiagnostics.StackAllocCountMustBeInteger);
    }

    [Fact]
    public void StackAlloc_RejectsNegativeConstantCount()
    {
        const string source = """
class Test {
    unsafe static func Run() {
        let pointer = stackalloc int[-1]
    }
}
""";

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(compilation.GetDiagnostics(), d => d.Descriptor == CompilerDiagnostics.StackAllocCountCannotBeNegative);
    }

    [Fact]
    public void PointerArrowMemberAccess_ResolvesMemberOnPointedType()
    {
        const string source = """
struct Holder {
    public field Value: int = 42
}

class Test {
    unsafe static func Run() -> int {
        var holder = Holder()
        let pointer: *Holder = &holder
        return pointer->Value
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));
    }

    [Fact]
    public void PointerArrowMemberAccess_BindsToBoundPointerMemberAccessExpression()
    {
        const string source = """
struct Holder {
    public field Value: int = 42
}

class Test {
    unsafe static func Run() -> int {
        var holder = Holder()
        let pointer: *Holder = &holder
        return pointer->Value
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var pointerAccessSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Single(access => access.OperatorToken.Kind == SyntaxKind.ArrowToken);

        var boundPointerAccess = Assert.IsType<BoundPointerMemberAccessExpression>(model.GetBoundNode(pointerAccessSyntax));
        Assert.IsType<BoundLocalAccess>(boundPointerAccess.PointerReceiver);
        Assert.Equal("pointer", boundPointerAccess.PointerReceiver.Symbol?.Name);
        Assert.Equal("Value", boundPointerAccess.Member.Name);
    }

    [Fact]
    public void PointerDereference_WithoutUnsafe_ReportsDiagnostic()
    {
        const string source = """
class Test {
    static func Run() -> int {
        var value = 0
        let pointer: *int = &value
        return *pointer
    }
}
""";

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false);
        var (compilation, _) = CreateCompilation(source, options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(
            diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error),
            d => d.Id == CompilerDiagnostics.PointerOperationRequiresUnsafe.Id);
    }

    [Fact]
    public void PointerArrowMemberAccess_WithNonPointerReceiver_ReportsDiagnostic()
    {
        const string source = """
class Holder {
    var Value: int = 42
}

class Test {
    unsafe static func Run() -> int {
        var holder = Holder()
        return holder->Value
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(
            diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error),
            d => d.Id == CompilerDiagnostics.PointerMemberAccessRequiresPointer.Id);
    }

    [Fact]
    public void PointerOperations_InsideUnsafeBlock_WorkWithoutGlobalUnsafeFlag()
    {
        const string source = """
class Test {
    static func Run() -> int {
        var value = 0
        unsafe {
            let pointer: *int = &value
            *pointer = 7
        }
        return value
    }
}
""";

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false);
        var (compilation, _) = CreateCompilation(source, options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));
    }

    [Fact]
    public void PointerOperations_InsideUnsafeExpression_WorkWithoutGlobalUnsafeFlag()
    {
        const string source = """
class Test {
    static func Run() -> int {
        var value = 0
        return unsafe {
            let pointer: *int = &value
            *pointer = 11
            value
        }
    }
}
""";

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false);
        var (compilation, _) = CreateCompilation(source, options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));
    }

    [Fact]
    public void PointerOperations_InsideUnsafeMethod_WorkWithoutGlobalUnsafeFlag()
    {
        const string source = """
class Test {
    unsafe static func Run() -> int {
        var value = 0
        let pointer: *int = &value
        *pointer = 9
        return value
    }
}
""";

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false);
        var (compilation, _) = CreateCompilation(source, options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));
    }

    [Fact]
    public void PointerArithmetic_AdditionAndSubtraction_BindsWithoutErrors()
    {
        const string source = """
class Test {
    unsafe static func Run() -> nint {
        var value = 0
        let pointer: *int = &value;
        let p1 = pointer + 1
        let p2 = 2 + pointer
        let p3 = p1 - 1
        p3 - pointer
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var locals = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToDictionary(x => x.Identifier.Text, x => x);

        var p1 = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(locals["p1"]));
        var p2 = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(locals["p2"]));
        var p3 = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(locals["p3"]));

        Assert.IsAssignableFrom<PointerTypeSymbol>(p1.Type);
        Assert.IsAssignableFrom<PointerTypeSymbol>(p2.Type);
        Assert.IsAssignableFrom<PointerTypeSymbol>(p3.Type);

        var returnExpression = tree.GetRoot()
            .DescendantNodes()
            .OfType<InfixOperatorExpressionSyntax>()
            .Single(x => x.OperatorToken.Kind == SyntaxKind.MinusToken && x.Left.ToString() == "p3" && x.Right.ToString() == "pointer");

        var typeInfo = model.GetTypeInfo(returnExpression);
        Assert.Equal(SpecialType.System_IntPtr, typeInfo.Type?.SpecialType);
    }

    [Fact]
    public void PointerArithmetic_WithoutUnsafe_ReportsDiagnostic()
    {
        const string source = """
class Test {
    static func Run() -> *int {
        var value = 0
        let pointer: *int = &value
        pointer + 1
    }
}
""";

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false);
        var (compilation, _) = CreateCompilation(source, options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(
            diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error),
            d => d.Id == CompilerDiagnostics.PointerTypeRequiresUnsafe.Id ||
                 d.Id == CompilerDiagnostics.PointerOperationRequiresUnsafe.Id);
    }
}
