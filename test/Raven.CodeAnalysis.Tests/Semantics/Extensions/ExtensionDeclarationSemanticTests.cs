using System;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class ExtensionDeclarationSemanticTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void GenericExtensionSignatureUsesMethodOwnedParameters(bool diagnosticsFirst)
    {
        var (compilation, tree) = CreateCompilation("""
            extension Items<T> for T[] {
                func SelectValue<TResult>(item: T, value: TResult) -> TResult => value
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));
        Assert.Equal(2, method.TypeParameters.Length);
        var receiver = method.TypeParameters[0];
        var result = method.TypeParameters[1];
        Assert.Same(method, receiver.ContainingSymbol);
        Assert.Same(method, result.ContainingSymbol);
        Assert.Same(receiver, Assert.IsAssignableFrom<ArrayTypeSymbol>(method.Parameters[0].Type).ElementType);
        Assert.Same(receiver, method.Parameters[1].Type);
        Assert.Same(result, method.Parameters[2].Type);
        Assert.Same(result, method.ReturnType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.Same(method, model.GetDeclaredSymbol(declaration));
        Assert.Same(receiver, method.TypeParameters[0]);
        Assert.Same(result, method.TypeParameters[1]);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void OpenGenericReceiver_InvocationPreservesInferenceAcrossMetadata(
        bool consumeMetadata,
        bool diagnosticsFirst)
    {
        const string librarySource = """
namespace ExtensionLibrary {
    public extension SequenceExtensions<T> for System.Collections.Generic.IEnumerable<T> {
        public func Echo(value: T) -> T {
            return value
        }
    }
}
""";
        const string consumerSource = """
import System.Collections.Generic.*
import ExtensionLibrary.*

func Read(items: List<int>) -> int {
    return items.Echo(42)
}
""";

        Compilation compilation;
        SyntaxTree consumerTree;
        if (consumeMetadata)
        {
            var reference = TestMetadataFactory.CreateFromSource(
                librarySource,
                "generic_extension_library");
            (compilation, consumerTree) = CreateCompilation(
                consumerSource,
                references: [.. TestMetadataReferences.Default, reference],
                options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        }
        else
        {
            var libraryTree = SyntaxTree.ParseText(librarySource);
            consumerTree = SyntaxTree.ParseText(consumerSource);
            compilation = Compilation.Create(
                "generic_extension_source",
                [libraryTree, consumerTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        }

        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var invocation = consumerTree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression is MemberAccessExpressionSyntax member && member.Name.Identifier.ValueText == "Echo");
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(consumerTree).GetSymbolInfo(invocation).Symbol);

        Assert.True(method.IsExtensionMethod);
        Assert.True(method.IsGenericMethod);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(method.TypeArguments).SpecialType);
        Assert.Equal(SpecialType.System_Int32, method.ReturnType.SpecialType);
        Assert.Equal(SpecialType.System_Int32, method.Parameters[1].Type.SpecialType);

        if (!diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void ExtensionDeclaration_ClosedGenericReceiver_InjectsSelfParameter()
    {
        const string source = """
import System.Collections.Generic.*

extension MyIntEnumerableExt for IEnumerable<int> {
    func SumItems() -> int {
        return 0
    }
}

func Main() {
    let items = List<int>()
    items.Add(3)
    items.Add(5)
    let total = items.SumItems()
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var extensionDecl = tree.GetRoot().DescendantNodes().OfType<ExtensionDeclarationSyntax>().Single();
        var extensionSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(extensionDecl));

        Assert.True(extensionSymbol.IsAbstract);
        Assert.True(extensionSymbol.IsClosed);
        Assert.Equal("MyIntEnumerableExt", extensionSymbol.MetadataName);

        var methodDecl = extensionDecl.Members.OfType<MethodDeclarationSyntax>().Single();
        var methodSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(methodDecl));

        Assert.True(methodSymbol.IsExtensionMethod);
        var selfParameter = Assert.Single(methodSymbol.Parameters);
        Assert.Equal("self", selfParameter.Name);

        var receiverType = Assert.IsAssignableFrom<NamedTypeSymbol>(selfParameter.Type);
        Assert.Equal("IEnumerable", receiverType.Name);
        var receiverArgument = Assert.Single(receiverType.TypeArguments);
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        Assert.True(SymbolEqualityComparer.Default.Equals(intType, receiverArgument));

        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression is MemberAccessExpressionSyntax member && member.Name.Identifier.ValueText == "SumItems");

        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        Assert.True(SymbolEqualityComparer.Default.Equals(methodSymbol, boundInvocation.Method));
        Assert.NotNull(boundInvocation.ExtensionReceiver);
        Assert.True(SymbolEqualityComparer.Default.Equals(selfParameter.Type, boundInvocation.ExtensionReceiver!.Type));
    }

    [Fact]
    public void ExtensionDeclaration_OpenGenericReceiver_AllowsTopLevelInvocation()
    {
        const string source = """
import System.Collections.Generic.*

let items = List<int>()
items.Add(1)
items.Add(2)
let count = items.CountItems()

extension MyEnumerableExt<T> for IEnumerable<T> {
    func CountItems() -> int {
        var total: int = 0
        for x in self {
            total = total + 1
        }
        return total
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));
    }

    [Fact]
    public void ExtensionDeclaration_OpenGenericReceiver_DoesNotCollapseOverloadsWithSameArityAndParameterCount()
    {
        const string source = """
import System.Collections.Generic.*

let items = List<int>()
items.Add(1)
items.Add(2)
let inferredOverload = items.CountItems(true)

extension MyEnumerableExt<T> for IEnumerable<T> {
    func CountItems<B>(arg: T) -> B {
        return default(B)
    }

    func CountItems<B>(arg: B) -> B {
        return arg
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression is MemberAccessExpressionSyntax member &&
                            member.Name.Identifier.ValueText == "CountItems");

        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        Assert.Equal("CountItems", boundInvocation.Method.Name);
        Assert.Equal(SpecialType.System_Boolean, boundInvocation.Method.ReturnType.GetNonNullableType().SpecialType);
    }

    [Fact]
    public void ExtensionDeclaration_AsyncMethod_BindsAndLowers()
    {
        const string source = """
import System.Threading.Tasks.*

let result = await 1.IncrementAsync()

extension IntExtensions for int {
    async func IncrementAsync() -> Task<int> {
        return await Task.FromResult(self + 1)
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var methodDecl = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var methodSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(methodDecl));

        Assert.True(methodSymbol.IsExtensionMethod);
        Assert.True(methodSymbol.IsAsync);

        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression is MemberAccessExpressionSyntax member && member.Name.Identifier.ValueText == "IncrementAsync");
        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));

        Assert.True(boundInvocation.Method.IsAsync);
        Assert.NotNull(boundInvocation.ExtensionReceiver);
    }

    [Fact]
    public void FileScopedExtensionDeclaration_UsesMangledMetadataName()
    {
        const string source = """
fileprivate extension StringHelpers for string {
    func TrimTwice() -> string => self.Trim().Trim()
}

class Uses {
    func Run() -> string => " x ".TrimTwice()
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var extensionDecl = tree.GetRoot().DescendantNodes().OfType<ExtensionDeclarationSyntax>().Single();
        var extensionSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(extensionDecl));

        Assert.Equal("StringHelpers", extensionSymbol.Name);
        Assert.StartsWith("__fs$", extensionSymbol.MetadataName);
        Assert.NotEqual("StringHelpers", extensionSymbol.MetadataName);
    }

    [Fact]
    public void ExtensionDeclaration_AllowsAccessibilityModifiers()
    {
        const string source = """
public extension PublicExt for int {
    public func Increment() -> int {
        return self + 1
    }
}
""";

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithSpecificDiagnosticOption("RAV0908", ReportDiagnostic.Suppress);
        var (compilation, tree) = CreateCompilation(source, options: options);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var extensionDecl = tree.GetRoot().DescendantNodes().OfType<ExtensionDeclarationSyntax>().Single();
        var extensionSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(extensionDecl));
        Assert.Equal(Accessibility.Public, extensionSymbol.DeclaredAccessibility);

        var methodDecl = extensionDecl.Members.OfType<MethodDeclarationSyntax>().Single();
        var methodSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(methodDecl));
        Assert.Equal(Accessibility.Public, methodSymbol.DeclaredAccessibility);
    }

    [Fact]
    public void StaticExtensionMethod_SelfExpression_ProducesDiagnostic()
    {
        const string source = """
extension IntStatics for int {
    static func Identity() -> int {
        return self
    }
}
""";

        var (compilation, _) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSetup();

        Assert.Contains(
            compilation.GetDiagnostics(),
            static diagnostic => diagnostic.Descriptor == CompilerDiagnostics.SelfNotAvailableInStaticContext);
    }

    [Fact]
    public void StaticExtensionProperty_SelfExpression_ProducesDiagnostic()
    {
        const string source = """
extension IntStatics for int {
    static Identity: int {
        get => self
    }
}
""";

        var (compilation, _) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSetup();

        Assert.Contains(
            compilation.GetDiagnostics(),
            static diagnostic => diagnostic.Descriptor == CompilerDiagnostics.SelfNotAvailableInStaticContext);
    }

}
