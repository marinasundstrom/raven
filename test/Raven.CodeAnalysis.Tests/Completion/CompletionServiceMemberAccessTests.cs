using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Completion;

public class CompletionServiceMemberAccessTests
{
    [Fact]
    [Trait("Target", "Shared")]
    public void GetCompletions_AfterDot_DoesNotRecoverLocalFromSiblingBlock()
    {
        const string code = """
            func Run(flag: bool) {
                if flag {
                    let hidden = "text"
                }
                hidden.Le
            }
            """;
        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);
        var position = code.LastIndexOf("hidden.Le", StringComparison.Ordinal) + "hidden.Le".Length;
        var completion = new CompletionService().GetCompletionsWithMetrics(compilation, tree, position);

        Assert.False(completion.UsedFallback, completion.FailureType);
        Assert.DoesNotContain(completion.Items, item => item.DisplayText == "Length");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnFrameworkType_ReturnsStaticMembers()
    {
        const string code = "System.Console.";
        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var items = compilation.GetCompletions(syntaxTree, code.Length).ToList();

        Assert.Contains(items, static item => item.DisplayText == "WriteLine");
    }

    [Fact]
    public void GetCompletions_FrameworkProjection_ShowsProjectedTryParseSymbol()
    {
        const string code = """
import System.*

int.
""";
        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create(
                "test",
                new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.DefaultWithRavenCore);
        var position = code.LastIndexOf("int.", StringComparison.Ordinal) + "int.".Length;
        var token = syntaxTree.GetRoot().FindToken(position - 1);

        var items = CompletionProvider.GetCompletions(token, compilation.GetSemanticModel(syntaxTree), position);
        var tryParse = Assert.Single(items.Where(static item => item.DisplayText == "TryParse"));
        var method = Assert.IsAssignableFrom<MethodSymbol>(tryParse.Symbol);

        Assert.Equal("Int32", method.ContainingType?.Name);
        Assert.False(method.IsExtensionMethod);
        Assert.Equal("Optional<int>", method.ReturnType.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Fact]
    public void GetCompletions_WithWarmedReceiverSymbol_ReturnsMemberItems()
    {
        var code = """
class Counter {
    func Increment() -> int {
        return 1
    }
}

class C {
    func Run() {
        let counter = Counter()
        counter.
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create(
                "test",
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);
        var semanticModel = compilation.GetSemanticModel(syntaxTree);
        var memberAccess = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Single();
        var receiver = memberAccess.Expression;
        var position = code.IndexOf("counter.", StringComparison.Ordinal) + "counter.".Length;
        var token = syntaxTree.GetRoot().FindToken(position - 1);

        var warmed = semanticModel.GetSymbolInfo(receiver);
        Assert.NotNull(warmed.Symbol);

        var items = CompletionProvider.GetCompletions(token, semanticModel, position).ToList();

        Assert.Contains(items, item => item.DisplayText == "Increment");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnLocalInitializedFromImportedNamespaceFunction_ReturnsMemberItems()
    {
        var mainSource = """
import Utilities.*

func Main() {
    let x = A(42)
    x.
}
""";
        var utilitiesSource = """
namespace Utilities

func A(value: int) -> int {
    42
}
""";

        var mainTree = SyntaxTree.ParseText(mainSource);
        var utilitiesTree = SyntaxTree.ParseText(utilitiesSource);
        var compilation = Compilation.Create(
                "test",
                new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(mainTree, utilitiesTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = mainSource.LastIndexOf("x.", StringComparison.Ordinal) + "x.".Length;
        var completion = service.GetCompletionsWithMetrics(compilation, mainTree, position);

        Assert.False(completion.UsedFallback, completion.FailureType);
        Assert.Contains(completion.Items, item => item.DisplayText == "ToString");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnNullableSuppressedLocal_ReturnsMemberItems()
    {
        var code = """
func Main() {
    let x: string? = default
    x!.
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf("x!.", StringComparison.Ordinal) + "x!.".Length;
        var completion = service.GetCompletionsWithMetrics(compilation, syntaxTree, position);

        Assert.False(completion.UsedFallback, completion.FailureType);
        Assert.Contains(completion.Items, item => item.DisplayText == "Length");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnNullableSuppressedTargetTypedDefault_ReturnsMemberItems()
    {
        var code = """
import System.*

func Create() -> IDisposable {
    return default!.
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf("default!.", StringComparison.Ordinal) + "default!.".Length;
        var completion = service.GetCompletionsWithMetrics(compilation, syntaxTree, position);

        Assert.False(completion.UsedFallback, completion.FailureType);
        Assert.Contains(completion.Items, item => item.DisplayText == "Dispose");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnNamespace_ReturnsNamespaceMembers()
    {
        var code = """
namespace Utilities {
    public const Answer: int = 42

    public func AddOne(value: int) -> int => value + 1
}

func Run() {
    Utilities.
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "AddOne");
        Assert.Contains(items, i => i.DisplayText == "Answer");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnNamespace_ReturnsTopLevelMarkedStaticTypeMembers()
    {
        var code = """
import System.*

namespace Utilities {
    public class TopLevelAttribute : Attribute {
    }

    [TopLevel]
    public static class Helpers {
        public static const DefaultCount: int = 3

        public static func Twice(value: int) -> int => value * 2
    }
}

func Run() {
    Utilities.
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Twice");
        Assert.Contains(items, i => i.DisplayText == "DefaultCount");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnNamespace_OmitsNamespaceMembersWhenImportsDisabled()
    {
        var code = """
namespace Utilities {
    public func AddOne(value: int) -> int => value + 1
}

func Run() {
    Utilities.
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create(
                "test",
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
                    .WithAllowNamespaceMemberImports(false))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.DoesNotContain(items, i => i.DisplayText == "AddOne");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnType_ReturnsStaticMembers()
    {
        var code = """
import System.*;

string.
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var version = TargetFrameworkResolver.ResolveVersion(TestTargetFramework.Default);
        var refAssembliesPath = TargetFrameworkResolver.GetDirectoryPath(version);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences([
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.dll")),
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.InteropServices.dll")),
                MetadataReference.CreateFromFile(typeof(System.Runtime.InteropServices.Marshal).Assembly.Location),
                MetadataReference.CreateFromFile(typeof(Console).Assembly.Location),
            ]);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "IsNullOrEmpty");
        Assert.DoesNotContain(items, i => i.DisplayText == "Length");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnNameOfExpression_ReturnsStringMembers()
    {
        var code = """
struct Main {
}

func Run() {
    nameof(Main).
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Length");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnEnumType_ReturnsEnumMembers()
    {
        var code = """
import System.*

AttributeTargets.
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Delegate");
    }

    [Fact]
    public void GetCompletions_TargetTypedEnumMemberInAttributeArgument_ReturnsEnumMembers()
    {
        var code = """
import System.*

[AttributeUsage(.De)]
class DelegateOnlyAttribute : Attribute {
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.IndexOf(".De", StringComparison.Ordinal) + ".De".Length;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Delegate");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnType_IncludesStaticExtensionMethodsAndProperties()
    {
        var code = """
class Counter { }

extension CounterExtensions for Counter {
    static func Build() -> Counter {
        return Counter()
    }

    static val Name: string {
        get { return "counter"; }
    }
}

Counter.
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Build" && i.InsertionText == "Build()");
        Assert.Contains(items, i => i.DisplayText == "Name" && i.InsertionText == "Name");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnQualifiedNamespaceInTypeAnnotation_ReturnsNestedTypes()
    {
        var code = """
import System.*
import System.IO.*

class SessionsStorage(
    private val file: System.IO.
) {
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "File");
        Assert.Contains(items, i => i.DisplayText == "FileInfo");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnConstrainedTypeParameter_ReturnsStaticConstraintMembers()
    {
        var code = """
import System.*;

func Parse<T>(text: string) -> T
    where T: IParsable<T>
{
    T.
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Parse");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnVariable_ReturnsInstanceMembers()
    {
        var code = """
import System.*;

let text = "";
text.
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var version = TargetFrameworkResolver.ResolveVersion(TestTargetFramework.Default);
        var refAssembliesPath = TargetFrameworkResolver.GetDirectoryPath(version);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences([
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.dll")),
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.InteropServices.dll")),
                MetadataReference.CreateFromFile(typeof(System.Runtime.InteropServices.Marshal).Assembly.Location),
                MetadataReference.CreateFromFile(typeof(Console).Assembly.Location),
            ]);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Length");
        Assert.DoesNotContain(items, i => i.DisplayText == "IsNullOrEmpty");
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void GetCompletions_AfterDot_RespectsExtensionDeclarationFile()
    {
        const string code = """
            class Counter { }
            fileprivate extension Here for Counter {
                func Increment() -> int { return 1 }
            }
            let counter = Counter()
            counter.
            """;
        var tree = SyntaxTree.ParseText(code, path: "here.rvn");
        var other = SyntaxTree.ParseText("""
            fileprivate extension Elsewhere for Counter {
                func Decrement() -> int { return -1 }
                val Total: int { get { return 42; } }
            }
            """, path: "elsewhere.rvn");
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(tree, other)
            .AddReferences(TestMetadataReferences.Default);
        compilation.EnsureSetup();

        var items = new CompletionService().GetCompletions(compilation, tree, code.Length).ToList();

        Assert.Contains(items, item => item.InsertionText == "Increment()");
        Assert.DoesNotContain(items, item => item.InsertionText is "Decrement()" or "Total");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnVariable_IncludesExtensionProperties()
    {
        var code = """
class Counter { }

extension CounterExtensions for Counter {
    func Increment() -> int {
        return 1
    }

    val Total: int {
        get { return 42; }
    }
}

let counter = Counter()
counter.
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Increment" && i.InsertionText == "Increment()");
        Assert.Contains(items, i => i.DisplayText == "Total" && i.InsertionText == "Total");
    }

    [Fact]
    public void GetCompletions_AfterDot_ExcludesExtensionsWhoseReceiverConstraintsDoNotMatch()
    {
        var code = """
interface ITagged { }

class Sample { }

extension TaggedExtensions<T: ITagged> for T {
    func Mark() -> int => 1
}

let sample = Sample()
sample.
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.DoesNotContain(items, i => i.DisplayText == "Mark");
    }

    [Fact]
    public void GetCompletions_AfterDot_WithPriorDeconstruction_DoesNotThrow()
    {
        var code = """
import System.*;

func GetResult() -> (string, int) {
    return ("hello", 42)
}

func Main() -> unit {
    let result = GetResult()
    let [first, _] = result
    result.
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf(".", StringComparison.Ordinal) + 1;

        var exception = Record.Exception(() => service.GetCompletions(compilation, syntaxTree, position).ToList());
        Assert.Null(exception);
    }

    [Fact]
    public void GetCompletions_AfterDot_BeforeAddAssignment_ReturnsInstanceMembers()
    {
        var code = """
import System.*;

class User {
    public event Changed: System.Action?;
    public val Name: string = ""
}

func Main() -> unit {
    let user = User()
    user. += () => ()
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.IndexOf("user.", StringComparison.Ordinal) + "user.".Length;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Changed");
        Assert.Contains(items, i => i.DisplayText == "Name");
    }

    [Fact]
    public void GetCompletions_AfterDot_BeforeSimpleAssignment_ReturnsInstanceMembers()
    {
        var code = """
import System.*;

class User {
    public val Name: string = ""
}

func Main() -> unit {
    let user = User()
    user. = 2
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.IndexOf("user.", StringComparison.Ordinal) + "user.".Length;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Name");
    }

    [Fact]
    public void GetCompletions_AfterConditionalAccessBeforeSimpleAssignment_ReturnsInstanceMembers()
    {
        var code = """
import System.*;

class User {
    public val Name: string = ""
}

func Main() -> unit {
    let user = User()
    user?. = 2
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.IndexOf("user?.", StringComparison.Ordinal) + "user?.".Length;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Name");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnLiteralType_ReturnsInstanceMembers()
    {
        var code = """
import System.*;

let literal = "foo";
literal.
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var version = TargetFrameworkResolver.ResolveVersion(TestTargetFramework.Default);
        var refAssembliesPath = TargetFrameworkResolver.GetDirectoryPath(version);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences([
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.dll")),
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.InteropServices.dll")),
                MetadataReference.CreateFromFile(typeof(System.Runtime.InteropServices.Marshal).Assembly.Location),
                MetadataReference.CreateFromFile(typeof(Console).Assembly.Location),
            ]);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Length");
    }

    [Theory]
    [InlineData("\"hello\".", "Length", "IsNullOrEmpty")]
    [InlineData("true.", "ToString", "Parse")]
    [InlineData("(42).", "ToString", "Parse")]
    public void GetCompletions_AfterDot_OnDirectLiteral_ReturnsOnlyInstanceMembers(
        string code,
        string expectedMember,
        string unexpectedStaticMember)
    {
        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var items = compilation.GetCompletions(syntaxTree, code.Length).ToList();

        Assert.Contains(items, item => item.DisplayText == expectedMember);
        Assert.DoesNotContain(items, item => item.DisplayText == unexpectedStaticMember);
    }

    [Fact]
    public void GetCompletions_AfterDot_OnInstance_ExcludesNestedTypesAndStaticMembers()
    {
        var code = """
class Container {
    public class Nested { }

    public static func Create() -> Container {
        Container()
    }

    public func Touch() -> unit { }
}

let value = Container()
value.
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);
        var position = code.LastIndexOf('.') + 1;

        var items = compilation.GetCompletions(syntaxTree, position).ToList();

        Assert.Contains(items, item => item.DisplayText == "Touch");
        Assert.DoesNotContain(items, item => item.DisplayText == "Nested");
        Assert.DoesNotContain(items, item => item.DisplayText == "Create");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnType_IncludesNestedTypesAndStaticMembersOnly()
    {
        var code = """
class Container {
    public class Nested { }

    public static func Create() -> Container {
        Container()
    }

    public func Touch() -> unit { }
}

Container.
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var items = compilation.GetCompletions(syntaxTree, code.Length).ToList();

        Assert.Contains(items, item => item.DisplayText == "Nested");
        Assert.Contains(items, item => item.DisplayText == "Create");
        Assert.DoesNotContain(items, item => item.DisplayText == "Touch");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnProperty_ReturnsInstanceMembers()
    {
        var code = """
import System.*;

Console.Out.
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var version = TargetFrameworkResolver.ResolveVersion(TestTargetFramework.Default);
        var refAssembliesPath = TargetFrameworkResolver.GetDirectoryPath(version);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences([
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.dll")),
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.InteropServices.dll")),
                MetadataReference.CreateFromFile(typeof(System.Runtime.InteropServices.Marshal).Assembly.Location),
                MetadataReference.CreateFromFile(typeof(Console).Assembly.Location),
            ]);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "WriteLine");
        Assert.DoesNotContain(items, i => i.DisplayText == "Synchronized");
    }

    [Fact]
    public void GetCompletions_AfterDot_InInvocationArgument_DoesNotFallbackToUnrelatedSymbols()
    {
        var code = """
class Person {
    func Rename(first: string) -> unit { }
}

func WriteLine(value: Person) -> unit { }

let bob = Person()
WriteLine(bob.)
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.DoesNotContain(items, i => i.DisplayText == "Abs");
        Assert.DoesNotContain(items, i => i.DisplayText == "AddRange");
    }

    [Fact]
    public void GetCompletions_AfterDot_IncludesExtensionMethods()
    {
        var code = """
import System.Collections.Generic.*;
import System.Linq.*;

let numbers = List<int>();
numbers.
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default
            .Concat([
                MetadataReference.CreateFromFile(typeof(Enumerable).Assembly.Location),
            ])
            .ToArray();

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.Symbol is MethodSymbol { Name: "Where" });
    }

    [Fact]
    public void GetCompletions_OnType_DoesNotIncludeAccessorMethods()
    {
        var code = """
import System.*;

Console.
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var version = TargetFrameworkResolver.ResolveVersion(TestTargetFramework.Default);
        var refAssembliesPath = TargetFrameworkResolver.GetDirectoryPath(version);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences([
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.dll")),
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.InteropServices.dll")),
                MetadataReference.CreateFromFile(typeof(System.Runtime.InteropServices.Marshal).Assembly.Location),
                MetadataReference.CreateFromFile(typeof(Console).Assembly.Location),
            ]);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.DoesNotContain(items, i => i.DisplayText == "get_Out");
        Assert.DoesNotContain(items, i => i.DisplayText == "set_Out");
        Assert.DoesNotContain(items, i => i.DisplayText == "add_CancelKeyPress");
        Assert.DoesNotContain(items, i => i.DisplayText == "remove_CancelKeyPress");
    }

    [Fact]
    public void GetCompletions_OnType_DoesNotIncludeOperatorMetadataMethods()
    {
        var code = """
class Number {
    static func +(left: Number, right: Number) -> Number { return left }
    static func Parse() -> Number { return Number() }
}

Number.
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Parse");
        Assert.DoesNotContain(items, i => i.DisplayText == "op_Addition");
    }

    [Fact]
    public void GetCompletions_OnInstance_DoesNotIncludeFinalize()
    {
        var code = """
import System.*;

let text = "";
text.
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var version = TargetFrameworkResolver.ResolveVersion(TestTargetFramework.Default);
        var refAssembliesPath = TargetFrameworkResolver.GetDirectoryPath(version);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences([
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.dll")),
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.InteropServices.dll")),
                MetadataReference.CreateFromFile(typeof(System.Runtime.InteropServices.Marshal).Assembly.Location),
                MetadataReference.CreateFromFile(typeof(Console).Assembly.Location),
            ]);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Length");
        Assert.DoesNotContain(items, i => i.DisplayText == "Finalize");
    }

    [Fact]
    public void GetCompletions_OnType_ExcludesInaccessibleMembers()
    {
        var code = """
class Container {
    private static func Hidden() -> unit { }
    public static func Visible() -> unit { }
}

Container.
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var version = TargetFrameworkResolver.ResolveVersion(TestTargetFramework.Default);
        var refAssembliesPath = TargetFrameworkResolver.GetDirectoryPath(version);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences([
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.dll")),
                MetadataReference.CreateFromFile(Path.Combine(refAssembliesPath!, "System.Runtime.InteropServices.dll")),
                MetadataReference.CreateFromFile(typeof(System.Runtime.InteropServices.Marshal).Assembly.Location),
                MetadataReference.CreateFromFile(typeof(object).Assembly.Location),
            ]);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Visible");
        Assert.DoesNotContain(items, i => i.DisplayText == "Hidden");
    }

    [Fact]
    public void GetCompletions_InInstanceMethod_IncludesSelf()
    {
        var code = """
class Counter {
    private val value: int = 0;

    public func Increment(delta: int) -> int {
        sel
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var position = code.LastIndexOf("sel", StringComparison.Ordinal) + "sel".Length;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "self");
    }

    [Fact]
    public void GetCompletions_InInstanceMethodWithoutIdentifier_IncludesSelf()
    {
        var code = """
class Counter {
    private val value: int = 0;

    public func Increment(delta: int) -> int {
        /*caret*/
    }
}
""";

        var caret = code.IndexOf("/*caret*/", StringComparison.Ordinal);
        code = code.Remove(caret, "/*caret*/".Length);

        var syntaxTree = SyntaxTree.ParseText(code);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var items = service.GetCompletions(compilation, syntaxTree, caret).ToList();

        Assert.Contains(items, i => i.DisplayText == "self");
    }

    [Fact]
    public void GetCompletions_InConstructor_IncludesSelf()
    {
        var code = """
class Counter {
    private val value: int = 0;

    public init(value: int) {
        /*caret*/
    }
}
""";

        var caret = code.IndexOf("/*caret*/", StringComparison.Ordinal);
        code = code.Remove(caret, "/*caret*/".Length);

        var syntaxTree = SyntaxTree.ParseText(code);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var items = service.GetCompletions(compilation, syntaxTree, caret).ToList();

        Assert.Contains(items, i => i.DisplayText == "self");
    }

    [Fact]
    public void GetCompletions_OnSelfMemberAccess_ReturnsInstanceMembers()
    {
        var code = """
class Counter {
    private val value: int = 0;

    public func Increment(delta: int) -> int {
        return self./*caret*/Increment(delta)
    }
}
""";

        var position = code.IndexOf("/*caret*/", StringComparison.Ordinal);
        code = code.Replace("/*caret*/", string.Empty, StringComparison.Ordinal);

        var syntaxTree = SyntaxTree.ParseText(code);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var completion = service.GetCompletionsWithMetrics(compilation, syntaxTree, position);
        Assert.False(completion.UsedFallback, completion.FailureType);
        var items = completion.Items;

        Assert.Contains(items, i => i.DisplayText == "Increment");
    }

    [Fact]
    public void GetCompletions_OnSelfMemberAccess_InInstanceExtension_ReturnsReceiverMembers()
    {
        var code = """
class Counter {
    public func Increment() -> int {
        return 1
    }
}

extension CounterExtensions for Counter {
    public func Touch() -> int {
        return self./*caret*/Increment()
    }
}
""";

        var position = code.IndexOf("/*caret*/", StringComparison.Ordinal);
        code = code.Replace("/*caret*/", string.Empty, StringComparison.Ordinal);

        var syntaxTree = SyntaxTree.ParseText(code);

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "Increment");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnArray_IncludesLinqExtensionMethods()
    {
        // Regression test: LINQ extension methods on T[] were previously missing because
        // ArrayTypeSymbol fell through to null in the instanceTypeForExtensions switch.
        var code = """
import System.Collections.Generic.*;
import System.Linq.*;

let numbers: int[] = [1, 2, 3]
numbers.
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default
            .Concat([
                MetadataReference.CreateFromFile(typeof(Enumerable).Assembly.Location),
            ])
            .ToArray();

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.Symbol is MethodSymbol { Name: "Where" });
        Assert.Contains(items, i => i.Symbol is MethodSymbol { Name: "Select" });
        Assert.Contains(items, i => i.Symbol is MethodSymbol { Name: "FirstOrDefault" });
    }

    [Fact]
    public void GetCompletions_AfterDot_OnGenericArray_IncludesLinqExtensionMethods()
    {
        // Regression test: same issue but with a generic array T[].
        var code = """
import System.Collections.Generic.*;
import System.Linq.*;

func Test<T>(items: T[]) {
    items.
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default
            .Concat([
                MetadataReference.CreateFromFile(typeof(Enumerable).Assembly.Location),
            ])
            .ToArray();

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.Symbol is MethodSymbol { Name: "Where" });
        Assert.Contains(items, i => i.Symbol is MethodSymbol { Name: "Select" });
    }

    [Fact]
    public void GetCompletions_AfterDot_OnUnitValue_IncludesInheritedObjectMembers()
    {
        var code = """
func MakeUnit() -> unit {
    ()
}

let value = MakeUnit()
value.
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "ToString");
        Assert.Contains(items, i => i.DisplayText == "GetType");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnUnitLiteral_IncludesInheritedObjectMembers()
    {
        var code = """
func Main() -> unit {
    ().
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "ToString");
        Assert.Contains(items, i => i.DisplayText == "GetType");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnDiscriminatedUnionCaseValue_IncludesInheritedObjectMembers()
    {
        var code = """
union Result {
    case Ok
    case Failure(message: string)
}

let value = Result.Ok
value.
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "ToString");
        Assert.Contains(items, i => i.DisplayText == "GetType");
    }

    [Fact]
    public void GetCompletions_AfterDot_OnDiscriminatedUnionCaseInvocation_IncludesInheritedObjectMembers()
    {
        var code = """
union Optional<T> {
    case None
    case Some(value: T)
}

let x = Optional<int>.Some(value: 2)
x.
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf('.') + 1;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "ToString");
        Assert.Contains(items, i => i.DisplayText == "GetType");
    }

}
