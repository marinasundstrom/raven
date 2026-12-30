using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class MethodOverloadTests : CompilationTestBase
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_AppendCharAndCountSurvivesPointerOverload()
    {
        var (compilation, tree) = CreateCompilation("""
            import System.Text.*
            func Repeat(builder: StringBuilder) {
                builder.Append(',', 2)
            }
            """);

        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(call).Symbol);
        Assert.Equal(SpecialType.System_Char, method.Parameters[0].Type.SpecialType);
        Assert.Equal(SpecialType.System_Int32, method.Parameters[1].Type.SpecialType);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void InferredInterfaceArgumentParticipatesInOrdinaryOverloadRanking(bool reverse)
    {
        const string generic = "static func Select<T, E>(value: T) -> int where T: Source<E> => 1";
        const string fallback = "static func Select(value: object) -> int => 2";
        const string exact = "static func Exact(value: Unique) -> int => 3";
        var exactGeneric = generic.Replace("Select", "Exact");
        var source = $$"""
            interface Source<E> { }
            class Unique : Source<int> { }
            class Multiple : Source<int>, Source<string> { }
            class Plain { }
            class Choose {
                {{(reverse ? fallback : generic)}}
                {{(reverse ? generic : fallback)}}
                {{(reverse ? exact : exactGeneric)}}
                {{(reverse ? exactGeneric : exact)}}
            }
            let inferred = Choose.Select(Unique())
            let ambiguousView = Choose.Select(Multiple())
            let missingView = Choose.Select(Plain())
            let concrete = Choose.Exact(Unique())
            """;
        var (compilation, tree) = CreateCompilation(source);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var selected = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
            .Where(call => call.ToString().StartsWith("Choose."))
            .Select(call => Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(call).Symbol))
            .ToArray();
        Assert.Collection(selected,
            method => Assert.Equal(SpecialType.System_Int32, method.TypeArguments[1].SpecialType),
            method => Assert.Equal(SpecialType.System_Object, method.Parameters[0].Type.SpecialType),
            method => Assert.Equal(SpecialType.System_Object, method.Parameters[0].Type.SpecialType),
            method => { Assert.Empty(method.TypeParameters); Assert.Equal("Unique", method.Parameters[0].Type.Name); });
    }

    [Theory]
    [InlineData("Payload : Source<int>", false)]
    [InlineData("Payload : Source<int>, Source<string>", true)]
    public void MissingArgumentFromInterfaceConstraintRequiresUniqueView(string declaration, bool ambiguous)
    {
        var source = $$"""
            interface Source<E> { }
            class {{declaration}} { }
            func Read<T, E>(fallback: T) -> T where T: Source<E> => fallback
            let value = Read(Payload())
            """;
        var (compilation, tree) = CreateCompilation(source);
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        if (ambiguous)
        {
            Assert.Contains(errors, d => d.Id == "RAV1501");
            return;
        }

        Assert.Empty(errors);
        var read = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
            .Single(call => call.ToString().StartsWith("Read("));
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(read).Symbol);
        Assert.Equal(SpecialType.System_Int32, method.TypeArguments[1].SpecialType);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    [Trait("Target", "DotNet")]
    public void FirstOrDefault_GenuineNullableValue_RemainsNullable(bool predicate)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Linq.*
            record struct Item(Value: int)
            class Probe {
                static func First(items: Item?[]) -> Item? => items.FirstOrDefault({{(predicate ? "item => true" : "")}})
            }
            """);
        var compilation = Compilation.Create("FirstNullableValue", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var type = compilation.GetSemanticModel(tree).GetTypeInfo(invocation).Type!;
        Assert.True(type.IsNullable);
        Assert.Equal(NullableAbiProjection.NullableValueType, type.GetNullableAbiProjection());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    [Trait("Target", "DotNet")]
    public void FirstOrDefault_SourceStruct_ReturnsUnliftedValue(bool predicate)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Linq.*
            record struct Item(Value: int)
            class Probe {
                static func First(items: Item[]) -> Item => items.FirstOrDefault({{(predicate ? "item => item.Value > 0" : "")}})
            }
            """);
        var compilation = Compilation.Create("FirstValue", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var model = compilation.GetSemanticModel(tree);
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(invocation).Symbol);
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error),
            $"{method.ToDisplayString()} projection={method.ReturnType.GetNullableAbiProjection()} expression={model.GetTypeInfo(invocation).Type?.GetNullableAbiProjection()}: {string.Join(Environment.NewLine, diagnostics)}");
        Assert.False(model.GetTypeInfo(invocation).Type!.IsNullable);
    }

    [Theory]
    [InlineData("new", false)]
    [InlineData("", false)]
    [InlineData("new", true)]
    [InlineData("", true)]
    [Trait("Target", "Shared")]
    public void HiddenSameSignatureMethod_PrefersDerivedDeclaration(string modifier, bool reverse)
    {
        var baseTree = SyntaxTree.ParseText("""
            open class Base {
                virtual func Visit(value: int) -> object => value
                func Visit(value: string) -> int => 7
            }
            """);
        var derivedTree = SyntaxTree.ParseText($$"""
            class Derived : Base {
                {{modifier}} func Visit(value: int) -> int => value
                func Run() -> int => Visit(42) + Visit("base overload")
            }
            """);
        var compilation = Compilation.Create("HiddenSignature", reverse ? [derivedTree, baseTree] : [baseTree, derivedTree],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(derivedTree);
        var calls = derivedTree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().ToArray();
        Assert.Equal("Derived", Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(calls[0]).Symbol).ContainingType.Name);
        Assert.Equal("Base", Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(calls[1]).Symbol).ContainingType.Name);
    }

    [Theory]
    [InlineData("int", SpecialType.System_Int32, false)]
    [InlineData("int", SpecialType.System_Int32, true)]
    [InlineData("long", SpecialType.System_Int64, false)]
    [InlineData("float", SpecialType.System_Single, false)]
    [InlineData("double", SpecialType.System_Double, false)]
    [InlineData("decimal", SpecialType.System_Decimal, false)]
    [Trait("Target", "DotNet")]
    public void NumericSelector_SelectsMatchingSumOverload(string typeName, SpecialType expected, bool staticCall)
    {
        var call = staticCall ? "Enumerable.Sum(items, item => item.Width)" : "items.Sum(item => item.Width)";
        var source = $$"""
            import System.Linq.*
            class Item {
                val Width: {{typeName}} => 3
            }
            class Probe {
                static func Sum(items: Item[]) -> {{typeName}} => {{call}}
            }
            """;
        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(invocation).Symbol);
        Assert.Equal(expected, method.ReturnType.SpecialType);
    }

    [Theory]
    [InlineData("IEnumerable<KeyValuePair<K, V>>", "IEqualityComparer<K>")]
    [InlineData("string", "string")]
    public void MethodGroups_DoNotMatchUnrelatedConstructorParameters(string first, string second)
    {
        var source = $$"""
import System.Collections.Generic.*
class Map<K, V> {
    init(equal: (K, K) -> bool, hash: K -> int) { }
    init(items: {{first}}, comparer: {{second}}) { }
}
func Same(left: int, right: int) -> bool => left == right
func Hash(value: int) -> int => value
let map = Map<int, string>(Same, Hash)
""";
        var (compilation, tree) = CreateCompilation(source);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var constructor = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(call).Symbol);
        Assert.Equal(TypeKind.Delegate, constructor.Parameters[0].Type.TypeKind);
    }

    [Fact]
    public void MethodGroup_NaturalFunctionTypeStillConvertsToObject()
    {
        const string source = """
func Read(value: int) -> int => value
func Accept(value: object) { }
Accept(Read)
""";
        var (compilation, _) = CreateCompilation(source);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData("Read(1)")]
    [InlineData("self.Read(1)")]
    public void OverrideAndBaseDeclaration_AreOneUnqualifiedCandidate(string call)
    {
        var source = $$"""
abstract class Base<T> {
    abstract func Read(value: T) -> int
    func Read(value: string) -> int => 20
}
class Derived : Base<int> {
    override func Read(value: int) -> int => value
    func Run() -> int => {{call}} + Read("other")
}
""";
        var (compilation, tree) = CreateCompilation(source);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var calls = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().ToArray();
        var selected = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(calls[0]).Symbol);
        Assert.Equal("Derived", selected.ContainingType.Name);
        var inherited = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(calls[1]).Symbol);
        Assert.Equal("Base", inherited.ContainingType.Name);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GenericArity_DistinguishesMemberDeclarations(bool reverse)
    {
        const string plain = "static func Read(text: string) -> int => 1";
        const string generic = "static func Read<T>(text: string) -> int => 2";
        var source = $$"""
class Reader {
    {{(reverse ? generic : plain)}}
    {{(reverse ? plain : generic)}}
    static func Read<T, U>(text: string) -> int => 3
}
let plain = Reader.Read("value")
let typed = Reader.Read<int>("value")
let pair = Reader.Read<int, string>("value")
""";
        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics());
        var model = compilation.GetSemanticModel(tree);
        var methods = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
            .Select(node => Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(node).Symbol));
        Assert.Equal(new[] { 0, 1, 2 }, methods.Select(method => method.Arity));
    }

    [Fact]
    public void InstanceGenericArity_PreservesInheritedOverloads()
    {
        const string source = """
open class BaseReader {
    func Read<T>(text: string) -> int => 2
}
class Reader: BaseReader {
    new func Read(text: string) -> int => 1
}
let reader = Reader()
let plain = reader.Read("value")
let typed = reader.Read<int>("value")
""";
        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics());
        var model = compilation.GetSemanticModel(tree);
        var methods = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
            .Where(node => node.Expression is MemberAccessExpressionSyntax)
            .Select(node => Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(node).Symbol));
        Assert.Equal(new[] { 0, 1 }, methods.Select(method => method.Arity));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("T", "A", true)]
    [InlineData("U[]", "B[]", true)]
    [InlineData("System.Collections.Generic.List<T>", "System.Collections.Generic.List<A>", true)]
    [InlineData("T", "B", false)]
    [InlineData("T[]", "B[]", false)]
    [InlineData("System.Collections.Generic.List<U>", "System.Collections.Generic.List<A>", false)]
    public void GenericMemberSignaturesCompareParameterPositions(string first, string second, bool duplicate)
    {
        var (compilation, _) = CreateCompilation($$"""
            class Reader {
                static func Read<T, U>(value: {{first}}) -> int => 1
                static func Read<A, B>(value: {{second}}) -> int => 2
            }
            """);
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        if (duplicate)
            Assert.Equal(CompilerDiagnostics.TypeAlreadyDefinesMember.Id, Assert.Single(errors).Id);
        else
            Assert.Empty(errors);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void DuplicateMethodDiagnosticFollowsCompilationOrder(bool querySecondFirst)
    {
        var first = SyntaxTree.ParseText("partial class Reader { func Read<T>(value: T) {} }", path: "z.rvn");
        var second = SyntaxTree.ParseText("partial class Reader { func Read<U>(value: U) {} }", path: "a.rvn");
        var compilation = Compilation.Create("Duplicates", [first, second], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var declaration = second.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        if (querySecondFirst)
            Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(second).GetDeclaredSymbol(declaration));

        var error = Assert.Single(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.Equal(CompilerDiagnostics.TypeAlreadyDefinesMember.Id, error.Id);
        Assert.Same(second, error.Location.SourceTree);
        Assert.Equal(declaration.Identifier.Span, error.Location.SourceSpan);
    }

    [Fact, Trait("Target", "Shared")]
    public void DuplicateMethodsReportOnlyLaterDeclarations()
    {
        var (compilation, tree) = CreateCompilation("""
            class Reader {
                func Read(value: int) {}
                func Read(value: int) {}
                func Read(value: int) {}
            }
            """);
        var declarations = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().ToArray();
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        Assert.All(errors, d => Assert.Equal(CompilerDiagnostics.TypeAlreadyDefinesMember.Id, d.Id));
        Assert.Equal(declarations.Skip(1).Select(d => d.Identifier.Span.Start),
            errors.Select(d => d.Location.SourceSpan.Start).Order());
    }

    [Fact]
    public void SameGenericArity_StillRejectsDuplicateMemberDeclarations()
    {
        const string source = """
class Reader {
    static func Read<T>(text: string) -> int => 1
    static func Read<U>(text: string) -> int => 2
}
""";
        var (compilation, _) = CreateCompilation(source);
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0111");
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GenericDelegateOverloads_PreferNestedParameterShape_RegardlessOfDeclarationOrder(bool reverse)
    {
        const string general = "static func Choose<T>(handler: Func<T>) -> int => 1";
        const string nested = "static func Choose<T>(handler: Func<Task<T>?>) -> int => 2";
        var source = $$"""
import System.*
import System.Threading.Tasks.*

class Runner {
    {{(reverse ? nested : general)}}
    {{(reverse ? general : nested)}}
}
let handler = () => Task.FromResult(42)
let result = Runner.Choose(handler)
""";
        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics());
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString() == "Runner.Choose");
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(invocation).Symbol);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(method.TypeArguments).SpecialType);
    }

    [Fact]
    public void CollectionLiteralArgument_UsesArrayTargetWhenOverloadsDisagree()
    {
        const string source = """
        import System.*

        let t = typeof(string)
        let value: object? = "x"
        let created = Activator.CreateInstance(t, [value])
        """;

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static invocation => invocation.Expression is MemberAccessExpressionSyntax memberAccess &&
                memberAccess.Name.Identifier.ValueText == "CreateInstance");

        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));

        Assert.Equal("CreateInstance", boundInvocation.Method.Name);
        Assert.IsAssignableFrom<ArrayTypeSymbol>(boundInvocation.Method.Parameters[1].Type.GetNonNullableType());
        var argument = Assert.IsType<BoundCollectionExpression>(boundInvocation.Arguments.ElementAt(1));
        Assert.IsAssignableFrom<ArrayTypeSymbol>(argument.Type.GetNonNullableType());
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void CollectionLiteralArgument_InfersGenericEnumerableOverloadFromElements()
    {
        const string source = """
        import System.Threading.Tasks.*

        let combined = Task.WhenAll([
            Task.FromResult(1)
            Task.FromResult(2)
        ])
        """;

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static invocation => invocation.Expression is MemberAccessExpressionSyntax memberAccess &&
                memberAccess.Name.Identifier.ValueText == "WhenAll");

        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));

        Assert.True(boundInvocation.Method.IsGenericMethod);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(boundInvocation.Method.TypeArguments).SpecialType);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void ParameterDefaultValue_AllowsTargetTypedExternalEnumMember()
    {
        const string source = """
        import System.*

        func Paint(color: ConsoleColor = .Green) -> ConsoleColor {
            return color
        }

        let result = Paint()
        """;

        var (compilation, _) = CreateCompilation(source);

        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void FunctionExpression_ItIsNotImplicitParameterAlias()
    {
        const string source = """
        let transform: int -> int = x => it + 1
        """;

        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics());

        Assert.Equal(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext, diagnostic.Descriptor);
        Assert.Equal("'it' is not in scope.", diagnostic.GetMessage());
    }

    [Fact]
    public void Overloads_DifferOnlyByNullableReferenceType_AreRejected()
    {
        var source = """
        class C {
            func f(x: string) -> int { 0 }
            func f(x: string?) -> int { 1 }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var methods = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().ToArray();
        _ = model.GetDeclaredSymbol(methods[0]);
        _ = model.GetDeclaredSymbol(methods[1]);

        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, diagnostic => diagnostic.Descriptor == CompilerDiagnostics.TypeAlreadyDefinesMember);
        Assert.All(diagnostics, diagnostic => Assert.Equal(CompilerDiagnostics.TypeAlreadyDefinesMember, diagnostic.Descriptor));
    }

    [Fact]
    public void Overloads_WithNullableValueType_AreAllowed()
    {
        var source = """
        class C {
            func f(x: int) -> int { 0 }
            func f(x: int?) -> int { 1 }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var methods = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().ToArray();
        _ = model.GetDeclaredSymbol(methods[0]);
        _ = model.GetDeclaredSymbol(methods[1]);

        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void UnionArgument_UsesCommonDenominatorForOverloadResolution()
    {
        var source = """
        open class Base {}
        class D1 : Base {}
        class D2 : Base {}
        class C {
            static func m(x: Base) -> int { 0 }
            static func m(x: object) -> int { 1 }
            func test(flag: bool) -> int {
                let u = if flag { D1() } else { D2() }
                return m(u);
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(i => i.Expression is IdentifierNameSyntax { Identifier.Text: "m" });
        var symbol = (MethodSymbol)model.GetSymbolInfo(invocation).Symbol!;

        Assert.Equal("Base", symbol.Parameters[0].Type.Name);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Theory]
    [InlineData("A", "A", "A | B", "first")]
    [InlineData("A | B", "A | B", "A | B | C", "first")]
    [InlineData("A | B", "A", "object", "second")]
    [InlineData("A", "A | B", "A | C", null)]
    [InlineData("A | B", "A | B | C", "A | B | D", null)]
    [InlineData("A | B", "A | B | C", "A | B | C | D", "first")]
    public void UnionParameterOverloads_RespectApplicabilitySpecificityAndAmbiguity(
        string argumentType, string firstType, string secondType, string? expectedParameter)
    {
        foreach (var reverseDeclarations in new[] { false, true })
        {
            var first = $"func Pick(first: {firstType}) -> int {{ 1 }}";
            var second = $"func Pick(second: {secondType}) -> int {{ 2 }}";
            var declarations = reverseDeclarations ? $"{second}\n{first}" : $"{first}\n{second}";
            var source = $$"""
                class A {}
                class B {}
                class C {}
                class D {}
                {{declarations}}
                func Test(value: {{argumentType}}) -> int {
                    Pick(value)
                }
                """;
            var (compilation, tree) = CreateCompilation(source, references: TestMetadataReferences.DefaultWithRavenCore);
            var model = compilation.GetSemanticModel(tree);
            var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
            var symbol = model.GetSymbolInfo(invocation);
            if (expectedParameter is null)
            {
                Assert.Null(symbol.Symbol);
                Assert.Equal(CandidateReason.Ambiguous, symbol.CandidateReason);
                Assert.Equal(2, symbol.CandidateSymbols.Length);
                Assert.Contains(compilation.GetDiagnostics(), d => d.Descriptor == CompilerDiagnostics.CallIsAmbiguous);
            }
            else
            {
                var method = Assert.IsAssignableFrom<MethodSymbol>(symbol.Symbol);
                Assert.Equal(expectedParameter, method.Parameters[0].Name);
                Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
            }
        }
    }

    [Fact]
    public void IntArgument_PrefersLongOverDoubleOverload()
    {
        const string source = """
            func Select(value: long) -> string { "long" }
            func Select(value: double) -> string { "double" }

            func Test() -> string {
                Select(1)
            }
            """;

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var methodGroup = Assert.IsType<BoundMethodGroupExpression>(model.GetBoundNode(invocation.Expression));
        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(invocation).Symbol);

        Assert.Equal(2, methodGroup.Methods.Length);
        Assert.Equal(SpecialType.System_Int64, Assert.Single(boundInvocation.Method.Parameters).Type.SpecialType);
        Assert.Equal(SpecialType.System_Int64, Assert.Single(method.Parameters).Type.SpecialType);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void IntArgument_PrefersNearestTargetAcrossNumericConversionChain(
        bool reverseDeclarations,
        bool diagnosticsFirst)
    {
        var overloads = reverseDeclarations
            ? """
                func Select(value: double) -> string { "double" }
                func Select(value: float) -> string { "float" }
                func Select(value: long) -> string { "long" }
                """
            : """
                func Select(value: long) -> string { "long" }
                func Select(value: float) -> string { "float" }
                func Select(value: double) -> string { "double" }
                """;
        var source = $$"""
            {{overloads}}

            func Test() -> string {
                Select(1)
            }
            """;
        var (compilation, tree) = CreateCompilation(source);
        if (diagnosticsFirst)
            Assert.Empty(compilation.GetDiagnostics());

        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(
            compilation.GetSemanticModel(tree).GetSymbolInfo(invocation).Symbol);

        Assert.Equal(SpecialType.System_Int64, Assert.Single(method.Parameters).Type.SpecialType);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void NullableIntArgument_PrefersNullableLongOverNullableDouble(
        bool reverseDeclarations,
        bool diagnosticsFirst)
    {
        var overloads = reverseDeclarations
            ? """
                func Select(value: double?) -> string { "double" }
                func Select(value: long?) -> string { "long" }
                """
            : """
                func Select(value: long?) -> string { "long" }
                func Select(value: double?) -> string { "double" }
                """;
        var source = $$"""
            {{overloads}}

            func Test(value: int?) -> string {
                Select(value)
            }
            """;
        var (compilation, tree) = CreateCompilation(source);
        if (diagnosticsFirst)
            Assert.Empty(compilation.GetDiagnostics());

        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(
            compilation.GetSemanticModel(tree).GetSymbolInfo(invocation).Symbol);
        var parameterType = Assert.IsType<NullableTypeSymbol>(Assert.Single(method.Parameters).Type);

        Assert.Equal(SpecialType.System_Int64, parameterType.UnderlyingType.SpecialType);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ExactNonGenericOverload_WinsEquivalentGenericCandidate(bool reverseDeclarations)
    {
        var overloads = reverseDeclarations
            ? """
                func Select<T>(value: T) -> string { "generic" }
                func Select(value: int) -> string { "int" }
                """
            : """
                func Select(value: int) -> string { "int" }
                func Select<T>(value: T) -> string { "generic" }
                """;
        var source = $$"""
            {{overloads}}

            func Test() -> string {
                Select(1)
            }
            """;

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(
            compilation.GetSemanticModel(tree).GetSymbolInfo(invocation).Symbol);

        Assert.False(method.IsGenericMethod);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(method.Parameters).Type.SpecialType);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NullArgument_PrefersMoreSpecificReferenceOverload(bool reverseDeclarations)
    {
        var overloads = reverseDeclarations
            ? """
                func Select(value: object?) -> string { "object" }
                func Select(value: string?) -> string { "string" }
                """
            : """
                func Select(value: string?) -> string { "string" }
                func Select(value: object?) -> string { "object" }
                """;
        var source = $$"""
            {{overloads}}

            func Test() -> string {
                Select(null)
            }
            """;

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var methodGroup = Assert.IsType<BoundMethodGroupExpression>(model.GetBoundNode(invocation.Expression));
        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(invocation).Symbol);

        Assert.Equal(2, methodGroup.Methods.Length);
        Assert.Equal(SpecialType.System_String, Assert.Single(boundInvocation.Method.Parameters).Type.GetNonNullableType().SpecialType);
        Assert.Equal(SpecialType.System_String, Assert.Single(method.Parameters).Type.GetNonNullableType().SpecialType);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NullArgument_IsAmbiguousForUnrelatedReferenceOverloads(bool reverseDeclarations)
    {
        var overloads = reverseDeclarations
            ? """
                func Select(value: Second?) -> string { "second" }
                func Select(value: First?) -> string { "first" }
                """
            : """
                func Select(value: First?) -> string { "first" }
                func Select(value: Second?) -> string { "second" }
                """;
        var source = $$"""
            class First {}
            class Second {}

            {{overloads}}

            func Test() -> string {
                Select(null)
            }
            """;

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var symbolInfo = model.GetSymbolInfo(invocation);
        var diagnostic = Assert.Single(compilation.GetDiagnostics());

        Assert.Null(symbolInfo.Symbol);
        Assert.Equal(CandidateReason.Ambiguous, symbolInfo.CandidateReason);
        Assert.Equal(2, symbolInfo.CandidateSymbols.Length);
        Assert.Equal(CompilerDiagnostics.CallIsAmbiguous, diagnostic.Descriptor);
    }

    [Fact]
    public void InapplicableOverloads_PublishAllCandidates()
    {
        const string source = """
            func Select(value: int) -> string { "int" }
            func Select(value: string) -> string { "string" }

            func Test() -> string {
                Select(true)
            }
            """;

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var symbolInfo = model.GetSymbolInfo(invocation);

        Assert.Null(symbolInfo.Symbol);
        Assert.Equal(CandidateReason.OverloadResolutionFailure, symbolInfo.CandidateReason);
        Assert.Equal(2, symbolInfo.CandidateSymbols.Length);
        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.NoOverloadForMethod);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void ConstrainedGenericOverload_OnlyParticipatesWhenConstraintIsSatisfied(
        bool reverseDeclarations,
        bool diagnosticsFirst)
    {
        var overloads = reverseDeclarations
            ? """
                func Select(value: object) -> string { "object" }
                func Select<T: struct>(value: T) -> string { "struct" }
                """
            : """
                func Select<T: struct>(value: T) -> string { "struct" }
                func Select(value: object) -> string { "object" }
                """;
        var source = $$"""
            {{overloads}}

            func TestText() -> string { Select("text") }
            func TestNumber() -> string { Select(1) }
            """;
        var (compilation, tree) = CreateCompilation(source);
        if (diagnosticsFirst)
            Assert.Empty(compilation.GetDiagnostics());

        var model = compilation.GetSemanticModel(tree);
        var invocations = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().ToArray();
        var textMethod = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(invocations[0]).Symbol);
        var numberMethod = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(invocations[1]).Symbol);

        Assert.False(textMethod.IsGenericMethod);
        Assert.Equal(SpecialType.System_Object, Assert.Single(textMethod.Parameters).Type.SpecialType);
        Assert.True(numberMethod.IsGenericMethod);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(numberMethod.TypeArguments).SpecialType);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AmbiguousInvocationSymbolInfo_IsIndependentOfDiagnosticQueryOrder(bool diagnosticsFirst)
    {
        const string source = """
            class First {}
            class Second {}

            func Select(value: First?) -> string { "first" }
            func Select(value: Second?) -> string { "second" }

            func Test() -> string {
                Select(null)
            }
            """;

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();

        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var symbolInfo = model.GetSymbolInfo(invocation);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Null(symbolInfo.Symbol);
        Assert.Equal(CandidateReason.Ambiguous, symbolInfo.CandidateReason);
        Assert.Equal(2, symbolInfo.CandidateSymbols.Length);
        Assert.Contains(diagnostics, diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CallIsAmbiguous);
    }

    [Fact]
    public void LambdaArgument_CanBindToSystemDelegateParameter()
    {
        var source = """
        import System.*
        class C {
            static func takes(handler: Delegate) -> int { 1 }
            func run() -> int {
                return takes(() => 42)
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var symbol = (MethodSymbol)model.GetSymbolInfo(invocation).Symbol!;
        Assert.Equal(SpecialType.System_Delegate, symbol.Parameters[0].Type.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV1501");
    }

    [Fact]
    public void ConcreteReceiver_DoesNotResolveImplementedInterfaceMethodOverConcreteMethod()
    {
        var source = """
        import System.Collections.Immutable.*

        record Person(val Name: string)

        func Test() -> ImmutableList<Person> {
            let people: ImmutableList<Person> = [Person("Alice")]
            return people.Add(Person("Test"))
        }
        """;

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static i => i.Expression is MemberAccessExpressionSyntax
            {
                Name.Identifier.Text: "Add"
            });

        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(invocation).Type);
        Assert.Equal("ImmutableList", type.Name);
        var typeArgument = Assert.Single(type.TypeArguments);
        Assert.Equal("Person", typeArgument.Name);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV1014");
    }

    [Fact]
    public void ConcreteReceiver_CollectionLiteralArgument_IsRejectedForScalarAddParameter()
    {
        var source = """
        import System.Collections.Immutable.*

        record Person(val Name: string)

        func Test() -> ImmutableList<Person> {
            let people: ImmutableList<Person> = [Person("Alice")]
            return people.Add([Person("Test")])
        }
        """;

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static i => i.Expression is MemberAccessExpressionSyntax
            {
                Name.Identifier.Text: "Add"
            });

        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType);
        Assert.Contains(diagnostics, diagnostic => diagnostic.ToString().Contains("Cannot convert from 'List<Person>' to 'Person'", StringComparison.Ordinal));
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.ToString().Contains("Cannot convert from 'collection expression' to 'Person'", StringComparison.Ordinal));
    }

    [Fact]
    public void InterfaceTypedReceiver_CanResolveExplicitInterfaceMember()
    {
        var source = """
        import System.Collections.*
        import System.Collections.Immutable.*

        record Person(val Name: string)

        func Test() -> int {
            let people: ImmutableList<Person> = [Person("Alice")]
            let values: IList = people
            return values.Add(Person("Test"))
        }
        """;

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static i => i.Expression is MemberAccessExpressionSyntax
            {
                Name.Identifier.Text: "Add"
            });

        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(invocation).Symbol);
        Assert.Equal("IList", symbol.ContainingType?.Name);
        Assert.Equal("object?", symbol.Parameters[0].Type.Name);
        Assert.Equal(SpecialType.System_Int32, symbol.ReturnType.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV1014");
    }

    [Fact]
    public void ConcreteReceiver_DoesNotSeeSourceDefinedExplicitInterfaceMember()
    {
        var source = """
        interface ILogger {
            func Log(message: string) -> string
        }

        class QuietLogger : ILogger {
            func ILogger.Log(message: string) -> string {
                return "[quiet]"
            }
        }

        func Test() -> string {
            let logger = QuietLogger()
            return logger.Log("hi")
        }
        """;

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static i => i.Expression is MemberAccessExpressionSyntax
            {
                Name.Identifier.Text: "Log"
            });

        var info = model.GetSymbolInfo(invocation);
        Assert.Null(info.Symbol);
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0117");
    }

    [Fact]
    public void OverloadResolutionPriority_PrefersHigherPrioritySourceMethod()
    {
        var source = """
        import System.Runtime.CompilerServices.*

        class C {
            [OverloadResolutionPriority(1)]
            static func pick(value: object) -> int { 1 }

            static func pick(value: string) -> int { 2 }

            func run() -> int {
                return pick("ok")
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(invocation).Symbol);
        Assert.Equal(SpecialType.System_Object, symbol.Parameters[0].Type.SpecialType);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void OverloadResolutionPriority_PrefersHigherPriorityMetadataMethod()
    {
        var metadataReference = TestMetadataFactory.CreateFileReferenceFromSource(
            """
            import System.Runtime.CompilerServices.*

            public class Library {
                [OverloadResolutionPriority(1)]
                public static func Pick(value: object) -> int { 1 }

                public static func Pick(value: string) -> int { 2 }
            }
            """,
            "OverloadResolutionPriorityFixture");

        var source = """
        class C {
            func run() -> int {
                return Library.Pick("ok")
            }
        }
        """;

        var (compilation, tree) = CreateCompilation(source, references: [.. TestMetadataReferences.Default, metadataReference]);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        Assert.Equal(SpecialType.System_Object, boundInvocation.Method.Parameters[0].Type.SpecialType);
    }

    [Fact]
    public void LambdaArgument_PrefersTypedFuncOverSystemDelegateOverload()
    {
        var source = """
        import System.*
        class C {
            static func pick(handler: Delegate) -> int { 1 }
            static func pick(handler: Func<string>) -> int { 2 }

            func run() -> int {
                return pick(() => "ok")
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var symbol = (MethodSymbol)model.GetSymbolInfo(invocation).Symbol!;
        Assert.Equal("Func", symbol.Parameters[0].Type.Name);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void LambdaArgument_CanBindToSystemMulticastDelegateParameter()
    {
        var source = """
        import System.*
        class C {
            static func takes(handler: MulticastDelegate) -> int { 1 }
            func run() -> int {
                return takes(() => 42)
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var symbol = (MethodSymbol)model.GetSymbolInfo(invocation).Symbol!;
        Assert.Equal(SpecialType.System_MulticastDelegate, symbol.Parameters[0].Type.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV1501");
    }

    [Fact]
    public void LambdaArgument_WithNamedLambdaArgument_InfersFromCompetingDelegateCandidates()
    {
        var source = """
        import System.*
        import System.Collections.Generic.*
        import System.Linq.Expressions.*

        class C {
            static func Pick(source: IEnumerable<int>, selector: Func<int, int>) -> int { 1 }
            static func Pick(source: IEnumerable<int>, selector: Expression<Func<int, string>>) -> int { 2 }

            func run() -> int {
                let values: IEnumerable<int> = [1, 2, 3]
                return Pick(values, selector: x => x + 1)
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);

        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(i => i.Expression is IdentifierNameSyntax { Identifier.Text: "Pick" });

        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        Assert.Equal("Func", boundInvocation.Method.Parameters[1].Type.Name);

        var lambda = tree.GetRoot()
            .DescendantNodes()
            .OfType<SimpleFunctionExpressionSyntax>()
            .Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambda));
        var parameter = Assert.Single(boundLambda.Parameters);
        Assert.Equal(SpecialType.System_Int32, parameter.Type.SpecialType);

        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void PipelineSelect_OnOrderedQueryable_PrefersQueryableOverEnumerable()
    {
        var source = """
        import System.*
        import System.Linq.*
        import System.Collections.Generic.*
        import System.Linq.Expressions.*

        class C {
            func Project(source: IOrderedQueryable<int>) -> IQueryable<string> {
                return source |> Select(x => x.ToString())
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));
        Assert.Empty(diagnostics);
    }

    [Fact]
    public void LambdaArgument_OverloadsWithOptionalTail_DoNotPolluteInference()
    {
        var source = """
        import System.*

        class C {
            static func Transform(projector: Func<int, int>) -> int { 1 }
            static func Transform(projector: Func<string, string>, fallback: string = "") -> int { 2 }

            func run() -> int {
                return Transform(x => x + 1)
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);

        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(i => i.Expression is IdentifierNameSyntax { Identifier.Text: "Transform" });

        var symbol = (MethodSymbol)model.GetSymbolInfo(invocation).Symbol!;
        Assert.Equal("Transform", symbol.Name);
        var projectorType = Assert.IsAssignableFrom<NamedTypeSymbol>(symbol.Parameters[0].Type);
        Assert.Equal(SpecialType.System_Int32, projectorType.TypeArguments[0].SpecialType);

        Assert.DoesNotContain(
            compilation.GetDiagnostics(),
            diagnostic => ReferenceEquals(diagnostic.Descriptor, CompilerDiagnostics.LambdaParameterTypeCannotBeInferred));
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void LambdaArgument_WithRequestDelegateAndSystemDelegateOverloads_PrefersSystemDelegateForSyncLambda()
    {
        var source = """
        import System.*
        import System.Threading.Tasks.*

        namespace Microsoft.AspNetCore.Http {
            public class HttpContext { }
        }

        class C {
            static func map(handler: Func<Microsoft.AspNetCore.Http.HttpContext, Task>) -> int { 1 }
            static func map(handler: Delegate) -> int { 2 }

            func run() -> int {
                return map((name: string) => "ok")
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(i => i.Expression is IdentifierNameSyntax { Identifier.Text: "map" });

        var symbol = (MethodSymbol)model.GetSymbolInfo(invocation).Symbol!;
        Assert.Equal(SpecialType.System_Delegate, symbol.Parameters[0].Type.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV1503");
    }

    [Fact]
    public void LambdaArgument_WithRequestDelegateLikeOverload_PrefersExplicitlyTypedLambdaMatch()
    {
        var source = """
        import System.*
        import System.Threading.Tasks.*

        namespace Microsoft.AspNetCore.Http {
            public class HttpContext { }
        }

        class C {
            static func map(handler: Func<Microsoft.AspNetCore.Http.HttpContext, Task>) -> int { 1 }
            static func map(handler: Func<string, string>) -> int { 2 }

            func run() -> int {
                return map((name: string) => "ok")
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(i => i.Expression is IdentifierNameSyntax { Identifier.Text: "map" });

        var symbol = (MethodSymbol)model.GetSymbolInfo(invocation).Symbol!;
        Assert.Equal("Func", symbol.Parameters[0].Type.Name);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV1501");
    }

    [Fact]
    public void LambdaArgument_WithRequestDelegateLikeOverload_ReportsLambdaBodyDiagnostics()
    {
        var source = """
        import System.*
        import System.Threading.Tasks.*

        namespace Microsoft.AspNetCore.Http {
            public class HttpContext { }
        }

        class C {
            static func map(handler: Func<Microsoft.AspNetCore.Http.HttpContext, Task>) -> int { 1 }
            static func map(handler: Func<string, string>) -> int { 2 }

            func run() -> int {
                return map((name: string) => missingValue)
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, diagnostic =>
            diagnostic.Descriptor == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext &&
            diagnostic.GetMessage().Contains("missingValue"));
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Id == "RAV1501");
    }

    [Fact]
    public void LambdaArgument_WithRequestDelegateLikeOverload_WhenNoSignatureMatches_ReportsConversionDiagnostics()
    {
        var source = """
        import System.*
        import System.Threading.Tasks.*

        namespace Microsoft.AspNetCore.Http {
            public class HttpContext { }
        }

        class C {
            static func map(handler: Func<Microsoft.AspNetCore.Http.HttpContext, Task>) -> int { 1 }
            static func map(handler: Func<string, string>) -> int { 2 }

            func run() -> int {
                return map(() => "ok")
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(
            diagnostics,
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType &&
                          diagnostic.GetMessage().Contains("() -> Task") &&
                          diagnostic.GetMessage().Contains("HttpContext -> Task"));
        Assert.Contains(
            diagnostics,
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType &&
                          diagnostic.GetMessage().Contains("'string'") &&
                          diagnostic.GetMessage().Contains("'Task'"));
        Assert.DoesNotContain(
            diagnostics,
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.NoOverloadForMethod);
    }
}
