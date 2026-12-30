using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class ScopedParameterTests : CompilationTestBase
{
    [Fact]
    public void ScopedValueParameter_IsParsedAndClassified()
    {
        const string source = """
            func Consume(scoped value: System.Span<int>) {}
            """;

        var (compilation, tree) = CreateCompilation(source);
        var parameter = tree.GetRoot()
            .DescendantNodes()
            .OfType<ParameterSyntax>()
            .Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(
            compilation.GetSemanticModel(tree).GetDeclaredSymbol(parameter.Parent!.Parent!));

        Assert.Equal(SyntaxKind.ScopedKeyword, parameter.ScopedKeyword.Kind);
        Assert.Equal(ScopedKind.ScopedValue, method.Parameters[0].ScopedKind);
    }

    [Fact]
    public void ScopedRefParameter_IsParsedAndClassified()
    {
        const string source = """
            func Consume(scoped ref value: int) {}
            """;

        var (compilation, tree) = CreateCompilation(source);
        var parameter = tree.GetRoot()
            .DescendantNodes()
            .OfType<ParameterSyntax>()
            .Single();
        var declaration = tree.GetRoot()
            .DescendantNodes()
            .OfType<FunctionStatementSyntax>()
            .Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(
            compilation.GetSemanticModel(tree).GetDeclaredSymbol(declaration));

        Assert.Equal(SyntaxKind.ScopedKeyword, parameter.ScopedKeyword.Kind);
        Assert.Equal(RefKind.Ref, method.Parameters[0].RefKind);
        Assert.Equal(ScopedKind.ScopedRef, method.Parameters[0].ScopedKind);
    }

    [Theory]
    [InlineData("return value")]
    [InlineData("let alias = value\nreturn alias")]
    [Trait("Target", "DotNet")]
    [InlineData("return value[1..3]")]
    [InlineData("let alias = value[1..3]\nreturn alias")]
    [InlineData("return value.Length match { 0 => value\n _ => value }")]
    public void ScopedRefLikeParameter_CannotEscapeThroughReturn(string body)
    {
        var source = $$"""
            func Leak(scoped value: System.Span<int>) -> System.Span<int> {
                {{body}}
            }
            """;

        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(
            compilation.GetDiagnostics().Where(d => d.Descriptor.Id == "RAV0353"));

        Assert.Contains("value", diagnostic.GetMessage(), StringComparison.Ordinal);
    }

    [Fact]
    public void UnscopedRefLikeParameter_CanBeReturned()
    {
        const string source = """
            func Identity(value: System.Span<int>) -> System.Span<int> {
                return value
            }
            """;

        var (compilation, _) = CreateCompilation(source);

        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Descriptor.Id == "RAV0353");
    }

    [Theory]
    [InlineData("out value: int")]
    [InlineData("ref value: System.Span<int>")]
    public void CSharpDefaultScopedParameters_AreClassifiedAsScopedRef(string parameterSource)
    {
        var source = $"func Consume({parameterSource}) {{}}";
        var (compilation, tree) = CreateCompilation(source);
        var declaration = tree.GetRoot()
            .DescendantNodes()
            .OfType<FunctionStatementSyntax>()
            .Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(
            compilation.GetSemanticModel(tree).GetDeclaredSymbol(declaration));

        Assert.Equal(ScopedKind.ScopedRef, Assert.Single(method.Parameters).ScopedKind);
    }

    [Theory]
    [InlineData("func Invalid(scoped value: int) {}")]
    [InlineData("class C { func Invalid(scoped value: string) {} }")]
    [InlineData("let invalid = (scoped value: int) => value")]
    [InlineData("func Invalid(scoped params values: int[]) {}")]
    public void ScopedOrdinaryValueParameter_IsRejected(string source)
    {
        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0354");
    }

    [Theory]
    [InlineData("func Valid(scoped value: System.Span<int>) {}")]
    [InlineData("func Valid(scoped ref value: int) {}")]
    [InlineData("func Valid(scoped in value: int) {}")]
    [InlineData("func Valid(scoped out value: int) { value = 0 }")]
    public void ScopedRefLikeOrReferenceParameter_IsAllowed(string source)
    {
        var (compilation, _) = CreateCompilation(source);

        Assert.DoesNotContain(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0354");
    }

    [Fact]
    public void ScopedReferenceParameter_CannotBeCaptured()
    {
        const string source = """
            func Outer(scoped ref value: int) {
                let capture = () => value
            }
            """;

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0356");
    }

    [Fact]
    public void Override_CannotRemoveScopedContract()
    {
        const string source = """
            open class Base {
                virtual func Use(scoped value: System.Span<int>) {}
            }

            class Derived : Base {
                override func Use(value: System.Span<int>) {}
            }
            """;

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0358");
    }

    [Fact]
    public void ExplicitInterfaceImplementation_CannotRemoveScopedContract()
    {
        const string source = """
            interface IConsumer {
                func Use(scoped value: System.Span<int>)
            }

            class Consumer : IConsumer {
                func IConsumer.Use(value: System.Span<int>) {}
            }
            """;

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0358");
    }

    [Fact]
    public void Override_CanStrengthenScopedContract()
    {
        const string source = """
            open class Base {
                virtual func Use(value: System.Span<int>) {}
            }

            class Derived : Base {
                override func Use(scoped value: System.Span<int>) {}
            }
            """;

        var (compilation, _) = CreateCompilation(source);

        Assert.DoesNotContain(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0358");
    }

    [Theory]
    [InlineData("out", "source = 1", "source")]
    [InlineData("out", "source = 1; let copy = source", "copy")]
    [InlineData("scoped ref", "", "source")]
    [InlineData("scoped ref", "let copy = source", "copy")]
    [InlineData("scoped in", "", "source")]
    [InlineData("scoped in", "let copy = source", "copy")]
    [Trait("Target", "Shared")]
    public void ScopedReference_AllowsOrdinaryValueCopyThroughOutParameter(
        string modifier, string setup, string value)
    {
        var (compilation, _) = CreateCompilation($$"""
            func Copy({{modifier}} source: int, out destination: int) {
                {{setup}}
                destination = {{value}}
            }
            """);

        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData("string", "\"value\"")]
    [InlineData("System.DateTime", "System.DateTime(2026, 1, 1)")]
    [Trait("Target", "Shared")]
    public void OutParameter_AllowsReferenceAndStructValueCopies(string type, string value)
    {
        var (compilation, _) = CreateCompilation($$"""
            func Copy(out source: {{type}}, out destination: {{type}}) {
                source = {{value}}
                destination = source
            }
            """);

        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void ScopedValue_CannotBeAssignedThroughRefParameter()
    {
        const string source = """
            func Store(
                scoped value: System.Span<int>,
                ref destination: System.Span<int>
            ) {
                destination = value
            }
            """;

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0353");
    }

    [Fact]
    public void ScopedValue_CannotBeStoredInFieldThroughRefParameter()
    {
        const string source = """
            ref struct Holder {
                field Value: System.Span<int>
            }

            func Store(scoped value: System.Span<int>, ref holder: Holder) {
                holder.Value = value
            }
            """;

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0353");
    }

    [Fact]
    public void ScopedValue_CannotBeStoredInSelfField()
    {
        const string source = """
            ref struct Holder {
                field Value: System.Span<int>

                func Store(scoped value: System.Span<int>) {
                    self.Value = value
                }
            }
            """;

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0353");
    }

    [Fact]
    public void IndexerOverride_CannotRemoveScopedContract()
    {
        const string source = """
            open class Base {
                virtual val self[scoped index: System.Span<int>]: int {
                    get => 0
                }
            }

            class Derived : Base {
                override val self[index: System.Span<int>]: int {
                    get => 0
                }
            }
            """;

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0358");
    }
}
