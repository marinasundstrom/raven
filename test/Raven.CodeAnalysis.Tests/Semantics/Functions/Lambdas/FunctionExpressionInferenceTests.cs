using System;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Semantics.Tests;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class FunctionExpressionInferenceTests : CompilationTestBase
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("+=", 0)]
    [InlineData("+=", 1)]
    [InlineData("-=", 1)]
    public void EventLambdaParameterQueryBeforeDiagnosticsUsesImportedHandler(string op, int first)
    {
        var references = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net10.0"))
            .Select(static path => MetadataReference.CreateFromFile(path)).ToArray();
        var (compilation, tree) = CreateCompilation($$"""
            import System.*
            import System.ComponentModel.*

            class View {
                private val editor: Component = Component()

                init() {
                    editor.Disposed {{op}} (sender, args) => StoreText()
                }

                private func StoreText() { }
            }
            """, references: references);

        var model = compilation.GetSemanticModel(tree);
        var parameters = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single().ParameterList.Parameters;
        var expected = new[] { "object?", "EventArgs" };
        foreach (var index in new[] { first, 1 - first })
        {
            var parameter = model.GetFunctionExpressionParameterSymbol(parameters[index]);
            Assert.Equal(expected[index], parameter?.Type.Name);
        }
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void ConstructorProbePreservesNestedArgumentDiagnostics(bool withFunction, bool genericAlternative)
    {
        var parameter = withFunction ? ", handler: int -> int" : "";
        var argument = withFunction ? ", func (i: int) => i" : "";
        var alternative = genericAlternative ? "class Box<T>(val Value: string, handler: T -> T)" : "";
        var (compilation, tree) = CreateCompilation($$"""
            class Box(val Value: string{{parameter}})
            {{alternative}}

            class Probe {
                func Take(input: string) -> string => input

                func Run(input: string?) -> string {
                    let box = Box(Take(input){{argument}})
                    return box.Value
                }
            }
            """);

        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        Assert.Contains(errors, d => d.Id is "RAV1503" or "RAV1509" &&
            tree.GetText().ToString(d.Location.SourceSpan) == "input");
        using var image = new MemoryStream();
        Assert.False(compilation.Emit(image).Success);
    }

    [Fact]
    public void Lambda_WithoutParameterTypes_UsesTargetDelegateSignature()
    {
        const string code = """
import System.*
class Calculator {
    func Transform(value: int, projector: Func<int, int>) -> int {
        return projector(value)
    }

    func Apply() -> int {
        return Transform(5, delta => delta + 1)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<SimpleFunctionExpressionSyntax>()
            .Single();

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        Assert.False(boundLambda.CandidateDelegates.IsDefaultOrEmpty);

        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var parameter = Assert.Single(boundLambda.Parameters);
        Assert.True(
            SymbolEqualityComparer.Default.Equals(intType, parameter.Type),
            parameter.Type.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));
        Assert.NotNull(boundLambda.Body.Type);
        Assert.True(
            SymbolEqualityComparer.Default.Equals(intType, boundLambda.Body.Type),
            $"{boundLambda.Body.GetType().FullName} - {boundLambda.Body.Type?.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)}");
        Assert.True(
            SymbolEqualityComparer.Default.Equals(intType, boundLambda.ReturnType),
            boundLambda.ReturnType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));
        Assert.True(
            SymbolEqualityComparer.Default.Equals(
                compilation.GetTypeByMetadataName("System.Func`2")?.Construct(intType, intType),
                boundLambda.DelegateType),
            boundLambda.DelegateType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));

        var transformSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<MethodDeclarationSyntax>()
            .First(f => f.Identifier.Text == "Transform");
        var transformSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(transformSyntax));
        var projectorParameter = Assert.Single(transformSymbol.Parameters, p => p.Name == "projector");
        Assert.True(SymbolEqualityComparer.Default.Equals(projectorParameter.Type, boundLambda.DelegateType));
    }

    [Fact]
    public void Lambda_AssignedToMetadataDelegate_InfersParameterTypes()
    {
        const string code = """
import System.*
import System.ComponentModel.*

class Program {
    static func Run() -> unit {
        let handler: PropertyChangedEventHandler = (sender, args) => {
            Console.WriteLine(args.PropertyName ?? "")
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        var parameters = boundLambda.Parameters.ToArray();
        Assert.Equal(2, parameters.Length);

        var propertyChangedArgsType = compilation.GetTypeByMetadataName("System.ComponentModel.PropertyChangedEventArgs");

        Assert.Equal("object?", parameters[0].Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.True(SymbolEqualityComparer.Default.Equals(propertyChangedArgsType, parameters[1].Type));
    }

    [Fact]
    public void LambdaParameter_DeclaredSymbol_UsesInferredType_FromEventSubscription()
    {
        const string code = """
import System.*
import System.ComponentModel.*

open class ObservableBase : INotifyPropertyChanged {
    event PropertyChanged: PropertyChangedEventHandler?

    protected func RaisePropertyChanged(propertyName: string) -> unit {
        PropertyChanged?(self, PropertyChangedEventArgs(propertyName))
    }
}

class MyViewModel : ObservableBase {
    var Title: string = ""
}

class Program {
    static func Main() -> unit {
        let viewModel = MyViewModel()
        viewModel.PropertyChanged += (sender, args) => {
            Console.WriteLine(args.PropertyName ?? "")
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();
        var argsParameterSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single()
            .ParameterList
            .Parameters
            .Single(parameter => parameter.Identifier.ValueText == "args");

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        var boundArgsParameter = boundLambda.Parameters.ElementAt(1);
        var argsParameter = Assert.IsAssignableFrom<ParameterSymbol>(model.GetDeclaredSymbol(argsParameterSyntax));
        var propertyChangedArgsType = compilation.GetTypeByMetadataName("System.ComponentModel.PropertyChangedEventArgs");

        Assert.True(
            SymbolEqualityComparer.Default.Equals(propertyChangedArgsType, boundArgsParameter.Type),
            boundArgsParameter.Type.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));
        Assert.True(SymbolEqualityComparer.Default.Equals(propertyChangedArgsType, argsParameter.Type));
    }

    [Fact]
    public void LambdaParameter_DeclaredSymbol_UsesInferredType_FromSourceDefinedDelegateEventSubscription()
    {
        const string code = """
import System.*

class ChangedArgs(var PropertyName: string)

delegate PropertyChangedHandler(sender: object?, e: ChangedArgs) -> unit

open class ObservableBase {
    event PropertyChanged: PropertyChangedHandler?

    protected func RaisePropertyChanged(propertyName: string) -> unit {
        PropertyChanged?(self, ChangedArgs(propertyName))
    }
}

class MyViewModel : ObservableBase {
    var Title: string = ""
}

class Program {
    static func Main() -> unit {
        let viewModel = MyViewModel()
        viewModel.PropertyChanged += (sender, args) => {
            Console.WriteLine(args.PropertyName ?? "")
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();
        var lambdaParameters = lambdaSyntax.ParameterList.Parameters.ToArray();

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        boundLambda.Parameters.Count().ShouldBe(2);

        var senderParameter = Assert.IsAssignableFrom<ParameterSymbol>(model.GetDeclaredSymbol(lambdaParameters[0]));
        var argsParameter = Assert.IsAssignableFrom<ParameterSymbol>(model.GetDeclaredSymbol(lambdaParameters[1]));
        var objectType = compilation.GetSpecialType(SpecialType.System_Object);
        var changedArgsType = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.GetTypeByMetadataName("ChangedArgs"));

        senderParameter.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("object?");
        SymbolEqualityComparer.Default.Equals(changedArgsType, argsParameter.Type).ShouldBeTrue();
        SymbolEqualityComparer.Default.Equals(objectType.GetNullableType(), boundLambda.Parameters.ElementAt(0).Type).ShouldBeTrue();
        SymbolEqualityComparer.Default.Equals(changedArgsType, boundLambda.Parameters.ElementAt(1).Type).ShouldBeTrue();
    }

    [Fact]
    public void Lambda_WithConflictingDelegateCandidates_SuppressesParameterInferenceDiagnostic()
    {
        const string code = """
import System.*
class Container {
    func Overloaded(pred: Func<int, bool>) -> unit { }
    func Overloaded(pred: Func<string, bool>) -> unit { }

    func Invoke() -> unit {
        Overloaded(value => true)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();

        Assert.DoesNotContain(
            diagnostics,
            diagnostic => ReferenceEquals(
                diagnostic.Descriptor,
                CompilerDiagnostics.LambdaParameterTypeCannotBeInferred));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<SimpleFunctionExpressionSyntax>()
            .Single();

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        Assert.NotNull(boundLambda.Unbound);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("Project(1, x => x + 1, 2, 3)")]
    [InlineData("1 |> Project(x => x + 1, 2, 3)")]
    public void LambdaCandidateWithExpandedArgumentsInfersInput(string expression)
    {
        var (compilation, tree) = CreateCompilation($$"""
            import System.*
            func Project<T>(source: T, selector: Func<T, int>, tail: int ...) -> int => selector(source)
            func Project<T>(source: T, selector: Func<T, T, int>) -> int => selector(source, source)
            let result = {{expression}}
            """);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics));
        var syntax = tree.GetRoot().DescendantNodes().OfType<SimpleFunctionExpressionSyntax>().Single();
        var model = compilation.GetSemanticModel(tree);
        var lambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(syntax));
        Assert.Equal(SpecialType.System_Int32, Assert.Single(lambda.Parameters).Type.SpecialType);
    }

    [Fact]
    public void Lambda_WithCandidateMissingParameters_StillInfersTypeFromValidDelegate()
    {
        const string code = """
import System.*
class Container {
    func Overloaded(projector: Func<int, int>) -> int {
        return projector(1)
    }

    func Overloaded(callback: Action) -> int {
        callback()
        return 0
    }

    func Invoke() -> int {
        return Overloaded(value => value + 1)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<SimpleFunctionExpressionSyntax>()
            .Single();

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var parameter = Assert.Single(boundLambda.Parameters);
        Assert.True(SymbolEqualityComparer.Default.Equals(intType, parameter.Type));
    }

    [Fact]
    public void Lambda_WithoutReturnType_InferredFromBody()
    {
        const string code = """
import System.*
class Container {
    func Provide() -> unit {
        let lambda = (value: int) => value + 1
        lambda(1)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        var lambdaSymbol = Assert.IsAssignableFrom<MethodSymbol>(boundLambda.Symbol);

        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        Assert.True(SymbolEqualityComparer.Default.Equals(intType, boundLambda.ReturnType));
        Assert.True(SymbolEqualityComparer.Default.Equals(intType, lambdaSymbol.ReturnType));
    }

    [Fact]
    public void FuncLambda_WithoutReturnType_InferredFromExpressionBody()
    {
        const string code = """
import System.*
class Container {
    func Provide() -> unit {
        let f = func (a: int, b: int) => a + b
        f(1, 2)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        Assert.True(SymbolEqualityComparer.Default.Equals(intType, boundLambda.ReturnType));
    }

    [Fact]
    public void FuncLambda_WithoutReturnType_InferredFromBlockBody()
    {
        const string code = """
import System.*
class Container {
    func Provide() -> unit {
        let f = func (a: int, b: int) => {
            a + b
        }
        f(1, 2)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        Assert.True(SymbolEqualityComparer.Default.Equals(intType, boundLambda.ReturnType));
    }

    [Fact]
    public void FuncLambda_WithoutReturnType_InferredFromIteratorBody()
    {
        const string code = """
import System.*
import System.Collections.Generic.*

class Container {
    func Provide() -> unit {
        let values = func () => {
            yield 1
            yield 2
        }

        values()
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var enumerableType = Assert.IsAssignableFrom<NamedTypeSymbol>(boundLambda.ReturnType);
        Assert.Equal(SpecialType.System_Collections_Generic_IEnumerable_T, enumerableType.OriginalDefinition.SpecialType);
        Assert.Equal(SpecialType.System_Int32, enumerableType.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void AsyncFuncLambda_WithoutReturnType_InferredFromIteratorBody()
    {
        const string code = """
import System.*
import System.Collections.Generic.*

class Container {
    func Provide() -> unit {
        let values = async func () => {
            yield 1
            yield 2
        }

        values()
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var enumerableType = Assert.IsAssignableFrom<NamedTypeSymbol>(boundLambda.ReturnType);
        Assert.Equal("IAsyncEnumerable`1", enumerableType.OriginalDefinition.MetadataName);
        Assert.Equal(SpecialType.System_Int32, enumerableType.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void FuncLambda_BlockBodyWithoutArrow_CapturesOuterVariable()
    {
        const string code = """
import System.*
class Container {
    func Provide() -> int {
        let offset = 2
        let f = func (value: int) {
            value + offset
        }
        f(3)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var captures = model.GetCapturedVariables(lambdaSyntax);
        Assert.Contains(captures, symbol => symbol.Name == "offset");
    }

    [Fact]
    public void FuncLambda_BlockBodyTailIfElse_ContributesImplicitReturn()
    {
        const string code = """
class Container {
    func Provide() -> int {
        let f = func Fib(n: int) -> int {
            if n < 2 {
                n
            } else {
                Fib(n - 1) + Fib(n - 2)
            }
        }

        f(10)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        Assert.True(SymbolEqualityComparer.Default.Equals(intType, boundLambda.ReturnType));
    }

    [Fact]
    public void FuncLambda_BlockBodyTailIfElseWithoutBraces_ContributesImplicitReturn()
    {
        const string code = """
class Container {
    func Provide() -> int {
        let f = func Fib(n: int) -> int {
            if n < 2
                n
            else
                Fib(n - 1) + Fib(n - 2)
        }

        f(10)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        Assert.True(SymbolEqualityComparer.Default.Equals(intType, boundLambda.ReturnType));
    }

    [Fact]
    public void FuncLambda_AssignedToFunctionTypeSignature_Binds()
    {
        const string code = """
import System.*
class Container {
    func Provide() -> unit {
        let f: (int, int) -> int = func (a: int, b: int) => a + b
        f(1, 2)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        Assert.Equal("(int, int) -> int", local.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Fact]
    public void FuncLambda_WithTypeParametersAndConstraints_Binds()
    {
        const string code = """
import System.Numerics.*

class Container {
    func Provide() -> int {
        let f = func<T>(a: T, b: T) where T: INumber<T> {
            a
        }

        f(2, 3)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        var lambdaSymbol = Assert.IsAssignableFrom<MethodSymbol>(boundLambda.Symbol);

        Assert.True(lambdaSymbol.IsGenericMethod);
        Assert.Single(lambdaSymbol.TypeParameters);
        Assert.NotEmpty(lambdaSymbol.TypeParameters[0].ConstraintTypes);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void RecursiveNameRemainsInBodyScopeAfterBinding(bool replay)
    {
        const string lambda = "func Step(n: int) -> int => Step(n)";
        var value = replay ? $"Keep({lambda})" : lambda;
        var (compilation, tree) = CreateCompilation($$"""
            class Container {
                func Keep(callback: (int) -> int) -> (int) -> int => callback

                func Run() -> int {
                    let f: (int) -> int = {{value}}
                    return f(0)
                }
            }
            """);
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var calls = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().ToArray();
        var recursive = calls.Single(call => call.Expression is IdentifierNameSyntax { Identifier.ValueText: "Step" });
        var outside = calls.Single(call => call.Expression is IdentifierNameSyntax { Identifier.ValueText: "f" });
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(recursive).Symbol);
        Assert.Equal(MethodKind.LambdaMethod, symbol.MethodKind);
        Assert.Empty(model.GetBinder(outside).LookupSymbols("Step"));
        var lookup = Assert.Single(model.GetBinder(recursive).LookupSymbols("Step"));
        Assert.True(SymbolEqualityComparer.Default.Equals(symbol, lookup));
    }

    [Fact]
    public void FuncLambda_WithIdentifier_BindsSelfReferenceInsideBody()
    {
        const string code = """
class Container {
    func Provide() -> unit {
        let f: (int) -> int = func Fib(n: int) => Fib(n)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var fibInvocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .First(inv => inv.Expression is IdentifierNameSyntax identifier && identifier.Identifier.ValueText == "Fib");

        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(fibInvocation).Symbol);
        Assert.Equal(MethodKind.LambdaMethod, symbol.MethodKind);
    }

    [Fact]
    public void FuncLambda_WithIdentifierRecursiveCall_DoesNotCaptureContainingType()
    {
        const string code = """
class Container {
    func Provide() -> int {
        let f: (int) -> int = func Fib(n: int) -> int {
            if n < 2
                n
            else
                Fib(n - 1) + Fib(n - 2)
        }
        f(5)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var captures = model.GetCapturedVariables(lambdaSyntax);

        Assert.DoesNotContain(captures, static symbol => symbol is TypeSymbol { Name: "Container" });
    }

    [Fact]
    public void FuncLambda_WithIdentifier_IsNotVisibleOutsideBody()
    {
        const string code = """
class Container {
    func Provide() -> unit {
        let f: (int) -> int = func Fib(n: int) => Fib(n)
        Fib(1)
    }
}
""";

        var (compilation, _) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Id == "RAV0103");
    }

    [Fact]
    public void FuncLambda_AssignedToDelegateType_BindsAndProjectsBuiltInDelegates()
    {
        const string code = """
import System.*
class Container {
    delegate MyHandler(value: int) -> unit

    func Provide() -> unit {
        let action: Action<int> = func (x: int) {
        }

        let handler: Container.MyHandler = func (x: int) {
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var declarators = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();
        Assert.Equal(2, declarators.Length);

        var actionLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarators[0]));
        var handlerLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarators[1]));

        Assert.Equal("int -> ()", actionLocal.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.StartsWith("delegate MyHandler(", handlerLocal.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("ref", RefKind.Ref)]
    [InlineData("in", RefKind.In)]
    [InlineData("out", RefKind.Out)]
    public void ExplicitLambdaModifierPreservesPassingMode(string modifier, RefKind expected)
    {
        var body = modifier == "out" ? "{ x = 1 }" : "x";
        var (compilation, tree) = CreateCompilation($$"""
            class Container {
                func Provide() -> unit {
                    let f = ({{modifier}} x: int) => {{body}}
                }
            }
            """);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics));
        var syntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var lambda = Assert.IsType<BoundFunctionExpression>(compilation.GetSemanticModel(tree).GetBoundNode(syntax));
        var parameter = Assert.Single(lambda.Parameters);
        Assert.Equal(expected, parameter.RefKind);
        var callable = Assert.IsAssignableFrom<NamedTypeSymbol>(lambda.DelegateType);
        Assert.Equal(expected, Assert.Single(callable.GetDelegateInvokeMethod()!.Parameters).RefKind);
        Assert.Equal(SpecialType.System_Int32, parameter.Type.SpecialType);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void ExplicitLambdaModifierReplayRequiresMatchingDelegate()
    {
        var (compilation, tree) = CreateCompilation("""
            delegate ByValue(x: int) -> int
            delegate ByReference(ref x: int) -> int
            class Container {
                func Provide() -> unit {
                    let f = (ref x: int) => x
                }
            }
            """);
        Assert.Empty(compilation.GetDiagnostics());
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var lambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(syntax));
        var host = Assert.IsAssignableFrom<LambdaBodyServices>(model.GetBinder(syntax));
        var unbound = Assert.IsType<BoundUnboundFunctionExpression>(lambda.Unbound);
        Assert.Null(LambdaBodyReplay.Bind(host, unbound, compilation.GetTypeByMetadataName("ByValue")!));
        var replay = LambdaBodyReplay.Bind(host, unbound, compilation.GetTypeByMetadataName("ByReference")!);
        Assert.NotNull(replay);
        Assert.Equal(RefKind.Ref, Assert.Single(replay.Parameters).RefKind);
    }

    [Fact]
    public void Lambda_ParameterWithDefaultValue_BindsAsOptionalParameter()
    {
        const string code = """
import System.*
class Container {
    func Provide() -> unit {
        let f = (name: string, age: int = 1) => age
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        var parameters = boundLambda.Parameters.ToArray();
        Assert.Equal(2, parameters.Length);
        Assert.False(parameters[0].HasExplicitDefaultValue);
        Assert.True(parameters[1].HasExplicitDefaultValue);
        Assert.Equal(1, parameters[1].ExplicitDefaultValue);
    }

    [Theory]
    [InlineData("ParameterOnly", true)]
    [InlineData("Obsolete", false)]
    public void Lambda_LeadingAttribute_BindsToSingleParameter(string attributeName, bool validTarget)
    {
        var code = $$"""
import System.*

[AttributeUsage(AttributeTargets.Parameter)]
class ParameterOnlyAttribute : Attribute { }

class Container {
    func Provide() -> unit {
        let f = [{{attributeName}}](content: string) => content
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        var errors = diagnostics.Where(diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        if (!validTarget)
        {
            Assert.Equal("RAV0502", Assert.Single(errors).Id);
            return;
        }
        Assert.Empty(errors);

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();

        var syntaxParameter = Assert.Single(lambdaSyntax.ParameterList.Parameters);
        Assert.Single(syntaxParameter.AttributeLists);

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        var parameter = Assert.Single(boundLambda.Parameters);
        Assert.Equal("ParameterOnlyAttribute", Assert.Single(parameter.GetAttributes()).AttributeClass!.Name);
    }

    [Fact]
    public void Lambda_InGenericLinqSelect_DoesNotBindAgainstOpenTypeParameter()
    {
        const string code = """
import System.Linq.*

class Container {
    func Run() -> unit {
        let arr = [1, -1, 3]
        let result = arr.Select(n => if n < 0 { 0 } else { n * 2 })
    }
}
""";

        var (compilation, _) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));
    }

    [Fact]
    public void Lambda_InGenericLinqSelect_WithPatternParameters_TargetsProjectedTypes()
    {
        const string code = """
import System.Linq.*

class Container {
    func Run() -> unit {
        let pairs = [(2, "foo"), (3, "bar")]
        let words = pairs.Select(((number, text)) => text)

        let rows = [[1, 2, 3], [4, 5, 6]]
        let tails = rows.Select(([..tail]) => tail)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var lambdas = root.DescendantNodes()
            .OfType<FunctionExpressionSyntax>()
            .ToArray();

        Assert.Equal(2, lambdas.Length);

        var tupleLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdas[0]));
        Assert.Equal(SpecialType.System_String, tupleLambda.ReturnType.SpecialType);

        var collectionLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdas[1]));
        var collectionReturn = Assert.IsAssignableFrom<NamedTypeSymbol>(collectionLambda.ReturnType);
        Assert.Equal("List", collectionReturn.Name);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(collectionReturn.TypeArguments).SpecialType);

        var locals = root.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .ToDictionary(
                static declarator => declarator.Identifier.ValueText,
                declarator => Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator)));

        Assert.Equal("IEnumerable<string>", locals["words"].Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal("IEnumerable<List<int>>", locals["tails"].Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Fact]
    public void Lambda_InGenericLinqSelect_QualifiedOptionCases_InfersOptionType()
    {
        const string code = """
import System.*
import System.Linq.*

public union Optional<T> {
    case Some(value: T)
    case None
}

class Container {
    func Run() -> unit {
        let arr = [1, -1, 3]
        let result = arr.Select(n => if n < 0 {
            Optional<int>.None
        } else {
            Optional<int>.Some(n * 2)
        })
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var resultDeclarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(d => d.Identifier.Text == "result");

        var resultLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(resultDeclarator));
        var resultType = Assert.IsAssignableFrom<NamedTypeSymbol>(resultLocal.Type);
        var elementType = Assert.Single(resultType.TypeArguments);

        var expectedOption = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.GetTypeByMetadataName("Optional`1"))
            .Construct(compilation.GetSpecialType(SpecialType.System_Int32));

        Assert.True(
            SymbolEqualityComparer.Default.Equals(expectedOption, elementType),
            $"Expected: {expectedOption.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)}, Actual: {elementType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)}");
    }

    [Fact]
    public void Lambda_InGenericLinqSelect_QualifiedResultCases_InfersResultType()
    {
        const string code = """
import System.*
import System.Linq.*

union Result<T, E> {
    case Ok(value: T)
    case Error(data: E)
}

class Container {
    func Run() -> unit {
        let arr = [1, -1, 3]
        let result = arr.Select(n => if n < 0 {
            Result<int, string>.Error("neg")
        } else {
            Result<int, string>.Ok(n * 2)
        })
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var resultDeclarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(d => d.Identifier.Text == "result");

        var resultLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(resultDeclarator));
        var resultType = Assert.IsAssignableFrom<NamedTypeSymbol>(resultLocal.Type);
        var elementType = Assert.Single(resultType.TypeArguments);

        var expectedResult = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.GetTypeByMetadataName("Result`2"))
            .Construct(
                compilation.GetSpecialType(SpecialType.System_Int32),
                compilation.GetSpecialType(SpecialType.System_String));

        Assert.True(
            SymbolEqualityComparer.Default.Equals(expectedResult, elementType),
            $"Expected: {expectedResult.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)}, Actual: {elementType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)}");
    }

    [Fact]
    public void Lambda_InGenericLinqSelect_QualifiedCustomUnionCases_InfersCarrierType()
    {
        const string code = """
import System.*
import System.Linq.*

union Response<T, E> {
    case Success(value: T)
    case Failure(error: E)
}

class Container {
    func Run() -> unit {
        let arr = [1, -1, 3]
        let result = arr.Select(n => if n < 0 {
            Response<int, string>.Failure("neg")
        } else {
            Response<int, string>.Success(n * 2)
        })
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var resultDeclarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(d => d.Identifier.Text == "result");

        var resultLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(resultDeclarator));
        var resultType = Assert.IsAssignableFrom<NamedTypeSymbol>(resultLocal.Type);
        var elementType = Assert.Single(resultType.TypeArguments);

        var expectedResponse = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.GetTypeByMetadataName("Response`2"))
            .Construct(
                compilation.GetSpecialType(SpecialType.System_Int32),
                compilation.GetSpecialType(SpecialType.System_String));

        Assert.True(
            SymbolEqualityComparer.Default.Equals(expectedResponse, elementType),
            $"Expected: {expectedResponse.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)}, Actual: {elementType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)}");
    }

    [Fact]
    public void Lambda_InGenericLinqSelect_SiblingClasses_InfersCommonBaseType()
    {
        const string code = """
import System.*
import System.Linq.*

class Container {
    func Run() -> unit {
        let arr = [1, -1, 3]
        let result = arr.Select(n => if n < 0 {
            InvalidOperationException()
        } else {
            ApplicationException()
        })
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var resultDeclarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(d => d.Identifier.Text == "result");

        var resultLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(resultDeclarator));
        var resultType = Assert.IsAssignableFrom<NamedTypeSymbol>(resultLocal.Type);
        var elementType = Assert.Single(resultType.TypeArguments);

        var expectedException = compilation.GetTypeByMetadataName("System.Exception");
        Assert.NotNull(expectedException);
        Assert.True(
            SymbolEqualityComparer.Default.Equals(expectedException, elementType),
            $"Expected: {expectedException!.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)}, Actual: {elementType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)}");
    }

    [Fact]
    public void Lambda_InGenericLinqSelect_ImplicitOperatorTargets_InfersBestCommonType()
    {
        const string code = """
import System.*
import System.Linq.*

class A {
    static func implicit(value: A) -> string { return "a" }
}

class B {
    static func implicit(value: B) -> string { return "b" }
}

class Container {
    func Run() -> unit {
        let arr = [1, -1, 3]
        let result = arr.Select(n => if n < 0 { A() } else { B() })
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var resultDeclarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(d => d.Identifier.Text == "result");

        var resultLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(resultDeclarator));
        var resultType = Assert.IsAssignableFrom<NamedTypeSymbol>(resultLocal.Type);
        var elementType = Assert.Single(resultType.TypeArguments);
        Assert.Equal("String", elementType.Name);
    }

    [Fact]
    public void Lambda_InGenericLinqWhere_AllowsMemberAccessOnConcreteRecordType()
    {
        const string code = """
import System.Linq.*
import System.Collections.Generic.*

record class RatePlan(Carrier: string)

class Container {
    func HasCarrier(carrier: string) -> bool {
        let plans: List<RatePlan> = [RatePlan("NorthStar")]
        let selected = plans.Where(p => p.Carrier == carrier)
        return selected.Any()
    }
}
""";

        var (compilation, _) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));
    }

    [Fact]
    public void Lambda_LocalDeclaration_InfersFuncDelegate()
    {
        const string code = """
import System.*
class Container {
    func Provide() -> unit {
        let projector = (value: int) => value + 2
        let result = projector(1)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var declarator = root
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .First(d => d.Identifier.Text == "projector");
        var lambdaSyntax = declarator
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();

        var localSymbol = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var funcDefinition = compilation.GetTypeByMetadataName("System.Func`2");
        Assert.NotNull(funcDefinition);
        NamedTypeSymbol expectedDelegateDefinition = Assert.IsAssignableFrom<NamedTypeSymbol>(funcDefinition);
        NamedTypeSymbol expectedDelegate = (NamedTypeSymbol)expectedDelegateDefinition.Construct(intType, intType);

        NamedTypeSymbol actualDelegate = Assert.IsAssignableFrom<NamedTypeSymbol>(localSymbol.Type);
        var actualArgs = string.Join(", ", actualDelegate.TypeArguments.Select(arg => arg.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)));
        var expectedArgs = string.Join(", ", expectedDelegate.TypeArguments.Select(arg => arg.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat)));
        var actualDisplay = actualDelegate.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat);
        var expectedDisplay = expectedDelegate.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat);

        Assert.Equal(expectedDisplay, actualDisplay);
        Assert.Equal(expectedArgs, actualArgs);

        var lambdaTypeInfo = model.GetTypeInfo(lambdaSyntax);
        NamedTypeSymbol lambdaType = Assert.IsAssignableFrom<NamedTypeSymbol>(lambdaTypeInfo.Type);
        Assert.Equal(expectedDisplay, lambdaType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        NamedTypeSymbol boundDelegate = Assert.IsAssignableFrom<NamedTypeSymbol>(boundLambda.DelegateType);
        Assert.Equal(expectedDisplay, boundDelegate.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));
    }

    [Fact]
    public void Lambda_GlobalDeclaration_UsesFuncDelegate()
    {
        const string code = """
import System.*

let projector = (value: int) => value + 2
let result = projector(1)
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var declarator = root
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .First(d => d.Identifier.Text == "projector");
        var lambdaSyntax = declarator
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();

        var localSymbol = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var funcDefinition = compilation.GetTypeByMetadataName("System.Func`2");
        Assert.NotNull(funcDefinition);
        NamedTypeSymbol expectedDelegateDefinition = Assert.IsAssignableFrom<NamedTypeSymbol>(funcDefinition);
        NamedTypeSymbol expectedDelegate = (NamedTypeSymbol)expectedDelegateDefinition.Construct(intType, intType);

        NamedTypeSymbol actualDelegate = Assert.IsAssignableFrom<NamedTypeSymbol>(localSymbol.Type);
        var actualDisplay = actualDelegate.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat);
        var expectedDisplay = expectedDelegate.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat);
        Assert.Equal(expectedDisplay, actualDisplay);

        var lambdaTypeInfo = model.GetTypeInfo(lambdaSyntax);
        NamedTypeSymbol lambdaType = Assert.IsAssignableFrom<NamedTypeSymbol>(lambdaTypeInfo.Type);
        Assert.Equal(expectedDisplay, lambdaType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        NamedTypeSymbol boundDelegate = Assert.IsAssignableFrom<NamedTypeSymbol>(boundLambda.DelegateType);
        Assert.Equal(expectedDisplay, boundDelegate.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));
    }

    [Fact]
    public void Lambda_WithOverloadSpecificDelegate_RebindsToSelectedMethod()
    {
        const string code = """
import System.*
class Container {
    func Overloaded(projector: Func<int, int>, value: int) -> int {
        return projector(value)
    }

    func Overloaded(projector: Func<string, string>, value: string) -> string {
        return projector(value)
    }

    func Invoke() -> int {
        return Overloaded(value => value + 1, 5)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var invocationSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(i => i.Expression is IdentifierNameSyntax { Identifier.ValueText: "Overloaded" });

        var invocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocationSyntax));
        var method = Assert.IsAssignableFrom<MethodSymbol>(invocation.Method);

        Assert.Equal("Overloaded", method.Name);

        var funcDefinition = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.GetTypeByMetadataName("System.Func`2"));
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var expectedDelegate = Assert.IsAssignableFrom<NamedTypeSymbol>(funcDefinition.Construct(intType, intType));

        var projectorParameter = Assert.Single(method.Parameters, p => p.Name == "projector");
        Assert.Equal(
            expectedDelegate.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat),
            projectorParameter.Type.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat));

        var lambdaArgument = Assert.IsAssignableFrom<BoundFunctionExpression>(invocation.Arguments.First());
        Assert.NotNull(lambdaArgument.Unbound);
        Assert.False(lambdaArgument.CandidateDelegates.IsDefaultOrEmpty);
        var lambdaParameter = Assert.Single(lambdaArgument.Parameters);
        Assert.True(SymbolEqualityComparer.Default.Equals(intType, lambdaParameter.Type));
    }

    [Fact]
    public void Lambda_AssignedToLocal_InvocationBindsToDelegateInvoke()
    {
        const string code = """
import System.*
class Calculator {
    func Compute() -> int {
        let add = (left: int, right: int) -> int => left + right
        return add(2, 3)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var invocationSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocationSyntax));
        Assert.Equal("Invoke", boundInvocation.Method.Name);

        Assert.NotNull(boundInvocation.Receiver);
        var receiver = boundInvocation.Receiver!;
        var delegateType = Assert.IsAssignableFrom<NamedTypeSymbol>(receiver.Type);
        Assert.Equal(TypeKind.Delegate, delegateType.TypeKind);
        Assert.Same(delegateType.GetDelegateInvokeMethod(), boundInvocation.Method);
    }

    [Fact]
    public void Lambda_ReturningLambda_WithExplicitReturnType_ComposesSuccessfully()
    {
        const string code = """
import System.*

let makeAdder = (x: int) -> (int -> int) => (a: int) => x + a
""";

        var (compilation, _) = CreateCompilation(code, options: new CompilationOptions(OutputKind.ConsoleApplication));
        var diagnostics = compilation.GetDiagnostics();

        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));
    }

    [Fact]
    public void Lambda_WithUnionCaseConstructor_ConvertsToDelegateReturnType()
    {
        const string code = """
import System.*

public union Optional<T> {
    case Some(value: T)
    case None
}

class Container {
    func Map(value: int, selector: Func<int, Optional<int>>) -> Optional<int> {
        return selector(value)
    }

    func Test() -> Optional<int> {
        return Map(1, n => if n < 0 { Optional<int>.None } else { Optional<int>.Some(n * 2) })
    }
}
""";

        var (compilation, _) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));
    }

    [Fact]
    public void MetadataDelegate_PreservesDelegateTypeKind_WhenConstructed()
    {
        const string code = "class Container { }";

        var (compilation, _) = CreateCompilation(code);

        var definition = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.GetTypeByMetadataName("System.Func`2"));
        Assert.Equal(TypeKind.Delegate, definition.TypeKind);

        var constructed = Assert.IsAssignableFrom<NamedTypeSymbol>(definition.Construct(
            compilation.GetSpecialType(SpecialType.System_Int32),
            compilation.GetSpecialType(SpecialType.System_Int32)));
        Assert.Equal(TypeKind.Delegate, constructed.TypeKind);
    }

    [Fact]
    public void GenericFunction_WithCollectionLiteralAndLambda_InfersTypeParameterFromCollection()
    {
        const string source = """
import System.Collections.Generic.*

ForEach([1, 2], no => {})

func ForEach<T>(source: IEnumerable<T>, callback: T -> ()) -> () { }
""";
        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambda = tree.GetRoot().DescendantNodes().OfType<SimpleFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambda));
        var parameter = Assert.Single(boundLambda.Parameters);
        Assert.Equal(SpecialType.System_Int32, parameter.Type.SpecialType);
    }

    [Fact]
    public void GenericFunction_WithMethodGroupArgument_InfersTypeParameterAndResolvesOverload()
    {
        const string source = """
import System.*
import System.Console.*
import System.Collections.Generic.*

let items: List<int> = [1, 2, 3]
ForEach(items, WriteLine)

func ForEach<T>(source: IEnumerable<T>, callback: T -> ()) -> () { }
""";
        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(n => n.Expression is IdentifierNameSyntax id && id.Identifier.ValueText == "ForEach");
        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        Assert.True(boundInvocation.Method.IsGenericMethod);
        Assert.Equal(SpecialType.System_Int32, boundInvocation.Method.TypeArguments[0].SpecialType);

        var writeLineNode = tree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(n => n.Identifier.ValueText == "WriteLine");
        var symbolInfo = model.GetSymbolInfo(writeLineNode);
        var selectedMethod = Assert.IsAssignableFrom<MethodSymbol>(symbolInfo.Symbol);
        Assert.Equal("WriteLine", selectedMethod.Name);
        Assert.Equal(SpecialType.System_Int32, selectedMethod.Parameters[0].Type.SpecialType);
    }

    [Fact]
    public void GenericFunction_WithTypedSourceAndLambda_InfersTypeParameter()
    {
        const string source = """
import System.Collections.Generic.*

let items: IEnumerable<int> = [1, 2, 3]
ForEach(items, x => {})

func ForEach<T>(source: IEnumerable<T>, callback: T -> ()) -> () { }
""";
        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambda = tree.GetRoot().DescendantNodes().OfType<SimpleFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambda));
        var parameter = Assert.Single(boundLambda.Parameters);
        Assert.Equal(SpecialType.System_Int32, parameter.Type.SpecialType);
    }

    [Fact]
    public void GenericFunction_WithExplicitTypeArguments_AndActionLambda_DoesNotRequireFurtherInference()
    {
        const string source = """
import System.*

class Container {
    static func Create<T>(handler: Action<T>) -> unit { }

    static func Main() -> unit {
        Create<int>(value => {})
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambda = tree.GetRoot().DescendantNodes().OfType<SimpleFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambda));
        var parameter = Assert.Single(boundLambda.Parameters);
        Assert.Equal(SpecialType.System_Int32, parameter.Type.SpecialType);
    }

    [Fact]
    public void GenericFunction_WithExplicitTypeArgumentsAndTwoExpressionLambdas_TargetTypesBothLambdas()
    {
        const string source = """
import System.*
import System.Linq.Expressions.*

class VehicleStatus {
    static func Serialize(status: VehicleStatus) -> string {
        return "ok"
    }

    static func Deserialize(json: string) -> VehicleStatus {
        return VehicleStatus()
    }
}

class PropertyBuilder<TModel> {
    func HasConversion<TProvider>(
        convertToProviderExpression: Expression<Func<TModel, TProvider>>,
        convertFromProviderExpression: Expression<Func<TProvider, TModel>>) -> unit { }
}

class Program {
    static func Main() -> unit {
        let builder = PropertyBuilder<VehicleStatus>()
        builder.HasConversion<string>(
            status => VehicleStatus.Serialize(status),
            json => VehicleStatus.Deserialize(json))
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdas = tree.GetRoot()
            .DescendantNodes()
            .OfType<SimpleFunctionExpressionSyntax>()
            .ToArray();
        Assert.Equal(2, lambdas.Length);

        var convertToProvider = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdas[0]));
        var convertToProviderParameter = Assert.Single(convertToProvider.Parameters);
        Assert.Equal("VehicleStatus", convertToProviderParameter.Type.Name);
        Assert.Equal(SpecialType.System_String, convertToProvider.ReturnType.SpecialType);

        var convertFromProvider = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdas[1]));
        var convertFromProviderParameter = Assert.Single(convertFromProvider.Parameters);
        Assert.Equal(SpecialType.System_String, convertFromProviderParameter.Type.SpecialType);
        Assert.Equal("VehicleStatus", convertFromProvider.ReturnType.Name);
    }

    [Fact]
    public void GenericTypeConstructor_WithSameNamedNonGenericType_InfersTypeParameterFromExplicitLambdaParameter()
    {
        const string source = """
import System.*

open class Endpoint {
    init(handler: Delegate) { }
}

class GET : Endpoint {
    init(pattern: string, handler: () -> string) : base(handler) { }
}

class GET<T> : Endpoint {
    init(pattern: string, handler: T -> string) : base(handler) { }
}

let endpoint = GET("/{id:int}", func (id: int) => id.ToString())
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var objectCreation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(invocation => invocation.Expression is IdentifierNameSyntax identifier &&
                                  identifier.Identifier.ValueText == "GET");

        var boundCreation = Assert.IsType<BoundObjectCreationExpression>(model.GetBoundNode(objectCreation));
        var constructedGet = Assert.IsAssignableFrom<NamedTypeSymbol>(boundCreation.Type);
        Assert.Equal("GET", constructedGet.Name);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(constructedGet.TypeArguments).SpecialType);

        var lambda = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambda));
        Assert.Equal(SpecialType.System_Int32, Assert.Single(boundLambda.Parameters).Type.SpecialType);
    }

    [Fact]
    public void GenericTypeConstructor_WithSameNamedNonGenericType_KeepsMatchingNonGenericConstructor()
    {
        const string source = """
import System.*

open class Endpoint {
    init(handler: Delegate) { }
}

class GET : Endpoint {
    init(pattern: string, handler: int -> string) : base(handler) { }
}

class GET<T> : Endpoint {
    init(pattern: string, handler: T -> string) : base(handler) { }
}

let endpoint = GET("/{id:int}", func (id: int) => id.ToString())
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var objectCreation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(invocation => invocation.Expression is IdentifierNameSyntax identifier &&
                                  identifier.Identifier.ValueText == "GET");

        var boundCreation = Assert.IsType<BoundObjectCreationExpression>(model.GetBoundNode(objectCreation));
        Assert.Equal(0, boundCreation.Constructor.ContainingType.Arity);
    }

    [Fact]
    public void GenericTypeConstructor_WithSameNamedNonGenericType_SkipsInapplicableNonGenericConstructor()
    {
        const string source = """
import System.*

open class Endpoint {
    init(handler: Delegate) { }
}

class GET : Endpoint {
    init(pattern: string, handler: string -> string) : base(handler) { }
}

class GET<T> : Endpoint {
    init(pattern: string, handler: T -> string) : base(handler) { }
}

let endpoint = GET("/{id:int}", func (id: int) => id.ToString())
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var objectCreation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(invocation => invocation.Expression is IdentifierNameSyntax identifier &&
                                  identifier.Identifier.ValueText == "GET");

        var boundCreation = Assert.IsType<BoundObjectCreationExpression>(model.GetBoundNode(objectCreation));
        var constructedGet = Assert.IsAssignableFrom<NamedTypeSymbol>(boundCreation.Type);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(constructedGet.TypeArguments).SpecialType);
    }

    [Fact]
    public void Lambda_TargetingAction_CanDiscardExpressionBodyResult()
    {
        const string source = """
import System.*

class Builder {
    func Configure() -> int {
        return 1
    }
}

class Container {
    static func Create(handler: Action<Builder>) -> unit { }

    static func Main() -> unit {
        Create(builder => builder.Configure())
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambda = tree.GetRoot().DescendantNodes().OfType<SimpleFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambda));
        var parameter = Assert.Single(boundLambda.Parameters);
        Assert.Equal("Builder", parameter.Type.Name);
        Assert.Equal(SpecialType.System_Unit, boundLambda.ReturnType.SpecialType);
        Assert.Equal(SpecialType.System_Unit, boundLambda.Body.Type?.SpecialType);
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(lambda.ExpressionBody!.Expression).Type?.SpecialType);
    }

    [Fact]
    public void GenericFunction_WithExpressionSelectorAndActionBuilder_InfersNullablePropertyType()
    {
        const string source = """
import System.*
import System.Linq.Expressions.*

class VehicleStatus {
    func ToText() -> string {
        return "ok"
    }
}

class Vehicle {
    var Status: VehicleStatus = VehicleStatus()
}

class PropertyBuilder<T> {
    func ToJson() -> unit { }
}

class EntityBuilder<TEntity> {
    func ComplexProperty<TProperty>(
        selector: Expression<Func<TEntity, TProperty?>>,
        buildAction: Action<PropertyBuilder<TProperty>>) -> unit { }
}

class Program {
    static func Main() -> unit {
        let builder = EntityBuilder<Vehicle>()
        builder.ComplexProperty(vehicle => vehicle.Status, property => property.ToJson())
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdas = tree.GetRoot().DescendantNodes().OfType<SimpleFunctionExpressionSyntax>().ToArray();
        Assert.Equal(2, lambdas.Length);

        var selector = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdas[0]));
        var selectorParameter = Assert.Single(selector.Parameters);
        Assert.Equal("Vehicle", selectorParameter.Type.Name);
        var selectorReturnType = Assert.IsType<NullableTypeSymbol>(selector.ReturnType);
        Assert.Equal("VehicleStatus", selectorReturnType.UnderlyingType.Name);

        var action = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdas[1]));
        var actionParameter = Assert.Single(action.Parameters);
        var actionParameterType = Assert.IsAssignableFrom<NamedTypeSymbol>(actionParameter.Type);
        Assert.Equal("PropertyBuilder", actionParameterType.Name);
        Assert.Equal("VehicleStatus", Assert.Single(actionParameterType.TypeArguments).Name);
        Assert.Equal(SpecialType.System_Unit, action.ReturnType.SpecialType);
    }

    [Fact]
    public void GenericFunction_ToDictionary_WithTwoLambdas_InfersTypeParameters()
    {
        const string source = """
import System.*
import System.Linq.*

func Main() {
    let o = [1, 2, 3].ToDictionary(x => x, y => y)
}
""";
        var options = new CompilationOptions(OutputKind.ConsoleApplication);
        var (compilation, tree) = CreateCompilation(source, options: options);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(n => n.Expression is MemberAccessExpressionSyntax m && m.Name.Identifier.Text == "ToDictionary");

        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        var returnType = Assert.IsAssignableFrom<NamedTypeSymbol>(boundInvocation.Type);
        Assert.Equal("Dictionary", returnType.Name);
        Assert.Equal(2, returnType.TypeArguments.Length);
        Assert.Equal(SpecialType.System_Int32, returnType.TypeArguments[0].SpecialType);
        Assert.Equal(SpecialType.System_Int32, returnType.TypeArguments[1].SpecialType);

        var lambdas = tree.GetRoot()
            .DescendantNodes()
            .OfType<SimpleFunctionExpressionSyntax>()
            .ToDictionary(lambda => lambda.Parameter.Identifier.ValueText);

        var xLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdas["x"]));
        var xParam = Assert.Single(xLambda.Parameters);
        Assert.Equal(SpecialType.System_Int32, xParam.Type.SpecialType);

        var yLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdas["y"]));
        var yParam = Assert.Single(yLambda.Parameters);
        Assert.Equal(SpecialType.System_Int32, yParam.Type.SpecialType);
    }

    [Fact]
    public void GenericFunction_WithOpenDelegateInputType_ReportsNoApplicableOverload()
    {
        const string code = """
class Container {
    static func Build<T>(projector: T -> int) -> int {
        return 0
    }

    func Run() -> int {
        return Build(x => x)
    }
}
""";

        var (compilation, _) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(
            diagnostics,
            diagnostic => ReferenceEquals(
                diagnostic.Descriptor,
                CompilerDiagnostics.NoOverloadForMethod));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NestedClosureCapturesFactoryParameterWithoutCapturingItInFactory(bool isStatic)
    {
        var modifier = isStatic ? "static " : "";
        var (compilation, tree) = CreateCompilation($$"""
            import System.*

            class Probe {
                static func Run() -> int {
                    let make: Func<int, Func<int>> = {{modifier}}func(key: int) => func() => key
                    return make(7)()
                }
            }
            """);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var functions = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().ToArray();
        Assert.Equal(2, functions.Length);
        Assert.Empty(model.GetCapturedVariables(functions[0]));
        Assert.Equal("key", Assert.Single(model.GetCapturedVariables(functions[1])).Name);
    }

    [Fact]
    public void StaticFactoryCannotForwardAnEnclosingLocalThroughANestedClosure()
    {
        var (compilation, _) = CreateCompilation("""
            import System.*

            class Probe {
                static func Run() -> int {
                    let outside = 7
                    let make: Func<int, Func<int>> = static func(key: int) => func() => key + outside
                    return make(1)()
                }
            }
            """);
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d =>
            ReferenceEquals(d.Descriptor, CompilerDiagnostics.StaticFunctionExpressionCannotCapture)));
        Assert.Contains("outside", diagnostic.GetMessage());
    }

    [Fact]
    public void StaticFuncExpression_CapturingOuterLocal_ReportsDiagnostic()
    {
        const string code = """
class C {
    func M() -> int {
        let offset = 2
        let f = static func (x: int) {
            x + offset
        }

        return f(1)
    }
}
""";

        var (compilation, _) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(
            diagnostics,
                diagnostic => ReferenceEquals(
                diagnostic.Descriptor,
                CompilerDiagnostics.StaticFunctionExpressionCannotCapture));
    }

    [Fact]
    public void ContinueWith_FunctionExpressionBody_ResolvesReceiverAndResultMember()
    {
        const string code = """
import System.Console.*
import System.Threading.Tasks.*

async func Main() -> Task {
    let f = async func (a: int, b: int) {
        await Task.FromResult(a + b)
    }

    let x = f(2, 3).ContinueWith(x => {
        x.Result
    })

    WriteLine(await f(2, 3))
}
""";

        var (compilation, tree) = CreateCompilation(code, options: new CompilationOptions(OutputKind.ConsoleApplication));
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var memberAccess = tree.GetRoot()
            .DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Single(access => access.Name is IdentifierNameSyntax { Identifier.ValueText: "Result" });

        var resultSymbol = Assert.IsAssignableFrom<PropertySymbol>(model.GetSymbolInfo(memberAccess).Symbol);
        Assert.Equal("Result", resultSymbol.Name);
        Assert.Equal(SpecialType.System_Int32, resultSymbol.Type.SpecialType);

        var receiverIdentifier = Assert.IsType<IdentifierNameSyntax>(memberAccess.Expression);
        var receiverSymbol = Assert.IsAssignableFrom<ParameterSymbol>(model.GetSymbolInfo(receiverIdentifier).Symbol);
        var receiverType = Assert.IsAssignableFrom<NamedTypeSymbol>(receiverSymbol.Type);
        Assert.Equal("Task", receiverType.Name);
        Assert.Single(receiverType.TypeArguments);
        Assert.Equal(SpecialType.System_Int32, receiverType.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void Lambda_WithPositionalDestructuringParameter_UsesInferredTupleType()
    {
        const string code = """
import System.*
class C {
    func Apply(projector: Func<(int, int), int>) -> int {
        return projector((4, 6))
    }

    func Test() -> int {
        return Apply(((a, b)) => a + b)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var tupleParameter = Assert.Single(boundLambda.Parameters);
        Assert.IsAssignableFrom<TupleTypeSymbol>(tupleParameter.Type);

        var localNames = lambdaSyntax
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Select(id => model.GetSymbolInfo(id).Symbol)
            .OfType<LocalSymbol>()
            .Select(local => local.Name)
            .ToHashSet(StringComparer.Ordinal);
        Assert.Contains("a", localNames);
        Assert.Contains("b", localNames);
    }

    [Fact]
    public void Lambda_WithSequenceDestructuringParameter_SupportsIrrefutableRest()
    {
        const string code = """
import System.*
class C {
    func Apply(projector: Func<int[], int>) -> int {
        return projector([1, 2, 3])
    }

    func Test() -> int {
        return Apply(([...rest]) => rest[0] + rest[1] + rest[2])
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var arrayParameter = Assert.Single(boundLambda.Parameters);
        Assert.IsAssignableFrom<ArrayTypeSymbol>(arrayParameter.Type);

        var restSymbols = lambdaSyntax
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Where(id => id.Identifier.ValueText == "rest")
            .Select(id => model.GetSymbolInfo(id).Symbol)
            .OfType<LocalSymbol>()
            .Where(local => local.Name == "rest")
            .ToArray();
        Assert.NotEmpty(restSymbols);
        Assert.All(restSymbols, local => Assert.IsAssignableFrom<ArrayTypeSymbol>(local.Type));
    }

    [Fact]
    public void Lambda_WithPositionalDestructuringParameter_SupportsRecordDeconstruct()
    {
        const string code = """
import System.*

record class Pair(Left: int, Right: int)

class C {
    func Apply(projector: Func<Pair, int>) -> int {
        return projector(Pair(4, 6))
    }

    func Test() -> int {
        return Apply(((left, right)) => left + right)
    }
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var parameter = Assert.Single(boundLambda.Parameters);
        Assert.IsAssignableFrom<NamedTypeSymbol>(parameter.Type);

        var localNames = lambdaSyntax
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Select(id => model.GetSymbolInfo(id).Symbol)
            .OfType<LocalSymbol>()
            .Select(local => local.Name)
            .ToHashSet(StringComparer.Ordinal);
        Assert.Contains("left", localNames);
        Assert.Contains("right", localNames);
    }
}

public class FunctionExpressionInferenceDiagnosticsTests : DiagnosticTestBase
{
    [Fact]
    public void Lambda_DefaultWithIncompatibleType_ReportsConversionDiagnostic()
    {
        const string code = """let f = (age: int = "wrong") => age""";
        CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.ParameterDefaultValueCannotConvert.Id)
                .WithAnySpan().WithArguments("age", "int")
        ]).Verify();
    }

    [Fact]
    public void Lambda_RequiredParameterAfterOptionalParameter_ReportsDiagnostic()
    {
        const string code = "let f = (first: int = 1, second: int) => second";

        var verifier = CreateVerifier(
            code,
            [new DiagnosticResult(CompilerDiagnostics.OptionalParameterMustBeTrailing.Id)
                .WithAnySpan()
                .WithArguments("second")]);

        verifier.Verify();
    }

    [Fact]
    public void Lambda_WithErrorTypeArgument_DoesNotReportConversionError()
    {
        const string code = """
func apply(value: int, transform: int -> int) -> int {
    transform(value)
}

let doubled = x => x * 2

let result = apply(5, doubled)
""";

        var verifier = CreateVerifier(
            code,
            [
                new DiagnosticResult("RAV2200").WithSpan(5, 15, 5, 16).WithArguments("x"),
            ]);

        verifier.Verify();
    }

    [Fact]
    public void Lambda_WithBodyError_ReportsBodyDiagnostics()
    {
        const string code = """
import System.*

class Container {
    func Map(projector: Func<string, string>) -> unit { }

    func Test() -> unit {
        Map((name: string) => missingValue)
    }
}
""";

        var verifier = CreateVerifier(
            code,
            [
                new DiagnosticResult(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id).WithAnySpan().WithArguments("missingValue"),
            ]);

        verifier.Verify();
    }

    [Fact]
    public void Lambda_WithDestructuredParameterBodyError_DoesNotReportOverloadCascade()
    {
        const string code = """
import System.*
import System.Linq.*

class Container {
    func Test() -> unit {
        let x2: int[][] = [[1, 2], [2, 3, 4]]
        let r2 = x2.Select(([..rest]) => b)
    }
}
""";

        var verifier = CreateVerifier(
            code,
            [
                new DiagnosticResult(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id).WithAnySpan().WithArguments("b"),
            ]);

        verifier.Verify();
    }

    [Fact]
    public void GenericFallbackLambda_WithIncompatibleExplicitReturn_ReportsReturnedExpression()
    {
        const string code = """
import System.*

func parse(input: string) -> int {
    let value = int.Parse(input).UnwrapOrElse(() => {
        return ""
    })
    return value
}
""";

        var compilation = Compilation.Create(
            "invalid_explicit_lambda_return",
            [SyntaxTree.ParseText(code)],
            TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var literalStart = code.IndexOf("\"\"", StringComparison.Ordinal);
        var literalSpan = new Raven.CodeAnalysis.Text.TextSpan(literalStart, 2);
        var diagnostic = Assert.Single(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType &&
                diagnostic.Location.SourceSpan == literalSpan);

        Assert.Equal(literalSpan, diagnostic.Location.SourceSpan);
        Assert.Contains("string", diagnostic.GetMessage(), StringComparison.Ordinal);
        Assert.Contains("int", diagnostic.GetMessage(), StringComparison.Ordinal);
    }

    [Fact]
    public void GenericFallbackLambda_LocalFunctionReturnDoesNotDisplaceOuterDiagnostic()
    {
        const string code = """
            import System.*

            func parse(input: string) -> int {
                let value = int.Parse(input).UnwrapOrElse(() => {
                    func nested() -> int {
                        return 42
                    }
                    return "wrong"
                })
                return value
            }
            """;

        var compilation = Compilation.Create(
            "nested_lambda_return",
            [SyntaxTree.ParseText(code)],
            TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostic = Assert.Single(compilation.GetDiagnostics(),
            d => d.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType);
        var span = diagnostic.Location.SourceSpan;
        Assert.Equal("\"wrong\"", code.Substring(span.Start, span.Length));
    }

    [Fact]
    public void GenericFallbackLambda_WithEmptyBlock_ReportsVisibleBodyDiagnostic()
    {
        const string code = """
import System.*

func parse(input: string) -> int {
    let value = int.Parse(input).UnwrapOrElse(() => {
    })
    return value
}
""";

        var compilation = Compilation.Create(
            "empty_lambda_block",
            [SyntaxTree.ParseText(code)],
            TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostic = Assert.Single(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType);

        Assert.True(diagnostic.Location.SourceSpan.Length > 0);
        Assert.Contains("()", diagnostic.GetMessage(), StringComparison.Ordinal);
        Assert.Contains("int", diagnostic.GetMessage(), StringComparison.Ordinal);
    }

    [Fact]
    public void GenericFallbackLambda_WithIncompatibleTailReturn_ReportsTailExpression()
    {
        const string code = """
import System.*

func parse(input: string) -> int {
    let value = int.Parse(input).UnwrapOrElse(() => {
        ""
    })
    return value
}
""";

        var compilation = Compilation.Create(
            "invalid_tail_lambda_return",
            [SyntaxTree.ParseText(code)],
            TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var literalStart = code.IndexOf("\"\"", StringComparison.Ordinal);
        var literalSpan = new Raven.CodeAnalysis.Text.TextSpan(literalStart, 2);
        var diagnostic = Assert.Single(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType &&
                diagnostic.Location.SourceSpan == literalSpan);

        Assert.Equal(literalSpan, diagnostic.Location.SourceSpan);
        Assert.Contains("string", diagnostic.GetMessage(), StringComparison.Ordinal);
        Assert.Contains("int", diagnostic.GetMessage(), StringComparison.Ordinal);
    }
}
