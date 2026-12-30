using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Binding;

public sealed class NodeInterestBindingTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void MemberNameDoesNotResolveToSameNamedLambdaParameter(bool tryFirst, bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            class Item {
                val Size: int => 42
            }
            class Container {
                func Run() -> unit {
                    let measure: (Item) -> int = Size => Size.Size
                }
            }
            """);
        var compilation = Compilation.Create("member-name", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var access = tree.GetRoot().DescendantNodes().OfType<MemberAccessExpressionSyntax>().Single();
        if (tryFirst)
            Assert.True(model.TryGetSymbolInfo(access.Name, out _));

        var property = Assert.IsAssignableFrom<PropertySymbol>(model.GetSymbolInfo(access.Name).Symbol);
        Assert.Equal("Item", property.ContainingType?.Name);
        Assert.True(model.TryGetSymbolInfo(access.Name, out var info));
        Assert.True(SymbolEqualityComparer.Default.Equals(property, info.Symbol));
        var parameter = Assert.IsAssignableFrom<ParameterSymbol>(model.GetSymbolInfo(access.Expression).Symbol);
        Assert.Equal("Item", parameter.Type.Name);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void TargetTypedMemberNameDoesNotResolveToSameNamedLocal(bool tryFirst, bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            enum Device {
                CPU
            }

            func Pick() -> Device {
                let CPU = 1
                return .CPU
            }
            """);
        var compilation = Compilation.Create("target-member-name", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var binding = tree.GetRoot().DescendantNodes().OfType<MemberBindingExpressionSyntax>().Single();
        if (tryFirst)
        {
            Assert.True(model.TryGetSymbolInfo(binding.Name, out var first));
            Assert.IsAssignableFrom<FieldSymbol>(first.Symbol);
        }

        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetSymbolInfo(binding.Name).Symbol);
        Assert.Equal("Device", field.ContainingType?.Name);
        Assert.Equal("CPU", field.Name);
        Assert.True(SymbolEqualityComparer.Default.Equals(field, model.GetSymbolInfo(binding).Symbol));
        Assert.True(model.TryGetSymbolInfo(binding.Name, out var info));
        Assert.True(SymbolEqualityComparer.Default.Equals(field, info.Symbol));
    }

    [Fact]
    public void GetSymbolInfo_ResolvesLocalFromSyntaxNodeWithoutPrecomputingDiagnostics()
    {
        const string source = """
class C {
    func Run() -> int {
        let count = 42
        return count
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var identifier = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Last(node => node.Identifier.ValueText == "count");

        var symbol = model.GetSymbolInfo(identifier).Symbol;

        var local = Assert.IsAssignableFrom<LocalSymbol>(symbol);
        Assert.Equal("count", local.Name);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GetSymbolInfo_ValueArgumentDoesNotCompleteUnrelatedDeclarations(bool parameter)
    {
        var source = parameter
            ? "class C { func Consume(value: int) -> unit {} func Run(count: int) -> unit { Consume(count) } }"
            : "class C { func Consume(value: int) -> unit {} func Run() -> unit { let count: int = 42; Consume(count) } }";
        var instrumentation = new PerformanceInstrumentation();
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("value-argument-query", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, performanceInstrumentation: instrumentation));
        var model = compilation.GetSemanticModel(tree);
        var argument = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Single(node => node.Identifier.ValueText == "count" && node.Parent is ArgumentSyntax);

        var before = instrumentation.Setup.CaptureSnapshot();
        var symbol = model.GetSymbolInfo(argument).Symbol;
        var delta = CompilerSetupInstrumentation.Subtract(instrumentation.Setup.CaptureSnapshot(), before);

        Assert.Equal("count", symbol?.Name);
        Assert.Equal(parameter ? SymbolKind.Parameter : SymbolKind.Local, symbol?.Kind);
        Assert.Equal(0, delta.EnsureSourceDeclarationsDeclaredCalls);
        Assert.Equal(0, delta.EnsureSourceDeclarationsCompleteCalls);
    }

    [Fact]
    public void GetTypeInfo_ResolvesLocalReferenceTypeWithoutPrecomputingDiagnostics()
    {
        const string source = """
class C {
    func Run() -> int {
        let count = 42
        return count
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var identifier = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Last(node => node.Identifier.ValueText == "count");

        var typeInfo = model.GetTypeInfo(identifier);

        Assert.Equal(SpecialType.System_Int32, typeInfo.Type?.SpecialType);
        Assert.Equal(SpecialType.System_Int32, typeInfo.ConvertedType?.SpecialType);
    }

    [Fact]
    public void GetSymbolInfo_ResolvesParameterReceiverFromNodeInterestPath()
    {
        const string source = """
class Counter {
    func Increment() -> () { }
}

class C {
    func Run(counter: Counter) -> () {
        counter.Increment()
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var identifier = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Last(node => node.Identifier.ValueText == "counter");

        var symbol = model.GetSymbolInfo(identifier).Symbol;

        var parameter = Assert.IsAssignableFrom<ParameterSymbol>(symbol);
        Assert.Equal("counter", parameter.Name);
    }

    [Fact]
    public void GetTypeInfo_OnFunctionExpression_DoesNotUseNodeInterestBinderFallback()
    {
        const string source = """
class C {
    func Run() -> () {
        let project = (x: int) => x
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var functionExpression = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<FunctionExpressionSyntax>()
            .Single();

        var typeInfo = model.GetTypeInfo(functionExpression);

        var callable = Assert.IsAssignableFrom<NamedTypeSymbol>(typeInfo.Type ?? typeInfo.ConvertedType);
        Assert.Equal(TypeKind.Delegate, callable.TypeKind);
        Assert.Equal(SpecialType.System_Int32, callable.GetDelegateInvokeMethod()?.ReturnType.SpecialType);
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNet_AvailableDelegateType_UsesNamedCallbackParameter(bool bindFirst)
        => AssertNamedCallbackParameter(TargetPlatform.DotNet, bindFirst);

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void NeoClrWithHostReferences_AvailableDelegateType_UsesNamedCallbackParameter(bool bindFirst)
        => AssertNamedCallbackParameter(TargetPlatform.NeoCLR, bindFirst);

    private static void AssertNamedCallbackParameter(TargetPlatform target, bool bindFirst)
    {
        const string source = """
            class Container {
                static func Apply(number: (int) -> int, text: (string) -> string) -> unit {}
                func Run() -> unit {
                    Container.Apply(text: word => word, number: value => value)
                }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("named-callbacks", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        if (bindFirst)
            Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(call));

        var callbacks = call.DescendantNodes().OfType<FunctionExpressionSyntax>().ToArray();
        Assert.Equal(2, callbacks.Length);
        for (var index = 0; index < callbacks.Length; index++)
        {
            Assert.True(model.TryGetAvailableFunctionExpressionDelegateType(callbacks[index], out var type));
            var invoke = Assert.IsAssignableFrom<NamedTypeSymbol>(type).GetDelegateInvokeMethod();
            var expected = index == 0 ? SpecialType.System_String : SpecialType.System_Int32;
            Assert.Equal(expected, Assert.Single(invoke!.Parameters).Type.SpecialType);
            Assert.Equal(expected, invoke.ReturnType.SpecialType);
        }

        if (!bindFirst)
            Assert.False(model.HasCachedBoundNodeForTesting(call));
    }

    [Fact]
    public void TryGetFunctionExpressionDelegateType_ResolvesContextualDelegateWithoutFullDiagnostics()
    {
        const string source = """
class C {
    func Run() -> () {
        let project: (int) -> int = (x) => x
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var functionExpression = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<FunctionExpressionSyntax>()
            .Single();

        var resolved = model.TryGetFunctionExpressionDelegateType(functionExpression, out var delegateType);

        Assert.True(resolved);
        Assert.NotNull(delegateType);
        Assert.Equal(TypeKind.Delegate, delegateType!.TypeKind);
        Assert.Equal(delegateType, model.GetTypeInfo(functionExpression).Type);
    }

    [Fact]
    public void GetSymbolInfo_OnNamedFunctionExpression_ResolvesLambdaMethodFromNodeInterestPath()
    {
        const string source = """
class C {
    func Run() -> () {
        let project = func Step(n: int) -> int => n
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var functionExpression = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<FunctionExpressionSyntax>()
            .Single();

        var symbol = model.GetSymbolInfo(functionExpression).Symbol;

        var method = Assert.IsAssignableFrom<MethodSymbol>(symbol);
        Assert.Equal(MethodKind.LambdaMethod, method.MethodKind);
        Assert.Same(functionExpression.SyntaxTree, method.DeclaringSyntaxReferences.Single().SyntaxTree);
    }

    [Fact]
    public void GetDeclaredSymbol_OnNamedRecursiveFunctionExpression_DoesNotRecurseThroughContainingOwner()
    {
        const string source = """
class C {
    func Run() -> int {
        let compute = func Step(n: int) -> int {
            if n < 1
                0
            else
                Step(n - 1)
        }

        compute(3)
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var functionExpression = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();

        var symbol = model.GetDeclaredSymbol(functionExpression);

        var method = Assert.IsAssignableFrom<MethodSymbol>(symbol);
        Assert.Equal(MethodKind.LambdaMethod, method.MethodKind);
        Assert.Equal("Step", functionExpression.Identifier.ValueText);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GetDeclaredSymbol_LocalFunctionParameterInsideSimpleLambdaKeepsItsOwnType(bool queryLambdaFirst)
    {
        const string source = """
            class C {
                func Run() -> unit {
                    let project: (int) -> string = outer => {
                        func Format(inner: string) -> string {
                            return inner
                        }
                        return Format(outer.ToString())
                    }
                }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("nested-parameter", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var lambda = tree.GetRoot().DescendantNodes().OfType<SimpleFunctionExpressionSyntax>().Single();
        var inner = lambda.DescendantNodes().OfType<ParameterSyntax>().Single(p => p.Identifier.ValueText == "inner");

        if (queryLambdaFirst)
            Assert.Equal(SpecialType.System_Int32, model.GetFunctionExpressionParameterSymbol(lambda.Parameter)?.Type.SpecialType);

        var symbol = Assert.IsAssignableFrom<ParameterSymbol>(model.GetDeclaredSymbol(inner));
        Assert.Equal("inner", symbol.Name);
        Assert.Equal(SpecialType.System_String, symbol.Type.SpecialType);
        Assert.Equal("Format", symbol.ContainingSymbol?.Name);
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_LambdaParameterDefaultsAreAvailableBeforeBinding()
        => AssertLambdaParameterDefaults(TargetPlatform.DotNet);

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrWithHostReferences_LambdaParameterDefaultsAreAvailableBeforeBinding()
        => AssertLambdaParameterDefaults(TargetPlatform.NeoCLR);

    private static void AssertLambdaParameterDefaults(TargetPlatform target)
    {
        const string source = """
            class Container {
                func Provide() -> unit {
                    let f = (name: string, age: int = 20 + 1) => age
                }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("lambda-defaults", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        var model = compilation.GetSemanticModel(tree);
        var lambda = tree.GetRoot().DescendantNodes().OfType<ParenthesizedFunctionExpressionSyntax>().Single();
        var parameters = lambda.ParameterList.Parameters;
        var optional = Assert.IsAssignableFrom<ParameterSymbol>(model.GetFunctionExpressionParameterSymbol(parameters[1]));
        Assert.True(optional.HasExplicitDefaultValue);
        Assert.Equal(21, optional.ExplicitDefaultValue);
        Assert.False(model.GetFunctionExpressionParameterSymbol(parameters[0])!.HasExplicitDefaultValue);
        Assert.False(model.HasCachedBoundNodeForTesting(lambda));

        Assert.True(model.TryGetFunctionExpressionSymbol(lambda, out var function));
        var signature = Assert.IsAssignableFrom<MethodSymbol>(function);
        Assert.Equal(2, signature.Parameters.Length);
        Assert.False(signature.Parameters[0].HasExplicitDefaultValue);
        Assert.True(signature.Parameters[1].HasExplicitDefaultValue);
        Assert.Equal(21, signature.Parameters[1].ExplicitDefaultValue);
        Assert.False(model.HasCachedBoundNodeForTesting(lambda));

        var bound = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambda));
        var boundParameter = bound.Parameters.ElementAt(1);
        Assert.True(boundParameter.HasExplicitDefaultValue);
        Assert.Equal(optional.ExplicitDefaultValue, boundParameter.ExplicitDefaultValue);
        Assert.Equal(21, model.GetFunctionExpressionParameterSymbol(parameters[1])!.ExplicitDefaultValue);
    }

    [Fact]
    public void TryGetFunctionExpressionSymbol_ReturnsContextualParameterType()
    {
        const string source = """
class User(var Name: string)

class C {
    func Run() -> unit {
        let project: (User) -> string = user => user.Name
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var lambda = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<SimpleFunctionExpressionSyntax>()
            .Single();
        var parameterSyntax = lambda.Parameter;
        parameterSyntax.ShouldNotBeNull();

        var reboundParameter = model.GetFunctionExpressionParameterSymbol(parameterSyntax!);
        reboundParameter.ShouldNotBeNull();
        reboundParameter!.Type.Name.ShouldBe("User");

        model.TryGetFunctionExpressionSymbol(lambda, out var symbol).ShouldBeTrue();
        symbol.ShouldNotBeNull();
        symbol!.Parameters.Length.ShouldBe(1);
        symbol.Parameters[0].Type.Name.ShouldBe("User");
        symbol.Parameters[0].Type.TypeKind.ShouldNotBe(TypeKind.Error);
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public void GetSymbolInfo_FunctionExpressionParameterReference_PrefersContextualParameterOverOuterLocal(bool queryInitializerFirst)
        => AssertContextualParameter(TargetPlatform.DotNet, queryInitializerFirst);

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void NeoClrSemanticQueryWithHostReferences_ResolvesContextualParameterOverOuterLocal(bool queryInitializerFirst)
        => AssertContextualParameter(TargetPlatform.NeoCLR, queryInitializerFirst);

    private static void AssertContextualParameter(TargetPlatform target, bool queryInitializerFirst)
    {
        const string source = """
class Payload()

class ContinuationContext(var Result: Payload)

class Computation(var Value: ContinuationContext) {
    func ContinueWith(continuationFunction: (ContinuationContext) -> Payload) -> Payload {
        continuationFunction(Value)
    }
}

class C {
    func Run(value: ContinuationContext) -> Payload {
        let f = func (x: ContinuationContext) {
            Computation(x)
        }

        let x = f(value).ContinueWith(x => {
            return x.Result
        })

        x
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        var model = compilation.GetSemanticModel(syntaxTree);
        var receiver = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Where(member => member.Name.Identifier.ValueText == "Result")
            .Select(member => member.Expression)
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "x");

        if (queryInitializerFirst)
        {
            var initializer = syntaxTree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>()
                .Single(variable => variable.Identifier.ValueText == "f").Initializer!.Value;
            var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(initializer).Type);
            if (target == TargetPlatform.NeoCLR)
                Assert.IsType<Symbols.StructuralFunctionTypeSymbol>(type);
            Assert.Equal(TypeKind.Delegate, type.TypeKind);
            Assert.Equal("Computation", type.GetDelegateInvokeMethod()?.ReturnType.Name);
        }

        var symbol = model.GetSymbolInfo(receiver).Symbol;
        symbol.ShouldNotBeNull();

        var parameter = symbol.ShouldBeAssignableTo<ParameterSymbol>();
        parameter.Type.Name.ShouldBe("ContinuationContext");
    }

    [Fact]
    public void TryGetAvailableLocalDeclarationSymbol_InFunctionExpressionBody_ReturnsLocalShape()
    {
        const string source = """
class Request {
}

class Entry {
}

class App {
    func MapPost(path: string, handler: func (Request) -> unit) -> unit {
    }
}

class C {
    func Run(app: App) -> unit {
        app.MapPost("/", func (request: Request) {
            let entry = Entry()
        })
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "node-interest-binding-tests",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var root = syntaxTree.GetRoot();
        var entryDeclarator = root.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(node => node.Identifier.ValueText == "entry");
        var resolved = model.TryGetAvailableLocalDeclarationSymbol(entryDeclarator, out var local);

        resolved.ShouldBeTrue();
        local.ShouldNotBeNull();
        local!.Type.Name.ShouldBe("Entry");
    }

    [Fact]
    public void GetDeclaredSymbol_OnLambdaDependentLocal_ReturnsContextualResultType()
    {
        const string source = """
import System.*
import System.Linq.*
import System.Collections.Generic.*
import System.Linq.Expressions.*

class User(var Name: string, var IsActive: bool)

class C {
    func Run(users: IQueryable<User>) -> unit {
        let onlyActiveAdults: Expression<System.Func<User, bool>> = user => user.IsActive
        let query = users
            |> Where(onlyActiveAdults)
            |> OrderBy(user => user.Name)
            |> Select(user => user.Name)
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "node-interest-binding-tests",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var root = syntaxTree.GetRoot();
        var queryDeclarator = root.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(node => node.Identifier.ValueText == "query");
        var nameLambdaParameter = root.DescendantNodes()
            .OfType<SimpleFunctionExpressionSyntax>()
            .Last()
            .Parameter;

        var initialLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(queryDeclarator));
        Assert.NotEqual(TypeKind.Error, initialLocal.Type.TypeKind);

        var contextualParameter = Assert.IsAssignableFrom<ParameterSymbol>(model.GetDeclaredSymbol(nameLambdaParameter));
        Assert.Equal("User", contextualParameter.Type.Name);

        var upgradedLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(queryDeclarator));
        Assert.NotEqual(TypeKind.Error, upgradedLocal.Type.TypeKind);

        var queryType = Assert.IsAssignableFrom<NamedTypeSymbol>(upgradedLocal.Type);
        Assert.Equal("IQueryable", queryType.Name);
        Assert.Equal("String", Assert.Single(queryType.TypeArguments).Name);
    }

    [Fact]
    public void TryGetAvailableLocalDeclarationSymbol_OnGenericExtensionExpressionLambdas_ReturnsClosedTypeWithoutBindingStatement()
    {
        const string source = """
import System.*
import System.Linq.*
import System.Collections.Generic.*
import System.Linq.Expressions.*

class User(var Name: string, var IsActive: bool)

class C {
    func Run(users: IQueryable<User>) -> unit {
        let query = users
            |> OrderBy(user => user.Name)
            |> Select(user => user.Name)
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "node-interest-binding-tests",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var root = syntaxTree.GetRoot();
        var queryDeclarator = root.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(node => node.Identifier.ValueText == "query");
        var queryStatement = queryDeclarator.GetAncestor<LocalDeclarationStatementSyntax>();

        var resolved = model.TryGetAvailableLocalDeclarationSymbol(
            queryDeclarator,
            out var local,
            allowInitializerBinding: true);

        resolved.ShouldBeTrue();
        local.ShouldNotBeNull();
        var queryType = local!.Type.ShouldBeAssignableTo<NamedTypeSymbol>();
        queryType.Name.ShouldBe("IQueryable");
        queryType.TypeArguments.Single().Name.ShouldBe("String");
        model.HasCachedBoundNodeForTesting(queryStatement!).ShouldBeFalse();
    }

    [Fact]
    public void TryGetInvocationTargetSymbolInfo_ForPipeExtensionLambda_UsesCompilerOwnedInvocationResult()
    {
        const string source = """
import System.*
import System.Linq.*
import System.Linq.Expressions.*

class User(var Name: string, var IsActive: bool)

class C {
    func Run(users: IQueryable<User>) -> unit {
        let onlyActiveAdults: Expression<System.Func<User, bool>> = user => user.IsActive
        let query = users
            |> Where(onlyActiveAdults)
            |> OrderBy(user => user.Name)
            |> Select(user => user.Name)
    }
}
""";

        var instrumentation = new PerformanceInstrumentation();
        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(
                    OutputKind.ConsoleApplication,
                    performanceInstrumentation: instrumentation));
        var model = compilation.GetSemanticModel(syntaxTree);
        var root = syntaxTree.GetRoot();
        var whereInvocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString() == "Where");

        var setupBefore = instrumentation.Setup.CaptureSnapshot();
        var queryBefore = instrumentation.SemanticQuery.CaptureSnapshot();

        var resolved = model.TryGetInvocationTargetSymbolInfo(whereInvocation, out var info);

        var setupDelta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            setupBefore);
        var queryDelta = SemanticQueryInstrumentation.Subtract(
            instrumentation.SemanticQuery.CaptureSnapshot(),
            queryBefore);
        resolved.ShouldBeTrue();
        var method = info.Symbol.ShouldBeAssignableTo<MethodSymbol>();
        method.Name.ShouldBe("Where");
        method.ContainingType?.Name.ShouldBe("Queryable");
        model.RootBinderCreated.ShouldBeFalse();
        setupDelta.EnsureRootBinderCreatedCalls.ShouldBe(0);
        setupDelta.RootBinderCreations.ShouldBe(0);
        queryDelta.SymbolInfoBinderFallbacks.ShouldBe(0);
    }

    [Fact]
    public void TryGetInvocationTargetSymbolInfo_WithMixedGenericOverloads_ChoosesCallableOverload()
    {
        const string source = """
import System.*
import System.Runtime.CompilerServices.*

class App()

static class EndpointExtensions {
    [ExtensionAttribute]
    static func MapGet(app: App, pattern: string, handler: Delegate) -> int {
        return 0
    }

    [ExtensionAttribute]
    static func MapGet<T>(app: App, pattern: string, handler: Func<T>) -> int {
        return 1
    }
}

class C {
    func Run(app: App) -> unit {
        app.MapGet("/", func () => 1)
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(syntaxTree);
        var invocation = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString() == "app.MapGet");

        var resolved = model.TryGetInvocationTargetSymbolInfo(invocation, out var info);

        resolved.ShouldBeTrue();
        var method = info.Symbol.ShouldBeAssignableTo<MethodSymbol>();
        method.Name.ShouldBe("MapGet");
        method.Parameters.Last().Type.Name.ShouldBe("Func");
    }

    [Fact]
    public void TryGetInvocationTargetSymbolInfo_WithSourceInvocationArgument_BindsAuthoritativeResultAndCachesIt()
    {
        const string source = """
import System.*
import System.Runtime.CompilerServices.*

class DbContextOptionsBuilder()

static class NpgsqlExtensions {
    [ExtensionAttribute]
    static func UseNpgsql(options: DbContextOptionsBuilder, connectionString: string) -> DbContextOptionsBuilder {
        return options
    }

    [ExtensionAttribute]
    static func UseNpgsql(options: DbContextOptionsBuilder, port: int) -> DbContextOptionsBuilder {
        return options
    }
}

class C {
    func GetConnectionString() -> string {
        return ""
    }

    func Run(options: DbContextOptionsBuilder) -> unit {
        options.UseNpgsql(GetConnectionString())
    }
}
""";

        var instrumentation = new PerformanceInstrumentation();
        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
                "node-interest-binding-tests",
                [syntaxTree],
                TestMetadataReferences.Default,
                new CompilationOptions(
                    OutputKind.ConsoleApplication,
                    performanceInstrumentation: instrumentation));
        var model = compilation.GetSemanticModel(syntaxTree);
        var invocation = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString() == "options.UseNpgsql");

        var resolved = model.TryGetInvocationTargetSymbolInfo(invocation, out var info);

        resolved.ShouldBeTrue();
        var method = info.Symbol.ShouldBeAssignableTo<MethodSymbol>();
        method.Name.ShouldBe("UseNpgsql");
        method.Parameters.Single(parameter => parameter.Name == "connectionString")
            .Type.SpecialType.ShouldBe(SpecialType.System_String);

        instrumentation.BinderReentry.Reset();
        var queryBefore = instrumentation.SemanticQuery.CaptureSnapshot();

        var cachedResolved = model.TryGetInvocationTargetSymbolInfo(invocation, out var cachedInfo);

        var queryDelta = SemanticQueryInstrumentation.Subtract(
            instrumentation.SemanticQuery.CaptureSnapshot(),
            queryBefore);
        cachedResolved.ShouldBeTrue();
        cachedInfo.Symbol.ShouldBeSameAs(method);
        instrumentation.BinderReentry.TotalBindExecutions.ShouldBe(0);
        queryDelta.SymbolInfoCacheHits.ShouldBeGreaterThan(0);
        queryDelta.SymbolInfoBinderFallbacks.ShouldBe(0);
        queryDelta.BoundNodeBindFallbacks.ShouldBe(0);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public void GetSymbolInfo_RepeatedInvocationQueriesPreserveOverloadAcrossDiagnostics(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Pick(value: int) -> int { return value }
                static func Pick(value: string) -> string { return value }
                static func Run() -> int { return Pick(42) }
            }
            """);
        var compilation = Compilation.Create("invocation-query-order", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        if (diagnosticsFirst)
            Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));

        for (var pass = 0; pass < 3; pass++)
        {
            foreach (var node in new SyntaxNode[] { invocation, invocation.Expression })
            {
                var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(node).Symbol);
                Assert.Equal("Pick", method.Name);
                Assert.Equal(SpecialType.System_Int32, Assert.Single(method.Parameters).Type.SpecialType);
            }

            Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        }
    }

}
