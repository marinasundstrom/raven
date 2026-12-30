using System.Linq;
using System.Reflection;
using System.Threading.Tasks;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class SemanticModelCachingTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void SourceMemberLookup_ReconstructsGenericReceiverAcrossTrees(bool reverseTrees)
    {
        var definition = SyntaxTree.ParseText("""
            class Box<T> {
                val Value: T { get; }
                func Read() -> T => Value
                func Read(fallback: T) -> T => fallback
            }
            """);
        var consumer = SyntaxTree.ParseText("class Consumer {}");
        var compilation = CreateCompilation(reverseTrees ? new[] { consumer, definition } : new[] { definition, consumer });
        var declaration = definition.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var box = Assert.IsAssignableFrom<NamedTypeSymbol>(compilation.GetSemanticModel(definition).GetDeclaredSymbol(declaration));
        var receiver = Assert.IsAssignableFrom<NamedTypeSymbol>(box.Construct(compilation.GetSpecialType(SpecialType.System_Int32)));
        var model = compilation.GetSemanticModel(consumer);

        Assert.True(model.TryEnsureSourceTypeMemberSignatureDeclared(receiver, "Read", out var methods));
        var overloads = methods.GetMembers("Read").OfType<MethodSymbol>().ToArray();
        Assert.Equal(2, overloads.Length);
        Assert.All(overloads, method => Assert.Equal(SpecialType.System_Int32, method.ReturnType.SpecialType));
        Assert.True(model.TryEnsureSourceTypeMemberSignatureDeclared(receiver, "Value", out var properties));
        var property = Assert.Single(properties.GetMembers("Value").OfType<PropertySymbol>());
        Assert.Equal(SpecialType.System_Int32, property.Type.SpecialType);
        Assert.False(model.TryEnsureSourceTypeMemberSignatureDeclared(receiver, "Missing", out var unchanged));
        Assert.Same(receiver, unchanged);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("input")]
    [InlineData("copy")]
    public void AvailableMemberType_UsesConstructedReceiverAndCachesItsProperty(string receiver)
    {
        var tree = SyntaxTree.ParseText($$"""
            record class Box<T>(val Value: T)
            class Reader {
                func Read(input: Box<int>) -> int {
                    let copy: Box<int> = input
                    return {{receiver}}.Value
                }
            }
            """);
        var model = CreateCompilation(tree).GetSemanticModel(tree);
        var access = tree.GetRoot().DescendantNodes().OfType<MemberAccessExpressionSyntax>().Single();

        Assert.True(model.TryGetAvailableTypeInfo(access, out var info));
        Assert.Equal(SpecialType.System_Int32, info.Type?.SpecialType);
        Assert.True(model.TryGetCachedSymbolInfo(access, out var cached));
        var property = Assert.IsAssignableFrom<PropertySymbol>(cached.Symbol);
        Assert.Equal("Value", property.Name);
        Assert.Equal(SpecialType.System_Int32, property.Type.SpecialType);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("1")]
    [InlineData("1 + 2")]
    public void AvailableExpressionType_PreservesNumericConversionAcrossRepeatedQueries(string expression)
    {
        var tree = SyntaxTree.ParseText($"let value: double = {expression}");
        var model = CreateCompilation(tree).GetSemanticModel(tree);
        var initializer = tree.GetRoot().DescendantNodes().OfType<EqualsValueClauseSyntax>().Single().Value;

        Assert.True(model.TryGetAvailableTypeInfo(initializer, out var initial));
        Assert.Equal(SpecialType.System_Int32, initial.Type?.SpecialType);
        Assert.Equal(SpecialType.System_Double, initial.ConvertedType?.SpecialType);
        Assert.True(initial.Conversion.IsImplicit);
        Assert.True(initial.Conversion.IsNumeric);
        Assert.True(model.TryGetAvailableTypeInfo(initializer, out var cached));
        Assert.Same(initial.Type, cached.Type);
        Assert.Same(initial.ConvertedType, cached.ConvertedType);
        Assert.Equal(initial.Conversion, cached.Conversion);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("class Box<T> {}", "Box<int>", "Box")]
    [InlineData("union class Choice<T> { case Some(value: T); case None }", "Choice<int>", "Choice")]
    [InlineData("import System.Collections.Generic.*", "List<int>", "List")]
    [InlineData("import System.Collections.Generic.List", "List<int>", "List")]
    public void AvailableTypeInfo_ResolvesConstructedParameterTypesBeforeBodyBinding(
        string declaration, string annotation, string expectedName)
    {
        var tree = SyntaxTree.ParseText($$"""
            {{declaration}}
            func Use(item: {{annotation}}) {}
            """);
        var model = CreateCompilation(tree).GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<TypeAnnotationClauseSyntax>().Last().Type;

        Assert.True(model.TryGetAvailableTypeInfo(syntax, out var initial));
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(initial.Type);
        Assert.Equal(expectedName, type.Name);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(type.TypeArguments).SpecialType);
        Assert.True(model.TryGetAvailableTypeInfo(syntax, out var cached));
        Assert.Same(type, cached.Type);
    }

    [Fact, Trait("Target", "Shared")]
    public void ShallowLocalMissDoesNotPreventLaterInitializerBinding()
    {
        var tree = SyntaxTree.ParseText("let transform = (value: int) => value");
        var model = CreateCompilation(tree).GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();

        Assert.False(model.TryGetAvailableLocalDeclarationSymbol(declarator, out var missing,
            allowInitializerBinding: false, allowBindingFallback: false));
        Assert.Null(missing);
        Assert.True(model.TryGetStableLocalDeclarationSymbol(declarator, out var resolved));
        var local = Assert.IsAssignableFrom<LocalSymbol>(resolved);
        Assert.Equal(TypeKind.Delegate, local.Type.TypeKind);
        Assert.True(model.TryGetAvailableLocalDeclarationSymbol(declarator, out var cached));
        Assert.Same(local, cached);
    }

    [Fact, Trait("Target", "Shared")]
    public void RemoveCachedBoundNode_RebindingDoesNotReuseTypeFromTheSameSpan()
    {
        var tree = SyntaxTree.ParseText("let value = Placeholder");
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var reference = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>().Single();
        var first = compilation.GetSpecialType(SpecialType.System_Int32);
        var second = compilation.GetSpecialType(SpecialType.System_String);

        model.CacheBoundNode(reference, new BoundTypeExpression(first));
        Assert.True(model.TryGetAvailableTypeInfo(reference, out var initial));
        Assert.Same(first, initial.Type);

        model.RemoveCachedBoundNode(reference);
        model.CacheBoundNode(reference, new BoundTypeExpression(second));
        Assert.True(model.TryGetAvailableTypeInfo(reference, out var rebound));
        Assert.Same(second, rebound.Type);
    }

    [Fact, Trait("Target", "Shared")]
    public void ExistingModelLookupDoesNotRunSetupOrPublishTransientModels()
    {
        var tree = SyntaxTree.ParseText("class Owner {}");
        var compilation = Compilation.Create("Lookup", [tree]);
        Assert.False(compilation.TryGetExistingSemanticModel(tree, out var missing));
        Assert.Null(missing);
        Assert.False(compilation.IsSetupComplete);

        Assert.True(compilation.TryGetSemanticModelForDeclarationBinding(tree, out var model));
        Assert.Same(model, compilation.GetSemanticModel(tree));
        var transient = compilation.CreateTransientSemanticModel(tree);
        Assert.NotSame(model, transient);
        Assert.True(compilation.TryGetExistingSemanticModel(tree, out var existing));
        Assert.Same(model, existing);
    }

    [Fact, Trait("Target", "Shared")]
    public void GetSemanticModel_RegisteredGeneratedTreeKeepsOwnerBeforeTextProjection()
    {
        var owner = SyntaxTree.ParseText("class Owner {}");
        var other = SyntaxTree.ParseText("class Other {}");
        var generated = SyntaxTree.ParseText("class Other {}");
        var compilation = CreateCompilation(owner).AddSyntaxTrees(other);
        var model = compilation.GetSemanticModel(owner);
        compilation.RegisterGeneratedSyntaxTree(generated, model);

        Assert.True(compilation.TryGetExistingSemanticModel(generated, out var existing));
        Assert.Same(model, existing);
        Assert.Same(model, compilation.CreateTransientSemanticModel(generated));
        Assert.Same(model, compilation.GetSemanticModel(generated));
        Assert.Same(model, compilation.GetSemanticModel(generated, 0));
        Assert.Same(model, compilation.GetSemanticModel(generated, generated.Length));
        Assert.Throws<ArgumentOutOfRangeException>(() => compilation.GetSemanticModel(generated, -1));
        Assert.Throws<ArgumentOutOfRangeException>(() => compilation.GetSemanticModel(generated, generated.Length + 1));
    }

    [Fact]
    public void GetSemanticModel_DistinguishesNullAndForeignSyntaxTrees()
    {
        var tree = SyntaxTree.ParseText("let value = 1");
        var foreignTree = SyntaxTree.ParseText("let value = 1");
        var compilation = CreateCompilation(tree);

        var nullException = Assert.Throws<ArgumentNullException>(() => compilation.GetSemanticModel(null!));
        var foreignException = Assert.Throws<ArgumentException>(() => compilation.GetSemanticModel(foreignTree));
        var transientException = Assert.Throws<ArgumentException>(() => compilation.CreateTransientSemanticModel(foreignTree));

        Assert.Equal("syntaxTree", nullException.ParamName);
        Assert.Equal("syntaxTree", foreignException.ParamName);
        Assert.Equal("syntaxTree", transientException.ParamName);
    }

    [Fact]
    public void GetSemanticModel_ReturnsStableInstanceUnderConcurrentQueries()
    {
        var tree = SyntaxTree.ParseText("""
class C {
    func Test() -> int {
        1
    }
}
""");
        var compilation = CreateCompilation(tree);
        var models = new SemanticModel[128];

        Parallel.For(0, models.Length, i =>
        {
            models[i] = compilation.GetSemanticModel(tree);
        });

        var first = models[0];
        Assert.NotNull(first);
        Assert.All(models, model => Assert.Same(first, model));
    }

    [Fact]
    public void TransientSemanticModel_DoesNotReportDuplicateSourceTypeDiagnostics()
    {
        var tree = SyntaxTree.ParseText("""
namespace Samples.VehicleCosts

class VehicleDbContext {
}
""");

        var compilation = CreateCompilation(tree);
        _ = compilation.GetSemanticModel(tree);
        compilation.EnsureSourceDeclarationsComplete();

        var transientModel = compilation.CreateTransientSemanticModel(tree);
        var diagnostics = transientModel.GetDiagnostics();

        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Id == "RAV0600");
    }

    [Fact]
    public void TransientSemanticModel_PreservesRealDuplicateSourceTypeDiagnostics()
    {
        var tree = SyntaxTree.ParseText("""
namespace Samples.VehicleCosts

class VehicleDbContext {
}

class VehicleDbContext {
}
""");

        var compilation = CreateCompilation(tree);
        _ = compilation.GetSemanticModel(tree);
        compilation.EnsureSourceDeclarationsComplete();

        var transientModel = compilation.CreateTransientSemanticModel(tree);
        var diagnostics = transientModel.GetDiagnostics();

        Assert.Contains(diagnostics, diagnostic => diagnostic.Id == "RAV0600");
    }

    [Fact]
    public void RepeatedCachedNodeLookup_DoesNotRebindContextualRoot()
    {
        var code = """
class C {
    func Test(flag: bool) {
        if flag {
            ()
        }
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var ifStatement = tree.GetRoot().DescendantNodes().OfType<IfStatementSyntax>().First();
        var condition = ifStatement.Condition;

        var first = model.GetBoundNode(condition);

        Assert.NotNull(model.TryGetCachedBoundNode(condition));
        Assert.NotNull(model.TryGetCachedBoundNode(ifStatement));

        model.RemoveCachedBoundNode(ifStatement);
        Assert.Null(model.TryGetCachedBoundNode(ifStatement));

        var second = model.GetBoundNode(condition);

        Assert.Same(first, second);
        Assert.Null(model.TryGetCachedBoundNode(ifStatement));
    }

    [Fact]
    public void GetDeclaredSymbol_ForInvocationLocalWithCommonReturnType_UsesAvailableSemanticState()
    {
        var code = """
class Widget {
}

class Factory {
    static func Make(value: int) -> Widget {
        return Widget()
    }

    static func Make(text: string) -> Widget {
        return Widget()
    }
}

class C {
    func Test() {
        let item = Factory.Make(1)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var declarator = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(static node => node.Identifier.ValueText == "item");
        var invocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString() == "Factory.Make");

        Assert.True(model.TryGetAvailableTypeInfo(invocation, out var availableTypeInfo));
        Assert.Equal("Widget", availableTypeInfo.Type?.Name);

        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));

        Assert.Equal("Widget", local.Type.Name);
    }

    [Fact]
    public void GetDeclaredSymbol_ForInvocationLocalWithDistinctArgumentTypes_UsesAvailableSemanticState()
    {
        var code = """
class Widget {
}

class Factory {
    static func Make(value: int) -> Widget {
        return Widget()
    }

    static func Make(text: string) -> string {
        return text
    }
}

class C {
    func Test() {
        let item = Factory.Make(1)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var declarator = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(static node => node.Identifier.ValueText == "item");
        var invocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString() == "Factory.Make");

        Assert.True(model.TryGetAvailableTypeInfo(invocation, out var availableTypeInfo));
        Assert.Equal("Widget", availableTypeInfo.Type?.Name);

        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));

        Assert.Equal("Widget", local.Type.Name);
        Assert.Null(model.TryGetCachedBoundNode(invocation));
    }

    [Fact]
    public void CacheBoundNode_WhenIncomingNodeIsRejected_PreservesSelectedNodeReportingState()
    {
        var tree = SyntaxTree.ParseText("""
class C {
    func Test() {
        let value = 1
        value
    }
}
""");
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var declarator = root.DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(static node => node.Identifier.ValueText == "value");
        var reference = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Last(static node => node.Identifier.ValueText == "value");
        var binder = model.GetIncrementalSemanticQueryBinderForTesting(reference);
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        var selected = new BoundLocalAccess(local);
        var rejected = new BoundErrorExpression(compilation.ErrorTypeSymbol, local);

        using (binder.Diagnostics.CreateNonReportingScope())
            model.CacheBoundNode(reference, selected, binder);

        Assert.True(model.IsCachedBoundNodeNonReportingForTesting(reference));
        Assert.True(model.IsCachedSymbolMappingNonReportingForTesting(reference));

        model.CacheBoundNode(reference, rejected, binder);

        Assert.Same(selected, model.TryGetCachedBoundNode(reference));
        Assert.True(model.IsCachedBoundNodeNonReportingForTesting(reference));
        Assert.True(model.IsCachedSymbolMappingNonReportingForTesting(reference));

        model.RemoveCachedBoundNode(reference);
        model.CacheBoundNode(reference, selected, binder);

        Assert.False(model.IsCachedBoundNodeNonReportingForTesting(reference));
        Assert.False(model.IsCachedSymbolMappingNonReportingForTesting(reference));

        using (binder.Diagnostics.CreateNonReportingScope())
            model.CacheBoundNode(reference, rejected, binder);

        Assert.Same(selected, model.TryGetCachedBoundNode(reference));
        Assert.False(model.IsCachedBoundNodeNonReportingForTesting(reference));
        Assert.False(model.IsCachedSymbolMappingNonReportingForTesting(reference));
    }

    [Fact]
    public void TryGetAvailableInvocationCandidates_UsesAvailableLocalInitializerTypeForReceiver()
    {
        var code = """
class VehicleEntity {
    func SetStatus(status: string) -> () {
    }
}

class C {
    func Test() {
        let vehicle = VehicleEntity()
        vehicle.SetStatus("operational")
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var invocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString() == "vehicle.SetStatus");
        var receiver = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Last(node => node.Identifier.ValueText == "vehicle");

        instrumentation.BinderReentry.Reset();
        var setupBefore = instrumentation.Setup.CaptureSnapshot();

        Assert.True(model.TryGetAvailableTypeInfo(receiver, out var receiverTypeInfo));
        Assert.Equal("VehicleEntity", receiverTypeInfo.Type?.Name);
        var receiverSetupDelta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            setupBefore);
        Assert.Equal(0, receiverSetupDelta.EnsureSourceDeclarationsDeclaredCalls);
        Assert.True(model.TryGetAvailableInvocationCandidates(invocation, out var methods));

        var setupDelta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            setupBefore);
        var method = Assert.Single(methods);
        Assert.Equal("SetStatus", method.Name);
        Assert.Equal(0, setupDelta.EnsureSourceDeclarationsDeclaredCalls);
        Assert.Equal(0, setupDelta.EnsureSourceDeclarationsCompleteCalls);
        Assert.False(compilation.SourceDeclarationsComplete);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void TryGetAvailableInvocationCandidates_UsesCrossFileAvailableLocalInitializerTypeForReceiver()
    {
        var domainTree = SyntaxTree.ParseText("""
namespace Samples.VehicleCosts

class VehicleStatus {
}

class VehicleEntity {
    func SetStatus(status: VehicleStatus) -> () {
    }
}
""");
        var mainTree = SyntaxTree.ParseText("""
namespace Samples.VehicleCosts

class C {
    func ToStatus() -> VehicleStatus {
        return VehicleStatus()
    }

    func Test() {
        let vehicle = VehicleEntity()
        vehicle.SetStatus(ToStatus())
    }
}
""");

        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation([domainTree, mainTree], options: options);
        var model = compilation.GetSemanticModel(mainTree);
        var root = mainTree.GetRoot();
        var invocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString() == "vehicle.SetStatus");
        var receiver = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Last(node => node.Identifier.ValueText == "vehicle");

        instrumentation.BinderReentry.Reset();
        var setupBefore = instrumentation.Setup.CaptureSnapshot();

        Assert.True(model.TryGetAvailableTypeInfo(receiver, out var receiverTypeInfo));
        Assert.Equal("VehicleEntity", receiverTypeInfo.Type?.Name);
        Assert.True(model.TryGetAvailableInvocationCandidates(invocation, out var methods));

        var setupDelta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            setupBefore);
        var method = Assert.Single(methods);
        Assert.Equal("SetStatus", method.Name);
        Assert.Equal(0, setupDelta.EnsureSourceDeclarationsCompleteCalls);
        Assert.False(compilation.SourceDeclarationsComplete);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void TryGetAvailableInvocationCandidates_UsesFunctionExpressionLocalInitializerTypeForSourceReceiver()
    {
        var domainTree = SyntaxTree.ParseText("""
namespace Samples.VehicleCosts

class VehicleStatus {
}

class VehicleEntity {
    func SetStatus(status: VehicleStatus) -> () {
    }
}

class CreateVehicleRequest {
    func ToStatus() -> VehicleStatus {
        return VehicleStatus()
    }
}
""");
        var mainTree = SyntaxTree.ParseText("""
namespace Samples.VehicleCosts

class RouteBuilder {
    func MapPost(pattern: string, handler: CreateVehicleRequest -> ()) -> () {
    }
}

class C {
    func Test(app: RouteBuilder) {
        app.MapPost("/vehicles", func (request: CreateVehicleRequest) {
            let vehicle = VehicleEntity()
            vehicle.SetStatus(request.ToStatus())
        })
    }
}
""");

        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation([domainTree, mainTree], options: options);
        var model = compilation.GetSemanticModel(mainTree);
        var root = mainTree.GetRoot();
        var invocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString() == "vehicle.SetStatus");
        var receiver = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Last(node => node.Identifier.ValueText == "vehicle");

        instrumentation.BinderReentry.Reset();
        var setupBefore = instrumentation.Setup.CaptureSnapshot();

        Assert.True(model.TryGetAvailableTypeInfo(receiver, out var receiverTypeInfo));
        Assert.Equal("VehicleEntity", receiverTypeInfo.Type?.Name);
        var receiverSetupDelta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            setupBefore);
        Assert.Equal(0, receiverSetupDelta.EnsureSourceDeclarationsDeclaredCalls);
        Assert.True(model.TryGetAvailableInvocationCandidates(invocation, out var methods));

        var setupDelta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            setupBefore);
        var method = Assert.Single(methods);
        Assert.Equal("SetStatus", method.Name);
        Assert.Equal(0, setupDelta.EnsureSourceDeclarationsDeclaredCalls);
        Assert.Equal(0, setupDelta.EnsureSourceDeclarationsCompleteCalls);
        Assert.False(compilation.SourceDeclarationsComplete);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void GetSymbolInfo_ForInvocationWithNamespaceFunctionArgument_DeclaresOnlyNeededFunctionSignature()
    {
        var servicesTree = SyntaxTree.ParseText("""
namespace Samples.VehicleCosts

func GetConnectionString() -> string {
    return "Host=localhost"
}
""");
        var mainTree = SyntaxTree.ParseText("""
namespace Samples.VehicleCosts

class Options {
    func UseConnection(value: string) -> () {
    }

    func UseConnection(value: int) -> () {
    }
}

class C {
    func Test(options: Options) {
        options.UseConnection(GetConnectionString())
    }
}
""");

        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation([servicesTree, mainTree], options: options);
        var model = compilation.GetSemanticModel(mainTree);
        var root = mainTree.GetRoot();
        var memberAccess = root.DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Single(node => node.ToString() == "options.UseConnection");

        instrumentation.BinderReentry.Reset();
        var setupBefore = instrumentation.Setup.CaptureSnapshot();

        var symbolInfo = model.GetSymbolInfo(memberAccess.Name);

        var setupDelta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            setupBefore);
        var method = Assert.IsAssignableFrom<MethodSymbol>(symbolInfo.Symbol);
        Assert.Equal("UseConnection", method.Name);
        var parameter = Assert.Single(method.Parameters);
        Assert.Equal("string", parameter.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal(0, setupDelta.EnsureSourceDeclarationsDeclaredCalls);
        Assert.Equal(0, setupDelta.EnsureSourceDeclarationsCompleteCalls);
        Assert.False(compilation.SourceDeclarationsComplete);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void GetDeclaredSymbol_ForPropagationLocal_UsesAvailableSemanticState()
    {
        var code = """
union class Result<T, E> {
    case Ok(value: T)
    case Error(error: E)
}

class C {
    func Test() -> Result<int, string> {
        let result: Result<int, string> = Result<int, string>.Ok(1)
        var value = result?
        return Result<int, string>.Ok(value)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var declarator = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(static node => node.Identifier.ValueText == "value");
        var propagateExpression = root.DescendantNodes().OfType<PropagateExpressionSyntax>().Single();
        var operand = Assert.IsAssignableFrom<IdentifierNameSyntax>(propagateExpression.Expression);

        Assert.True(model.TryGetAvailableSymbolInfo(operand, out var operandSymbolInfo));
        var resultLocal = Assert.IsAssignableFrom<LocalSymbol>(operandSymbolInfo.Symbol);
        Assert.Equal("Result<int, string>", resultLocal.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));

        Assert.True(model.TryGetAvailableTypeInfo(propagateExpression, out var availableTypeInfo));
        Assert.Equal("int", availableTypeInfo.Type?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));

        Assert.True(model.TryGetAvailableLocalDeclarationSymbol(
            declarator,
            out var availableLocal,
            allowBindingFallback: false));
        Assert.Equal("int", availableLocal?.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.Equal("int", local.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void GetDeclaredSymbol_ForPropagationInvocationLocal_UsesAvailableSemanticState()
    {
        var code = """
union class Result<T, E> {
    case Ok(value: T)
    case Error(error: E)
}

record class Dto(val Priority: string)

class Parser {
    static func ParsePriority(value: string) -> Result<int, string> {
        return Result<int, string>.Ok(1)
    }
}

class C {
    func Test(dto: Dto) -> Result<int, string> {
        let priority = Parser.ParsePriority(dto.Priority)?
        return Result<int, string>.Ok(priority)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var declarator = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(static node => node.Identifier.ValueText == "priority");
        var invocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static node => node.Expression.ToString() == "Parser.ParsePriority");
        var propagateExpression = root.DescendantNodes().OfType<PropagateExpressionSyntax>().Single();

        Assert.True(model.TryGetAvailableTypeInfo(invocation, out var invocationTypeInfo));
        Assert.Equal("Result<int, string>", invocationTypeInfo.Type?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.True(model.TryGetAvailableTypeInfo(propagateExpression, out var availableTypeInfo));
        Assert.Equal("int", availableTypeInfo.Type?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));

        Assert.True(model.TryGetAvailableLocalDeclarationSymbol(
            declarator,
            out var availableLocal,
            allowBindingFallback: false));
        Assert.Equal("int", availableLocal?.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.Equal("int", local.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("Result<T, E>", "Ok(value: T, extra: int)", "Failure(error: E)", "Result<int, string>")]
    [InlineData("Optional<T>", "Some(value: T, extra: int)", "None", "Optional<int>")]
    public void AvailableCarrierPayload_RejectsMultipleSuccessFields(
        string declaration, string success, string failure, string annotation)
    {
        var tree = SyntaxTree.ParseText($$"""
            union class {{declaration}} {
                case {{success}}
                case {{failure}}
            }
            class C {
                func Test(input: {{annotation}}) -> {{annotation}} {
                    let value = input?
                    return input
                }
            }
            """);
        var model = CreateCompilation(tree).GetSemanticModel(tree);
        var propagation = tree.GetRoot().DescendantNodes().OfType<PropagateExpressionSyntax>().Single();
        Assert.True(model.TryGetAvailableTypeInfo(propagation.Expression, out _));
        Assert.False(model.TryGetAvailableTypeInfo(propagation, out _));
    }

    [Fact, Trait("Target", "Shared")]
    public void AvailableCarrierFailure_RejectsMultipleFailureFields()
    {
        var tree = SyntaxTree.ParseText("""
            union class Result<T, E> {
                case Ok(value: T)
                case Failure(error: E, extra: int)
            }
            class C {
                func Test(input: Result<int, string>) -> Result<int, string> {
                    let value = input?
                    return input
                }
            }
            """);
        var model = CreateCompilation(tree).GetSemanticModel(tree);
        var operand = tree.GetRoot().DescendantNodes().OfType<PropagateExpressionSyntax>().Single().Expression;
        Assert.True(model.TryGetAvailableTypeInfo(operand, out _));
        Assert.False(model.TryGetCarrierFailureInfo(operand, out var name, out var payload, out var hasPayload));
        Assert.Empty(name);
        Assert.Null(payload);
        Assert.False(hasPayload);
    }

    [Fact]
    public void TryGetCarrierFailureInfo_ForPropagationAndConditionalAccess_UsesAvailableSemanticState()
    {
        var code = """
union class Result<T, E> {
    case Ok(value: T)
    case Error(error: E)
}

union class FulfillmentError {
    case MissingPlan
}

record class FulfillmentPlan(val Name: string)

class C {
    func Test(planResult: Result<FulfillmentPlan, FulfillmentError>) -> Result<string, FulfillmentError> {
        let plan = planResult?
        let nameResult = planResult?.Name
        return Result<string, FulfillmentError>.Ok(plan.Name)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var propagateExpression = root.DescendantNodes().OfType<PropagateExpressionSyntax>().Single();
        var conditionalAccess = root.DescendantNodes().OfType<ConditionalAccessExpressionSyntax>().Single();

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        Assert.True(model.TryGetCarrierFailureInfo(
            propagateExpression.Expression,
            out var propagateCaseName,
            out var propagatePayloadType,
            out var propagateHasPayload));
        Assert.True(model.TryGetCarrierFailureInfo(
            conditionalAccess.Expression,
            out var conditionalCaseName,
            out var conditionalPayloadType,
            out var conditionalHasPayload));

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.Equal("Error", propagateCaseName);
        Assert.True(propagateHasPayload);
        Assert.Equal("FulfillmentError", propagatePayloadType?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal("Error", conditionalCaseName);
        Assert.True(conditionalHasPayload);
        Assert.Equal("FulfillmentError", conditionalPayloadType?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void GetDiagnostics_AfterInferredAwaitedResultLocalQuery_DoesNotUseSpeculativeMainReturnState()
    {
        var code = """
import System.Threading.Tasks.*

union class Result<T, E> {
    case Ok(value: T)
    case Error(error: E)
}

async func Main() -> Task<Result<(), string>> {
    let result = await Load()
    let value = result?
    return Result<(), string>.Ok(())
}

async func Load() -> Task<Result<int, string>> {
    return .Ok(1)
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var resultDeclarator = root
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(static declarator => declarator.Identifier.ValueText == "result");
        var mainFunction = root
            .DescendantNodes()
            .OfType<FunctionStatementSyntax>()
            .Single(static function => function.Identifier.ValueText == "Main");

        Assert.True(model.TryGetAvailableLocalDeclarationSymbol(resultDeclarator, out var resultLocal));
        Assert.NotNull(resultLocal);
        Assert.Equal("Result<int, string>", resultLocal!.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        var mainMethod = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(mainFunction));
        Assert.Equal(
            "Task<Result<(), string>>",
            mainMethod.ReturnType.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));

        var errors = compilation.GetDiagnostics()
            .Where(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            .Select(static diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")
            .ToArray();

        Assert.Empty(errors);

        var documentErrors = compilation.GetDocumentDiagnostics(tree)
            .Where(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            .Select(static diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")
            .ToArray();

        Assert.Empty(documentErrors);
    }

    [Fact]
    public void GetDiagnostics_AfterNonReportingSymbolAndTypeQueries_ReportsInvalidInvocation()
    {
        var code = """
class C {
    static func Take(value: int) -> int {
        return value
    }

    func Test() {
        let value = C.Take("bad")
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var invocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static node => node.Expression.ToString() == "C.Take");

        _ = model.GetSymbolInfo(invocation);
        _ = model.GetTypeInfo(invocation);

        var errors = compilation.GetDiagnostics()
            .Where(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            .Select(static diagnostic => $"{diagnostic.Id}: {diagnostic.GetMessage()}")
            .ToArray();

        Assert.Contains(errors, static diagnostic => diagnostic.Contains("RAV1503", StringComparison.Ordinal));
        Assert.Contains(errors, static diagnostic => diagnostic.Contains("Cannot convert from 'string' to 'int'", StringComparison.Ordinal));
    }

    [Fact]
    public void GetDeclaredSymbol_ForTryLocal_UsesAvailableSemanticState()
    {
        var code = """
namespace System

union class Result<T, E> {
    case Ok(value: T)
    case Error(error: E)
}

class C {
    func Test(rawJson: string) {
        let parsed: string = rawJson
        let dtoResult = try parsed
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var declarator = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(static node => node.Identifier.ValueText == "dtoResult");
        var parsedDeclarator = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(static node => node.Identifier.ValueText == "parsed");
        var tryExpression = root.DescendantNodes().OfType<TryExpressionSyntax>().Single();
        _ = model.GetDeclaredSymbol(parsedDeclarator);

        Assert.True(model.TryGetAvailableTypeInfo(tryExpression.Expression, out var operandTypeInfo), "operand type should be available");
        Assert.Equal("string", operandTypeInfo.Type?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.True(model.TryGetAvailableTypeInfo(tryExpression, out var availableTypeInfo));
        Assert.Equal("Result<string, Exception>", availableTypeInfo.Type?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));

        Assert.True(model.TryGetAvailableLocalDeclarationSymbol(
            declarator,
            out var availableLocal,
            allowBindingFallback: false));
        Assert.Equal("Result<string, Exception>", availableLocal?.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.Equal("Result<string, Exception>", local.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void TryGetInvocationTargetSymbolInfo_ForMemberInvocationOnAnnotatedLocal_UsesAvailableSemanticState()
    {
        var code = """
import System.Collections.Generic.*

func Test() {
    let order = Order("ORD-1", [OrderLine("SKU-1", 1)])
    let picks: List<PickLine> = List<PickLine>()
    for line in order.Lines {
        picks.Add(PickLine(order.Id, line.Sku, line.Quantity))
    }
}

record class Order(val Id: string, val Lines: OrderLine[])
record class OrderLine(val Sku: string, val Quantity: int)
record class PickLine(val OrderId: string, val Sku: string, val Quantity: int)
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var invocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static node => node.Expression.ToString() == "picks.Add");
        var receiver = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(static node => node.Identifier.ValueText == "picks" && node.Parent is MemberAccessExpressionSyntax);
        Assert.True(model.TryGetAvailableSymbolInfo(receiver, out var receiverInfo));
        var receiverLocal = Assert.IsAssignableFrom<LocalSymbol>(receiverInfo.Symbol);
        Assert.Equal("List<PickLine>", receiverLocal.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        Assert.True(model.TryGetInvocationTargetSymbolInfo(invocation, out var info));
        var method = Assert.IsAssignableFrom<MethodSymbol>(info.Symbol);

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.Equal("Add", method.Name);
        Assert.Equal("PickLine", method.Parameters.Single().Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void TryGetInvocationTargetSymbolInfo_ForImportedStaticFunction_UsesAvailableSemanticState()
    {
        var code = """
import System.Console.*

func Test() {
    WriteLine("hello")
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var invocation = root.DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static node => node.Expression.ToString() == "WriteLine");

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        Assert.True(model.TryGetInvocationTargetSymbolInfo(invocation, out var info));
        var method = Assert.IsAssignableFrom<MethodSymbol>(info.Symbol);

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.Equal("WriteLine", method.Name);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void TryGetAvailableSymbolInfo_ForForTarget_UsesAvailableSemanticState()
    {
        var code = """
func Test() {
    let values = [|"a", "b"|]
    for value in values {
        value
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var target = root.DescendantNodes()
            .OfType<ForStatementSyntax>()
            .Single()
            .Target;
        var targetIdentifier = Assert.IsAssignableFrom<IdentifierNameSyntax>(target);

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        Assert.True(model.TryGetAvailableSymbolInfo(targetIdentifier, out var info));
        var local = Assert.IsAssignableFrom<LocalSymbol>(info.Symbol);

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.Equal("string", local.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void BinderReentryInstrumentation_TracksRepeatedRootBinding()
    {
        var code = """
class C {
    func Test(flag: bool) {
        if flag {
            ()
        }
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var ifStatement = tree.GetRoot().DescendantNodes().OfType<IfStatementSyntax>().First();

        _ = model.GetBoundNode(ifStatement);
        model.RemoveCachedBoundNode(ifStatement);
        _ = model.GetBoundNode(ifStatement);

        var counters = instrumentation.BinderReentry;
        Assert.True(counters.TotalInvocations >= 2);
        Assert.True(counters.TotalRepeatedNodeInvocations >= 1);
        Assert.True(counters.TotalBindExecutions >= 2);
        Assert.True(counters.GetBindExecutionCount(ifStatement) >= 2);
    }

    [Fact]
    public void ExplicitMemberNameLookup_ReusesParentMemberAccessBinding()
    {
        var code = """
class DomainError(Message: string)

class C {
    func Test(items: ItemExtensions) {
        let first = items.FirstOrError(() => DomainError("Wow"))
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var memberAccess = tree.GetRoot().DescendantNodes().OfType<MemberAccessExpressionSyntax>().Single();
        var memberName = (IdentifierNameSyntax)memberAccess.Name;

        var first = model.GetBoundNode(memberName);
        var second = model.GetBoundNode(memberName);

        Assert.Same(first, second);
        Assert.Equal(0, instrumentation.BinderReentry.GetBindExecutionCount(memberName));
        Assert.True(instrumentation.BinderReentry.GetBindExecutionCount(memberAccess) >= 1);
    }

    [Fact]
    public void TryGetCachedSymbolInfo_ReusesCachedInvocationSymbolWithoutBinding()
    {
        var code = """
class C {
    func Test() {
        Print()
    }

    func Print() {
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();
        var identifier = (IdentifierNameSyntax)invocation.Expression;

        var warmed = model.GetSymbolInfo(invocation);
        Assert.IsAssignableFrom<MethodSymbol>(warmed.Symbol);

        instrumentation.BinderReentry.Reset();

        Assert.True(model.TryGetCachedSymbolInfo(identifier, out var cached));
        Assert.IsAssignableFrom<MethodSymbol>(cached.Symbol);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void TryGetAvailableSymbolInfo_DoesNotBindColdInvocation()
    {
        var code = """
class C {
    func Test() {
        Print()
    }

    func Print() {
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();
        var identifier = (IdentifierNameSyntax)invocation.Expression;

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        Assert.False(model.TryGetAvailableSymbolInfo(identifier, out _));

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.SymbolInfoBinderFallbacks);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void TryGetAvailableSymbolInfo_ResolvesFunctionExpressionParameterReferenceFromCompilerState()
    {
        var code = """
func Apply(value: int, transform: int -> int) -> int {
    transform(value)
}

func Main() -> int {
    Apply(1, value => value + 1)
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var valueReference = tree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Last(static identifier => identifier.Identifier.ValueText == "value");

        compilation.EnsureSourceDeclarationsComplete();
        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        Assert.True(model.TryGetAvailableSymbolInfo(valueReference, out var info));

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        var parameter = Assert.IsAssignableFrom<ParameterSymbol>(info.Symbol);
        Assert.Equal("value", parameter.Name);
        Assert.Equal("int", parameter.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.SymbolInfoBinderFallbacks);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void TryGetAvailableSymbolInfo_DoesNotReturnUnsubstitutedGenericFunctionExpressionParameterReference()
    {
        var code = """
import System.Linq.*

func Main() {
    let values = [1, 2, 3]
    let projected = values.Select(value => value + 1)
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var valueReference = tree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Last(static identifier => identifier.Identifier.ValueText == "value");

        if (model.TryGetAvailableSymbolInfo(valueReference, out var info) &&
            info.Symbol is ParameterSymbol parameter)
        {
            Assert.DoesNotContain("TSource", parameter.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        }
    }

    [Fact]
    public void GetSymbolInfo_UsesAvailableFunctionExpressionParameterReferenceAfterDeclarationWarmup()
    {
        var code = """
import System.*
import System.Linq.*
import System.Collections.Generic.*

class FuelConsumptionRecord(var DistanceDrivenKm: double)

class C {
    func Run(samples: IEnumerable<FuelConsumptionRecord>) -> double {
        samples.Sum(entry => entry.DistanceDrivenKm)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var valueReference = tree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Last(static identifier => identifier.Identifier.ValueText == "entry");

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        var info = model.GetSymbolInfo(valueReference);

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        var parameter = Assert.IsAssignableFrom<ParameterSymbol>(info.Symbol);
        Assert.Equal("entry", parameter.Name);
        Assert.Equal("FuelConsumptionRecord", parameter.Type.Name);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.SymbolInfoBinderFallbacks);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact, Trait("Target", "Shared")]
    public void GetSymbolInfo_RecordsOneHitForAWarmDeclaration()
    {
        var tree = SyntaxTree.ParseText("class C { func Test() { let scope: string = \"\" } }");
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, performanceInstrumentation: instrumentation);
        var model = CreateCompilation(tree, options: options).GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(declarator).Symbol);

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();
        var result = model.GetSymbolInfo(declarator);
        var delta = SemanticQueryInstrumentation.Subtract(instrumentation.SemanticQuery.CaptureSnapshot(), before);

        Assert.Same(local, result.Symbol);
        Assert.Equal(1, delta.SymbolInfoCacheHits);
        Assert.Equal(0, delta.SymbolInfoBoundCacheHits);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void TryGetAvailableSymbolInfo_CachesLocalDeclarationSymbolInfo()
    {
        var code = """
class C {
    func Test() {
        let scope: string = ""
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(static declarator => declarator.Identifier.ValueText == "scope");

        Assert.True(model.TryGetAvailableSymbolInfo(declarator, out var first));
        Assert.IsAssignableFrom<LocalSymbol>(first.Symbol);

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        Assert.True(model.TryGetAvailableSymbolInfo(declarator, out var second));

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.IsAssignableFrom<LocalSymbol>(second.Symbol);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(1, delta.SymbolInfoCacheHits);
        Assert.Equal(0, delta.SymbolInfoBinderFallbacks);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void TryGetAvailableLocalDeclarationSymbol_WithoutBindingFallback_DoesNotCompleteSourceDeclarationsOrBind()
    {
        var code = """
let first = 1
let target = 42
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(static declarator => declarator.Identifier.ValueText == "target");

        var setupBefore = instrumentation.Setup.CaptureSnapshot();
        instrumentation.BinderReentry.Reset();

        Assert.True(model.TryGetAvailableLocalDeclarationSymbol(
            declarator,
            out var local,
            allowBindingFallback: false));

        var setupDelta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            setupBefore);
        local = Assert.IsAssignableFrom<LocalSymbol>(local);
        Assert.Equal("int", local.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal(1, setupDelta.EnsureDeclarationsCalls);
        Assert.Equal(0, setupDelta.EnsureSourceDeclarationsDeclaredCalls);
        Assert.Equal(0, setupDelta.EnsureSourceDeclarationsCompleteCalls);
        Assert.False(compilation.SourceDeclarationsDeclared);
        Assert.False(compilation.SourceDeclarationsComplete);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void GetDeclaredSymbol_CachesLocalDeclarationSymbolInfo()
    {
        var code = """
class C {
    func CreateScope() -> string => ""

    func Test() {
        let scope = CreateScope()
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(static declarator => declarator.Identifier.ValueText == "scope");

        Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        Assert.True(model.TryGetAvailableSymbolInfo(declarator, out var cached));

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.IsAssignableFrom<LocalSymbol>(cached.Symbol);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(1, delta.SymbolInfoCacheHits);
        Assert.Equal(0, delta.SymbolInfoBinderFallbacks);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void TryGetAvailableTypeInfo_DoesNotBindColdInvocation()
    {
        var code = """
class C {
    func Test() {
        Print()
    }

    func Print() {
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        Assert.False(model.TryGetAvailableTypeInfo(invocation, out _));

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.TypeInfoBoundFallbacks);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Fact]
    public void GetDeclaredSymbol_InfersExplicitGenericMetadataInvocationFromAvailableInitializer()
    {
        var code = """
import System.Text.Json.*

func Main() -> () {
    let str = "{}"
    let options = JsonSerializerOptions()
    let obj = JsonSerializer.Deserialize<Foo>(str, options)
}

record Foo(Name: string)
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.ConsoleApplication,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(static declarator => declarator.Identifier.ValueText == "obj");

        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));

        Assert.Equal("Foo?", local.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GetDeclaredSymbol_InfersChainedJsonSerializerGenericInvocationInitializers(bool topLevel)
    {
        var body = """
import System.Text.Json.*

let foo = Foo("Marina")
let options = JsonSerializerOptions()
let str = JsonSerializer.Serialize(foo, options)
let obj = JsonSerializer.Deserialize<Foo>(str, options)

record Foo(Name: string)
""";
        var code = topLevel
            ? body
            : body.Replace(
                """
let foo = Foo("Marina")
let options = JsonSerializerOptions()
let str = JsonSerializer.Serialize(foo, options)
let obj = JsonSerializer.Deserialize<Foo>(str, options)
""",
                """
func Main() -> () {
    let foo = Foo("Marina")
    let options = JsonSerializerOptions()
    let str = JsonSerializer.Serialize(foo, options)
    let obj = JsonSerializer.Deserialize<Foo>(str, options)
}
""");

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.ConsoleApplication,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var declarators = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .ToArray();

        var str = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(
            declarators.Single(static declarator => declarator.Identifier.ValueText == "str")));
        var obj = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(
            declarators.Single(static declarator => declarator.Identifier.ValueText == "obj")));

        Assert.Equal("string", str.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal("Foo?", obj.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Fact]
    public void GetSymbolInfo_TopLevelGenericInvocation_SeesPrecedingInvocationLocalBeforeDiagnostics()
    {
        var code = """
import System.Text.Json.*

let foo = Foo("Marina")
let options = JsonSerializerOptions()
let str = JsonSerializer.Serialize(foo, options)
let obj = JsonSerializer.Deserialize<Foo>(str, options)

record Foo(Name: string)
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.ConsoleApplication,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var deserializeInvocation = root
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static invocation => invocation.Expression.ToString() == "JsonSerializer.Deserialize<Foo>");
        var strArgument = deserializeInvocation.ArgumentList.Arguments[0].Expression
            .DescendantNodesAndSelf()
            .OfType<IdentifierNameSyntax>()
            .Single(static identifier => identifier.Identifier.ValueText == "str");

        var invocationMethod = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(deserializeInvocation).Symbol);
        var strLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(strArgument).Symbol);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Equal("Deserialize", invocationMethod.Name);
        Assert.Equal("string", strLocal.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Id == CompilerDiagnostics.NoOverloadForMethod.Id);
        Assert.Empty(diagnostics.Where(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error));
    }

    [Fact]
    public void TryGetInvocationTargetSymbolInfo_UsesWithExpressionLocalTypeForMetadataOverloadScoring()
    {
        var code = """
import System.Text.Json.*

func Main() -> () {
    let foo = Foo("Marina")
    let options = JsonSerializerOptions {
        WriteIndented = true
    }
    let str = JsonSerializer.Serialize(foo, options)
    let obj = JsonSerializer.Deserialize<Foo>(str, options)
}

record Foo(Name: string)
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.ConsoleApplication,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static invocation => invocation.Expression.ToString() == "JsonSerializer.Deserialize<Foo>");
        var serializeInvocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static invocation => invocation.Expression.ToString() == "JsonSerializer.Serialize");
        var serializeArguments = serializeInvocation.ArgumentList.Arguments;
        var arguments = invocation.ArgumentList.Arguments;

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        model.TryGetAvailableTypeInfo(serializeArguments[0].Expression, out var fooArgumentTypeInfo).ShouldBeTrue();
        model.TryGetAvailableTypeInfo(serializeArguments[1].Expression, out var serializeOptionsArgumentTypeInfo).ShouldBeTrue();
        fooArgumentTypeInfo.Type!.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("Foo");
        serializeOptionsArgumentTypeInfo.Type!.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("JsonSerializerOptions");
        model.TryGetInvocationTargetSymbolInfo(serializeInvocation, out var serializeInvocationInfo).ShouldBeTrue();
        var serializeMethod = Assert.IsAssignableFrom<MethodSymbol>(serializeInvocationInfo.Symbol);
        serializeMethod.ReturnType.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("string");
        model.TryGetAvailableTypeInfo(serializeInvocation, out var serializeTypeInfo).ShouldBeTrue();
        serializeTypeInfo.Type!.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("string");
        model.TryGetAvailableTypeInfo(arguments[0].Expression, out var strArgumentTypeInfo).ShouldBeTrue();
        model.TryGetAvailableTypeInfo(arguments[1].Expression, out var optionsArgumentTypeInfo).ShouldBeTrue();
        strArgumentTypeInfo.Type!.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("string");
        optionsArgumentTypeInfo.Type!.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("JsonSerializerOptions");

        var resolved = model.TryGetInvocationTargetSymbolInfo(invocation, out var info);
        var delta = SemanticQueryInstrumentation.Subtract(
            instrumentation.SemanticQuery.CaptureSnapshot(),
            before);

        resolved.ShouldBeTrue();
        var method = Assert.IsAssignableFrom<MethodSymbol>(info.Symbol);
        method.Name.ShouldBe("Deserialize");
        method.Parameters[0].Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("string");
        method.ReturnType.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("Foo?");
        instrumentation.BinderReentry.TotalBindExecutions.ShouldBe(0);
        delta.BoundNodeBindFallbacks.ShouldBe(0);
        // Reusing an available contextual answer is valid; this path must not bind.
    }

    [Fact]
    public void GetDiagnostics_MetadataInterfaceClosureDuringJsonOverloadResolution_DoesNotThrow()
    {
        var code = """
import System.*
import System.Console.*
import System.Text.Json.*
import System.Text.Json.Serialization.*

let foo = Foo(
    Name: "Foo",
    Status: .OnMaintenance(.UtcNow, "Test"),
    Item: .Some("Foo"),
    Test: true
)

let options = JsonSerializerOptions {
    WriteIndented = true,
    PropertyNamingPolicy = .CamelCase
}

let str = JsonSerializer.Serialize(foo, options)
WriteLine(str)

let obj = JsonSerializer.Deserialize<Foo>(str, options)
WriteLine(obj)

match foo.Test {
    int i => WriteLine(i)
    bool b => WriteLine(b)
}

record Foo(
    val Name: string,
    val Status: Status
    val Item: Optional<string>
    val Test: int | bool
)

[RavenTaggedUnionJsonConverter("kind")]
union Status {
    case Active(Date: DateTimeOffset)
    case OnMaintenance(Date: DateTimeOffset, Reason: string)
    case Inactive(Date: DateTimeOffset, Reason: string)
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(
            tree,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var exception = Record.Exception(() => compilation.GetDiagnostics());

        Assert.Null(exception);
    }

    [Fact]
    public void GetSymbolInfo_TopLevelInvocationArgument_ResolvesPrecedingInvocationInitializedLocalCold()
    {
        var code = """
class Options {
}

record Foo(val Name: string)

func Test(foo: Foo, options: Options) -> string {
    "ok"
}

let foo = Foo("Foo")
let options = Options()
let str = Test(foo, options)
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var invocation = root
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static candidate => candidate.Expression.ToString() == "Test");
        var fooArgument = invocation.ArgumentList.Arguments[0].Expression
            .DescendantNodesAndSelf()
            .OfType<IdentifierNameSyntax>()
            .Single(static identifier => identifier.Identifier.ValueText == "foo");
        var fooDeclarator = root
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .First(static declarator => declarator.Identifier.ValueText == "foo");

        Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(fooDeclarator));
        var symbol = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(fooArgument).Symbol);

        Assert.Equal("foo", symbol.Name);
        Assert.Equal("Foo", symbol.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Fact]
    public void GetDeclaredSymbol_TopLevelLocal_InLibraryOutputStillBindsForSemanticQueries()
    {
        var code = """
let foo = 1
let bar = foo
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(
            tree,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var fooDeclarator = root
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .First(static declarator => declarator.Identifier.ValueText == "foo");
        var fooReference = root
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(static identifier => identifier.Identifier.ValueText == "foo");

        var declared = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(fooDeclarator));
        var referenced = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(fooReference).Symbol);

        Assert.Same(declared, referenced);
    }

    [Fact]
    public void GetDiagnostics_InvalidInvocationAfterSemanticQuery_StillReportsNoOverload()
    {
        var code = """
func Main() -> () {
    Print()
}

func Print(value: string) -> () {
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static invocation => invocation.Expression.ToString() == "Print");

        _ = model.GetSymbolInfo(invocation);

        var diagnostics = compilation.GetDiagnostics();
        var diagnostic = Assert.Single(diagnostics.Where(static diagnostic =>
            diagnostic.Id == CompilerDiagnostics.NoOverloadForMethod.Id));

        Assert.Contains("Print", diagnostic.GetMessage(), StringComparison.Ordinal);
    }

    [Fact]
    public void GetDiagnostics_InvalidTopLevelGenericInvocationAfterSemanticQuery_StillReportsNoOverload()
    {
        var code = """
import System.Text.Json.*

let foo = Foo("Marina")
let options = JsonSerializerOptions()
let str = JsonSerializer.Serialize(foo, options)
let obj = JsonSerializer.Deserialize<Foo>(options, str)

record Foo(Name: string)
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static invocation => invocation.Expression.ToString() == "JsonSerializer.Deserialize<Foo>");

        _ = model.GetSymbolInfo(invocation);

        var diagnostics = compilation.GetDiagnostics();
        var diagnostic = Assert.Single(diagnostics.Where(static diagnostic =>
            diagnostic.Id == CompilerDiagnostics.NoOverloadForMethod.Id));

        Assert.Contains("Deserialize", diagnostic.GetMessage(), StringComparison.Ordinal);
    }

    [Fact]
    public void GetDeclaredSymbol_InfersInvocationChainInitializerWithoutBindingWholeBody()
    {
        var code = """
func Normalize(kind: string) -> string {
    let normalized = kind.Trim().ToLowerInvariant()
    return normalized
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var declarator = root
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(static declarator => declarator.Identifier.ValueText == "normalized");
        var returnStatement = root.DescendantNodes().OfType<ReturnStatementSyntax>().Single();

        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));

        Assert.Equal("string", local.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Null(model.TryGetCachedBoundNode(returnStatement));
    }

    [Fact]
    public void TryGetAvailableInvocationCandidates_ResolvesColdFunctionWithoutBinding()
    {
        var code = """
func Foo() -> () {
}

func Foo(value: int) -> () {
}

func Main() -> () {
    Foo()
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        instrumentation.BinderReentry.Reset();
        var setupBefore = instrumentation.Setup.CaptureSnapshot();

        Assert.True(model.TryGetAvailableInvocationCandidates(invocation, out var methods));
        var setupDelta = CompilerSetupInstrumentation.Subtract(
            instrumentation.Setup.CaptureSnapshot(),
            setupBefore);
        Assert.Equal(2, methods.Length);
        Assert.All(methods, method => Assert.Equal("Foo", method.Name));
        Assert.Equal(0, setupDelta.EnsureSourceDeclarationsCompleteCalls);
        Assert.False(compilation.SourceDeclarationsComplete);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void TryGetAvailableInvocationCandidates_DoesNotResolveLocalFunctionFromUnrelatedBody()
    {
        var code = """
func Outer() -> () {
    func Hidden() -> () {
    }
}

func Main() -> () {
    Hidden()
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        instrumentation.BinderReentry.Reset();

        Assert.False(model.TryGetAvailableInvocationCandidates(invocation, out var methods));
        Assert.True(methods.IsDefaultOrEmpty);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void TryGetAvailableExtensionInvocationCandidates_DoesNotNameScanColdImports()
    {
        var code = """
import System.Linq.*

class C {
    func Test() {
        let projection = missing.Where(value => true)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        Assert.False(model.TryGetAvailableExtensionInvocationCandidates(invocation, out var methods));
        Assert.True(methods.IsDefaultOrEmpty);

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.SymbolInfoBinderFallbacks);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void AvailableConstructor_DoesNotAddConstructorToAnInterface(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            interface Foo {}
            func Test() -> unit { let result = Foo() }
            """);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<InterfaceDeclarationSyntax>().Single();
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        Assert.Empty(type.InstanceConstructors);

        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        Assert.False(model.TryGetAvailableInvocationCandidates(call, out var methods));
        Assert.True(methods.IsDefaultOrEmpty);
        Assert.Empty(type.InstanceConstructors);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == CompilerDiagnostics.CannotInstantiateAbstractType.Id);
        Assert.Empty(type.InstanceConstructors);
    }

    [Fact]
    public void TryGetAvailableInvocationCandidates_ResolvesColdStandardUnionConstructorsWithoutBinding()
    {
        var code = """
func Main() -> () {
    let x = Foo()
}

union Foo(int | string)
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        instrumentation.BinderReentry.Reset();

        Assert.True(model.TryGetAvailableInvocationCandidates(invocation, out var methods));
        Assert.Equal(2, methods.Length);
        Assert.All(methods, method => Assert.Equal(MethodKind.Constructor, method.MethodKind));
        Assert.Contains(methods, method => method.Parameters.Single().Type.SpecialType == SpecialType.System_Int32);
        Assert.Contains(methods, method => method.Parameters.Single().Type.SpecialType == SpecialType.System_String);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void TryGetAvailableInvocationCandidates_ResolvesColdGenericUnionConstructorsOnConstructedTypeWithoutBinding()
    {
        var code = """
func Main() -> () {
    let x = Either<int, string>()
}

union Either<T1, T2>(T1 | T2)
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        instrumentation.BinderReentry.Reset();

        Assert.True(model.TryGetAvailableInvocationCandidates(invocation, out var methods));
        Assert.Equal(2, methods.Length);
        Assert.All(methods, method =>
        {
            Assert.Equal(MethodKind.Constructor, method.MethodKind);
            Assert.Equal("Either<int, string>", method.ContainingType?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        });
        Assert.Contains(methods, method => method.Parameters.Single().Type.SpecialType == SpecialType.System_Int32);
        Assert.Contains(methods, method => method.Parameters.Single().Type.SpecialType == SpecialType.System_String);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void TryGetAvailableTypeInfo_ReusesCachedMemberAccessTypeWithoutBinding()
    {
        var code = """
class Item {
    val DistanceDrivenKm: decimal = 0m
}

class C {
    func Test(entry: Item) {
        let distance = entry.DistanceDrivenKm
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var memberAccess = tree.GetRoot()
            .DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Single(static memberAccess => memberAccess.Name.Identifier.ValueText == "DistanceDrivenKm");

        var warmed = model.GetTypeInfo(memberAccess);
        Assert.NotNull(warmed.Type);

        instrumentation.BinderReentry.Reset();

        Assert.True(model.TryGetAvailableTypeInfo(memberAccess, out var cached));
        Assert.NotNull(cached.Type);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void TryGetCachedSymbolInfo_ReusesCachedMemberAccessSymbolWithoutBinding()
    {
        var code = """
class Counter {
    private var count: int = 0

    func Test() {
        let current = self.count
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var memberAccess = tree.GetRoot()
            .DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Single(static memberAccess => memberAccess.Name.Identifier.ValueText == "count");
        var memberName = (IdentifierNameSyntax)memberAccess.Name;

        var warmed = model.GetSymbolInfo(memberName);
        Assert.IsAssignableFrom<PropertySymbol>(warmed.Symbol);

        instrumentation.BinderReentry.Reset();

        Assert.True(model.TryGetCachedSymbolInfo(memberName, out var cached));
        Assert.IsAssignableFrom<PropertySymbol>(cached.Symbol);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
    }

    [Fact]
    public void GetSymbolInfo_MetadataInvocationWithInterpolatedString_ChoosesStringOverloadWithoutBindingBody()
    {
        var code = """
import System.*

func Main() -> unit {
    let value = 42
    Console.WriteLine("value: ${value.ToString()}")
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.ConsoleApplication,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(static invocation => invocation.Expression.ToString() == "Console.WriteLine");

        instrumentation.BinderReentry.Reset();
        var before = instrumentation.SemanticQuery.CaptureSnapshot();

        var symbolInfo = model.GetSymbolInfo(invocation);

        var after = instrumentation.SemanticQuery.CaptureSnapshot();
        var delta = SemanticQueryInstrumentation.Subtract(after, before);
        var method = Assert.IsAssignableFrom<MethodSymbol>(symbolInfo.Symbol);
        Assert.Equal("WriteLine", method.Name);
        var parameter = Assert.Single(method.Parameters);
        Assert.Equal(SpecialType.System_String, parameter.Type.GetNonNullableType().SpecialType);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, delta.BoundNodeBindFallbacks);
        Assert.Equal(0, delta.SymbolInfoBinderFallbacks);
    }

    [Fact]
    public void BinderReentryInstrumentation_Reset_ClearsRecordedCounts()
    {
        var code = """
class C {
    func Test(flag: bool) {
        if flag {
            ()
        }
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var instrumentation = new PerformanceInstrumentation();
        var options = new CompilationOptions(
            OutputKind.DynamicallyLinkedLibrary,
            performanceInstrumentation: instrumentation);
        var compilation = CreateCompilation(tree, options: options);
        var model = compilation.GetSemanticModel(tree);
        var ifStatement = tree.GetRoot().DescendantNodes().OfType<IfStatementSyntax>().First();

        _ = model.GetBoundNode(ifStatement);
        Assert.True(instrumentation.BinderReentry.TotalInvocations > 0);

        instrumentation.BinderReentry.Reset();

        Assert.Equal(0, instrumentation.BinderReentry.TotalInvocations);
        Assert.Equal(0, instrumentation.BinderReentry.TotalCacheHits);
        Assert.Equal(0, instrumentation.BinderReentry.TotalBindExecutions);
        Assert.Equal(0, instrumentation.BinderReentry.GetBindExecutionCount(ifStatement));
    }

    [Fact]
    public void ConstructedMethodSymbol_CachesSubstitutedSignatureTypes()
    {
        var code = """
class Box<T> {
}

class C {
    func Echo<T>(value: Box<T>) -> Box<T> => value

    func Test(value: Box<int>) {
        Echo<int>(value)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(invocation).Symbol);
        var parameter = Assert.Single(method.Parameters);

        Assert.Same(parameter.Type, parameter.Type);
        Assert.Same(method.ReturnType, method.ReturnType);
    }

    [Fact]
    public void SubstitutedMethodSymbol_CachesSubstitutedSignatureTypes()
    {
        var code = """
class Box<T> {
    func Echo(value: Box<T>) -> Box<T> => value
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot()
            .DescendantNodes()
            .OfType<ClassDeclarationSyntax>()
            .Single();
        var box = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        var constructedBox = box.Construct(compilation.GetSpecialType(SpecialType.System_Int32));
        var method = Assert.IsAssignableFrom<MethodSymbol>(
            Assert.Single(constructedBox.GetMembers("Echo")));
        var parameter = Assert.Single(method.Parameters);

        Assert.Same(parameter.Type, parameter.Type);
        Assert.Same(method.ReturnType, method.ReturnType);
    }

    [Fact]
    public void MacroInstrumentation_Reset_ClearsRecordedCounts()
    {
        var instrumentation = new PerformanceInstrumentation();
        var macros = instrumentation.Macros;
        typeof(MacroInstrumentation).GetMethod("RecordAttachedExpansionInvocation", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(macros, []);
        typeof(MacroInstrumentation).GetMethod("RecordFreestandingExpansionInvocation", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(macros, []);
        typeof(MacroInstrumentation).GetMethod("RecordShadowOutputCacheHit", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(macros, []);
        typeof(MacroInstrumentation).GetMethod("RecordShadowOutputCacheMiss", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(macros, []);
        typeof(MacroInstrumentation).GetMethod("RecordConsumerRefreshRun", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(macros, [2]);
        typeof(MacroInstrumentation).GetMethod("RecordLocalPartitionCompilation", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(macros, []);
        typeof(MacroInstrumentation).GetMethod("RecordLocalPartitionReuse", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(macros, []);

        instrumentation.Macros.Reset();

        Assert.Equal(0, instrumentation.Macros.AttachedExpansionInvocations);
        Assert.Equal(0, instrumentation.Macros.FreestandingExpansionInvocations);
        Assert.Equal(0, instrumentation.Macros.ShadowOutputCacheHits);
        Assert.Equal(0, instrumentation.Macros.ShadowOutputCacheMisses);
        Assert.Equal(0, instrumentation.Macros.ConsumerRefreshRuns);
        Assert.Equal(0, instrumentation.Macros.ConsumerRefreshProjectUpdates);
        Assert.Equal(0, instrumentation.Macros.LocalPartitionCompilations);
        Assert.Equal(0, instrumentation.Macros.LocalPartitionReuses);
    }

    [Fact]
    public void CompilerSetupInstrumentation_Reset_ClearsRecordedCounts()
    {
        var instrumentation = new PerformanceInstrumentation();
        var setup = instrumentation.Setup;
        typeof(CompilerSetupInstrumentation).GetMethod("RecordEnsureSemanticModelsCreatedCall", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(setup, []);
        typeof(CompilerSetupInstrumentation).GetMethod("RecordSemanticModelCreated", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(setup, []);
        typeof(CompilerSetupInstrumentation).GetMethod("RecordEnsureSourceDeclarationsDeclaredCall", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(setup, []);
        typeof(CompilerSetupInstrumentation).GetMethod("RecordEnsureSourceDeclarationsCompleteCall", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(setup, []);
        typeof(CompilerSetupInstrumentation).GetMethod("RecordEnsureDeclarationsCall", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(setup, []);
        typeof(CompilerSetupInstrumentation).GetMethod("RecordDeclarationPass", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(setup, []);
        typeof(CompilerSetupInstrumentation).GetMethod("RecordEnsureRootBinderCreatedCall", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(setup, []);
        typeof(CompilerSetupInstrumentation).GetMethod("RecordRootBinderCreated", BindingFlags.Instance | BindingFlags.NonPublic)!.Invoke(setup, []);

        instrumentation.Setup.Reset();

        Assert.Equal(0, instrumentation.Setup.EnsureSemanticModelsCreatedCalls);
        Assert.Equal(0, instrumentation.Setup.SemanticModelsCreated);
        Assert.Equal(0, instrumentation.Setup.EnsureSourceDeclarationsDeclaredCalls);
        Assert.Equal(0, instrumentation.Setup.EnsureSourceDeclarationsCompleteCalls);
        Assert.Equal(0, instrumentation.Setup.EnsureDeclarationsCalls);
        Assert.Equal(0, instrumentation.Setup.DeclarationPasses);
        Assert.Equal(0, instrumentation.Setup.EnsureRootBinderCreatedCalls);
        Assert.Equal(0, instrumentation.Setup.RootBinderCreations);
    }
}
