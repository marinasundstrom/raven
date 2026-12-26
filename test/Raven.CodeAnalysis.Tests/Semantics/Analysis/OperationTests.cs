using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Shouldly;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class OperationTests : CompilationTestBase
{
    [Fact]
    public void FactoryOperationsDispatchBothVisitorFormsThroughTheContract()
    {
        var (compilation, tree) = CreateCompilation("let value = 42");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var operation = Assert.IsAssignableFrom<LiteralOperation>(model.GetOperation(syntax));

        var walker = new LiteralWalker();
        walker.Visit(operation);
        Assert.Same(operation, walker.Seen);
        Assert.Equal(42, new LiteralValueVisitor().Visit(operation));
    }

    private sealed class LiteralWalker : OperationWalker
    {
        public LiteralOperation? Seen { get; private set; }

        public override void VisitLiteral(LiteralOperation operation) => Seen = operation;
    }

    private sealed class LiteralValueVisitor : OperationVisitor<object?>
    {
        public override object? VisitLiteral(LiteralOperation operation) => operation.Value;
    }

    [Fact]
    public void TypedChildrenOfConditionalCallHaveParentsBeforeTraversal()
    {
        var (compilation, tree) = CreateCompilation("func Slice(text: string?) => text?.Substring(startIndex: 1)");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<ConditionalAccessExpressionSyntax>().Single();
        var access = Assert.IsAssignableFrom<ConditionalAccessOperation>(model.GetOperation(syntax));
        Assert.Same(access, access.Receiver!.Parent);
        var call = Assert.IsAssignableFrom<InvocationOperation>(access.WhenNotNull);
        Assert.Same(access, call.Parent);
        Assert.Same(call, call.Instance!.Parent);
        var argument = Assert.IsAssignableFrom<ArgumentOperation>(Assert.Single(call.Arguments));
        Assert.Same(call, argument.Parent);
        Assert.True(argument.IsNamed);
        Assert.Equal("startIndex", argument.Name);
        Assert.Same(argument, argument.Value!.Parent);
        Assert.Same(call.Instance, call.ChildOperations[0]);
        Assert.Same(argument, call.ChildOperations[1]);
    }

    [Fact]
    public void AwaitProjectionHandlesEnclosingSyntaxAndParentsTheMappedOperand()
    {
        var (compilation, tree) = CreateCompilation("""
            import System.Threading.Tasks.*
            class C {
                static async func Read(gate: Task<int>) -> Task<int> => await gate
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var syntax = root.DescendantNodes().OfType<PrefixOperatorExpressionSyntax>().Single();
        var bound = Assert.IsType<BoundAwaitExpression>(model.GetBoundNode(syntax));
        var projected = Assert.IsAssignableFrom<AwaitOperation>(OperationFactory.Create(model, root, bound));
        Assert.Empty(projected.ChildOperations);
        var mapped = Assert.IsAssignableFrom<AwaitOperation>(model.GetOperation(syntax));
        Assert.Same(mapped, mapped.Operation!.Parent);
        Assert.Same(mapped.Operation, Assert.Single(mapped.ChildOperations));
        Assert.Same(bound.GetAwaiterMethod, mapped.GetAwaiterMethod);
        Assert.Same(bound.GetResultMethod, mapped.GetResultMethod);
        Assert.Same(bound.IsCompletedProperty, mapped.IsCompletedProperty);
    }

    [Fact]
    public void GetOperation_ValidatesTreeAndCancellationBeforeReturningCachedNodes()
    {
        const string source = "let value = 42";
        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var literal = tree.GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var operation = model.GetOperation(literal);
        Assert.NotNull(operation);
        Assert.Same(operation, model.GetOperation(literal));

        var foreign = SyntaxTree.ParseText(source).GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        Assert.Throws<ArgumentException>(() => model.GetOperation(foreign));
        Assert.ThrowsAny<OperationCanceledException>(() => model.GetOperation(literal, new System.Threading.CancellationToken(true)));
        Assert.Same(operation, model.GetOperation(literal));
    }

    [Fact]
    public void ArrayCreationParentsTheLengthBeforeTraversal()
    {
        var (compilation, tree) = CreateCompilation("let values = int[](3)");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var operation = Assert.IsAssignableFrom<ArrayCreationOperation>(model.GetOperation(syntax));
        Assert.Same(operation, operation.Length.Parent);
        Assert.Same(operation.Length, Assert.Single(operation.ChildOperations));
    }

    [Fact]
    public void ArrayCreationWithEmptyInvocationPreservesKindWithoutIndexingArguments()
    {
        var (compilation, tree) = CreateCompilation("let values = Make()");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var element = compilation.GetSpecialType(SpecialType.System_Int32);
        var array = Assert.IsAssignableFrom<ArrayTypeSymbol>(compilation.CreateArrayTypeSymbol(element));
        var creation = new BoundArrayCreationExpression(array, new BoundDefaultValueExpression(element));
        var operation = Assert.IsAssignableFrom<Operation>(OperationFactory.Create(model, syntax, creation));
        Assert.Equal(OperationKind.ArrayCreation, operation.Kind);
        Assert.Same(array, operation.Type);
        Assert.All(operation.ChildOperations, child => Assert.Same(operation, child.Parent));
        Assert.False(operation is ArrayCreationOperation);
    }

    [Fact]
    public void FactoryLeafProjectionsPreserveTypesAndSyntax()
    {
        var (compilation, tree) = CreateCompilation("let value = 42");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var type = compilation.GetSpecialType(SpecialType.System_Int32);
        Check<TypeOperation>(new BoundTypeExpression(type), OperationKind.TypeExpression);
        Check<NamespaceOperation>(new BoundNamespaceExpression(compilation.GlobalNamespace), OperationKind.NamespaceExpression);
        Check<InvalidOperation>(new BoundErrorExpression(type), OperationKind.Invalid);

        void Check<T>(BoundExpression bound, OperationKind kind) where T : Operation
        {
            var operation = Assert.IsAssignableFrom<T>(OperationFactory.Create(model, syntax, bound));
            Assert.Equal(kind, operation.Kind);
            Assert.Same(syntax, operation.Syntax);
            Assert.Same(bound.Type, operation.Type);
            Assert.Empty(operation.ChildOperations);
        }
    }

    [Fact]
    public void CollectionProjectionWithoutFiltersOmitsConditionSlots()
    {
        var (compilation, tree) = CreateCompilation("""
            let numbers = [1, 2]
            let list = [for n in numbers => n]
            let map = [for n in numbers => n: n]
            """);
        var model = compilation.GetSemanticModel(tree);
        var collections = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().ToArray();
        var list = Assert.IsAssignableFrom<CollectionOperation>(model.GetOperation(collections[1]));
        var projection = Assert.IsAssignableFrom<CollectionComprehensionOperation>(Assert.Single(list.ChildOperations));
        Assert.Null(projection.Condition);
        Assert.Same(projection, projection.Selector!.Parent);
        Assert.Equal(new[] { projection.Source, projection.Selector }, projection.ChildOperations);
        var map = Assert.IsAssignableFrom<DictionaryOperation>(model.GetOperation(collections[2]));
        var entry = Assert.IsAssignableFrom<DictionaryComprehensionOperation>(Assert.Single(map.Elements));
        Assert.Null(entry.Condition);
        Assert.Same(entry, entry.KeySelector!.Parent);
        Assert.Equal(new[] { entry.Source, entry.KeySelector, entry.ValueSelector }, entry.ChildOperations);
    }

    [Fact]
    public void ArrayCreationWithoutInvocationSyntaxPreservesKindAndType()
    {
        var (compilation, tree) = CreateCompilation("let length = 2");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var element = compilation.GetSpecialType(SpecialType.System_Int32);
        var array = Assert.IsAssignableFrom<ArrayTypeSymbol>(compilation.CreateArrayTypeSymbol(element));
        var creation = new BoundArrayCreationExpression(array, new BoundDefaultValueExpression(element));

        var operation = OperationFactory.Create(model, syntax, creation);
        Assert.NotNull(operation);
        Assert.Equal(OperationKind.ArrayCreation, operation.Kind);
        Assert.Same(array, operation.Type);
        Assert.Same(syntax, operation.Syntax);
    }

    [Fact, Trait("Target", "Shared")]
    public void ControlTransfersWithEnclosingSyntaxHaveNoValueChild()
    {
        var (compilation, tree) = CreateCompilation("let answer = 42");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot();
        var type = compilation.GetSpecialType(SpecialType.System_Int32);
        var value = new BoundDefaultValueExpression(type);

        var returned = Assert.IsAssignableFrom<ReturnOperation>(
            OperationFactory.Create(model, syntax, new BoundReturnStatement(value)));
        var thrown = Assert.IsAssignableFrom<ThrowOperation>(
            OperationFactory.Create(model, syntax, new BoundThrowStatement(value)));
        var yielded = Assert.IsAssignableFrom<YieldOperation>(
            OperationFactory.Create(model, syntax, new BoundYieldStatement(value, type, IteratorMethodKind.Enumerator)));

        Assert.Null(returned.ReturnedValue);
        Assert.Null(thrown.Exception);
        Assert.Null(yielded.ReturnedValue);
        Assert.Same(type, yielded.ElementType);
        Assert.Empty(returned.ChildOperations);
        Assert.Empty(thrown.ChildOperations);
        Assert.Empty(yielded.ChildOperations);
    }

    [Fact, Trait("Target", "Shared")]
    public void DeclaratorWithEnclosingSyntaxDoesNotInventAnInitializer()
    {
        var (compilation, tree) = CreateCompilation("let answer = 42");
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));
        var bound = new BoundVariableDeclarator(local, new BoundDefaultValueExpression(local.Type));

        var operation = Assert.IsAssignableFrom<VariableDeclaratorOperation>(
            OperationFactory.Create(model, tree.GetRoot(), bound));

        Assert.Same(local, operation.Symbol);
        Assert.Null(operation.Initializer);
        Assert.Empty(operation.ChildOperations);
    }

    [Fact, Trait("Target", "Shared")]
    public void UnmappedDeclaratorsKeepSourceOrderAndParentIdentity()
    {
        var (compilation, tree) = CreateCompilation("let first = 1, second = 2");
        var model = compilation.GetSemanticModel(tree);
        var statement = tree.GetRoot().DescendantNodes().OfType<LocalDeclarationStatementSyntax>().Single();
        var bound = new BoundLocalDeclarationStatement(statement.Declaration.Declarators.Select(syntax =>
        {
            var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(syntax));
            return new BoundVariableDeclarator(local, new BoundDefaultValueExpression(local.Type));
        }));

        var operation = Assert.IsAssignableFrom<VariableDeclarationOperation>(OperationFactory.Create(model, statement, bound));

        Assert.Equal(2, operation.Declarators.Length);
        for (var i = 0; i < operation.Declarators.Length; i++)
        {
            var child = operation.Declarators[i];
            Assert.Equal(statement.Declaration.Declarators[i].Span, child.Syntax.Span);
            Assert.Same(child, operation.ChildOperations[i]);
            Assert.Same(operation, child.Parent);
            Assert.Same(child.Initializer, Assert.Single(child.ChildOperations));
            Assert.Same(child, child.Initializer!.Parent);
            Assert.Same(child.Initializer.Value, Assert.Single(child.Initializer.ChildOperations));
        }
    }

    [Fact]
    public void GetOperation_VariableDeclaration_ReturnsDeclarators()
    {
        const string source = """
var first = 1
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var declarationSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<LocalDeclarationStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<VariableDeclarationOperation>(model.GetOperation(declarationSyntax));

        operation.Kind.ShouldBe(OperationKind.LocalDeclaration);
        operation.Declarators.Select(declarator => declarator.Symbol.Name)
            .ShouldBe(new[] { "first" });

        var firstDeclaratorSyntax = declarationSyntax.Declaration.Declarators.First();
        model.GetOperation(firstDeclaratorSyntax)
            .ShouldBeSameAs(operation.Declarators[0]);

        var initializer = operation.Declarators[0].Initializer;
        initializer.ShouldNotBeNull();
        initializer!.IsImplicit.ShouldBeFalse();
        initializer.Value.ShouldNotBeNull();
    }

    [Fact]
    public void GetOperation_VariableDeclaration_WithMultipleDeclarators_ReturnsAllDeclarators()
    {
        const string source = """
let first = 1, second = 2
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var declarationSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<LocalDeclarationStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<VariableDeclarationOperation>(model.GetOperation(declarationSyntax));

        operation.Kind.ShouldBe(OperationKind.LocalDeclaration);
        operation.Declarators.Select(declarator => declarator.Symbol.Name)
            .ShouldBe(new[] { "first", "second" });
        operation.Declarators.Length.ShouldBe(2);
    }

    [Fact]
    public void GetOperation_UseDeclaration_ReturnsDeclarators()
    {
        const string source = """
import System.IO.*

class C {
    func Run() -> unit {
        use stream = MemoryStream()
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var declarationSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<UseDeclarationStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<VariableDeclarationOperation>(model.GetOperation(declarationSyntax));

        operation.Kind.ShouldBe(OperationKind.LocalDeclaration);
        operation.Declarators.Select(declarator => declarator.Symbol.Name)
            .ShouldBe(new[] { "stream" });
        operation.ChildOperations.Length.ShouldBe(1);
    }

    [Fact]
    public void GetOperation_SpreadElement_ExposesExpression()
    {
        const string source = """
class C {
    func Run() -> unit {
        let items = [1, 2]
        let combined = [0, ...items, 3]
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var collectionSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Last();

        var collectionOperation = Assert.IsAssignableFrom<CollectionOperation>(model.GetOperation(collectionSyntax));
        var operation = collectionOperation.ChildOperations.OfType<SpreadElementOperation>().Single();

        Assert.Same(operation, operation.Expression!.Parent);
        operation.Expression!.Kind.ShouldBe(OperationKind.LocalReference);
        operation.ChildOperations.Length.ShouldBe(1);
    }

    [Fact]
    public void GetOperation_IfPatternStatement_ConditionExposesIsPatternShape()
    {
        const string source = """
class C {
    func Run(person: (string, int)) -> string {
        if let (name, >= 18) = person {
            return name
        }

        return ""
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var ifPatternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<IfPatternStatementSyntax>()
            .Single();

        var conditional = Assert.IsAssignableFrom<ConditionalOperation>(model.GetOperation(ifPatternSyntax));
        var isPattern = Assert.IsAssignableFrom<IsPatternOperation>(conditional.Condition);

        Assert.Same(isPattern, isPattern.Value!.Parent);
        Assert.Same(isPattern, isPattern.Pattern!.Parent);
        isPattern.ChildOperations.Length.ShouldBe(2);
    }

    [Fact]
    public void GetOperation_IfExpression_ReturnsConditionalShape()
    {
        const string source = """
var flag = true
var value = if flag 1 else 2
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var ifExpressionSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<IfExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ConditionalOperation>(model.GetOperation(ifExpressionSyntax));

        operation.Kind.ShouldBe(OperationKind.Conditional);
        operation.Condition.ShouldNotBeNull();
        operation.WhenTrue.ShouldNotBeNull();
        operation.WhenFalse.ShouldNotBeNull();
        operation.WhenTrue!.Kind.ShouldBe(OperationKind.Literal);
        operation.WhenFalse!.Kind.ShouldBe(OperationKind.Literal);
        operation.Condition!.Parent.ShouldBeSameAs(operation);
        operation.WhenTrue.Parent.ShouldBeSameAs(operation);
        operation.WhenFalse.Parent.ShouldBeSameAs(operation);
        operation.ChildOperations.Length.ShouldBe(3);
        model.GetOperation(ifExpressionSyntax).ShouldBeSameAs(operation);
    }

    [Fact]
    public void GetOperation_IfPatternExpression_ReturnsConditionalPatternShape()
    {
        const string source = """
union Maybe {
    case Some(value: int)
    case None
}

let option: Maybe = .Some(42)
let value = if let .Some(x) = option {
    x
} else {
    0
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var ifExpressionSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<IfPatternExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ConditionalOperation>(model.GetOperation(ifExpressionSyntax));
        var condition = Assert.IsAssignableFrom<IsPatternOperation>(operation.Condition);

        condition.Value.ShouldNotBeNull();
        condition.Pattern.ShouldNotBeNull();
        operation.WhenTrue.ShouldNotBeNull();
        operation.WhenFalse.ShouldNotBeNull();
        operation.ChildOperations.Length.ShouldBe(3);
    }

    [Fact]
    public void GetOperation_IfStatement_ReturnsConditionalBranches()
    {
        const string source = """
class C {
    func Test(flag: bool) {
        if flag
            return
        else
            return
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var ifStatementSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<IfStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ConditionalOperation>(model.GetOperation(ifStatementSyntax));

        operation.Condition.ShouldNotBeNull();
        operation.WhenTrue.ShouldNotBeNull();
        operation.WhenFalse.ShouldNotBeNull();
        operation.WhenTrue!.Kind.ShouldBe(OperationKind.Return);
        operation.WhenFalse!.Kind.ShouldBe(OperationKind.Return);
    }

    [Theory]
    [InlineData("while flag { break }", OperationKind.WhileLoop)]
    [InlineData("loop { break }", OperationKind.Loop)]
    [InlineData("for x in values { break }", OperationKind.ForLoop)]
    [InlineData("lock gate { () }", OperationKind.Lock)]
    [InlineData("try { () } finally { () }", OperationKind.Try)]
    public void ControlFlowProjectionWithEnclosingSyntaxDoesNotInventChildren(string statement, OperationKind kind)
    {
        var (compilation, tree) = CreateCompilation(
            $"class C {{ func Test(flag: bool, gate: object, values: int[]) {{ {statement} }} }}");
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var syntax = root.DescendantNodes().Single(n => n is WhileStatementSyntax or LoopStatementSyntax
            or ForStatementSyntax or LockStatementSyntax or TryStatementSyntax);
        var bound = Assert.IsAssignableFrom<BoundNode>(model.GetBoundNode(syntax));
        var projected = Assert.IsAssignableFrom<Operation>(OperationFactory.Create(model, root, bound));
        Assert.Equal(kind, projected.Kind);
        Assert.Empty(projected.ChildOperations);
        if (projected is ForLoopOperation loop)
        {
            Assert.Null(loop.Local);
            Assert.Equal(SpecialType.System_Int32, loop.ElementType.SpecialType);
        }
        if (projected is TryOperation attempt)
            Assert.Empty(attempt.Catches);
    }

    [Fact]
    public void GetOperation_TryExpressionPreservesBoundSymbolsWithEnclosingSyntax()
    {
        var (compilation, tree) = CreateCompilation("let value = try 42", references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var syntax = root.DescendantNodes().OfType<TryExpressionSyntax>().Single();
        var bound = Assert.IsType<BoundTryExpression>(model.GetBoundNode(syntax));
        var projected = Assert.IsAssignableFrom<TryExpressionOperation>(OperationFactory.Create(model, root, bound));
        Assert.Empty(projected.ChildOperations);
        Assert.Same(bound.ExceptionType, projected.ExceptionType);
        Assert.Same(bound.OkConstructor, projected.OkConstructor);
        Assert.Same(bound.ErrorConstructor, projected.ErrorConstructor);
        var mapped = Assert.IsAssignableFrom<TryExpressionOperation>(model.GetOperation(syntax));
        Assert.Same(mapped, mapped.Operation!.Parent);
        Assert.Same(mapped.Operation, Assert.Single(mapped.ChildOperations));
    }

    [Fact]
    public void GetOperation_WhileStatement_ReturnsLoopWithStatementBody()
    {
        const string source = """
class C {
    func Test(flag: bool) {
        while flag
            return
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var whileSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<WhileStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<WhileLoopOperation>(model.GetOperation(whileSyntax));
        Assert.Same(operation, operation.Condition!.Parent);
        Assert.Same(operation, operation.Body!.Parent);
        Assert.Same(operation.Condition, operation.ChildOperations[0]);
        Assert.Same(operation.Body, operation.ChildOperations[1]);

        operation.Body!.Kind.ShouldBe(OperationKind.Return);
    }

    [Fact]
    public void GetOperation_WhilePatternStatement_ExposesPatternCondition()
    {
        const string source = """
class C {
    func Test(value: string?) {
        while let text: string = value {
            _ = text
            break
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var whileSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<WhilePatternStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<WhileLoopOperation>(model.GetOperation(whileSyntax));
        Assert.Same(operation, operation.Condition!.Parent);
        Assert.Same(operation, operation.Body!.Parent);
        Assert.Same(operation.Condition, operation.ChildOperations[0]);
        Assert.Same(operation.Body, operation.ChildOperations[1]);
        var condition = Assert.IsAssignableFrom<IsPatternOperation>(operation.Condition);

        condition.Value.ShouldBeAssignableTo<ParameterReferenceOperation>();
        condition.Pattern.ShouldBeAssignableTo<DeclarationPatternOperation>();
    }

    [Fact]
    public void GetOperation_LockStatement_ReturnsLockedValueAndBody()
    {
        const string source = """
class C {
    func Test(gate: object) {
        lock gate {
            return
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var lockSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<LockStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<LockOperation>(model.GetOperation(lockSyntax));
        Assert.Same(operation, operation.LockedValue!.Parent);
        Assert.Same(operation, operation.Body!.Parent);
        Assert.Same(operation.LockedValue, operation.ChildOperations[0]);
        Assert.Same(operation.Body, operation.ChildOperations[1]);

        operation.Kind.ShouldBe(OperationKind.Lock);
        operation.LockedValue.ShouldBeAssignableTo<ParameterReferenceOperation>();
        operation.Body!.Kind.ShouldBe(OperationKind.Block);
    }

    [Fact]
    public void GetOperation_ForTypedVariableExposesDeclaredLocal()
    {
        var (compilation, tree) = CreateCompilation("""
            func Test(values: int[]) {
                for item: int in values {
                    _ = item
                }
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var operation = Assert.IsAssignableFrom<ForLoopOperation>(model.GetOperation(syntax));
        Assert.Equal("item", operation.Local!.Name);
        Assert.Equal(SpecialType.System_Int32, operation.Local.Type.SpecialType);
        Assert.Same(operation, operation.Body!.Parent);
    }

    [Fact]
    public void GetOperation_ForStatement_ReturnsLoopWithStatementBody()
    {
        const string source = """
class C {
    func Test(values: int[]) {
        for x in values
            return
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var forSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ForStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ForLoopOperation>(model.GetOperation(forSyntax));
        Assert.Same(operation, operation.Collection!.Parent);
        Assert.Same(operation, operation.Body!.Parent);
        Assert.Equal("x", operation.Local!.Name);
        Assert.Same(operation.Collection, operation.ChildOperations[0]);
        Assert.Same(operation.Body, operation.ChildOperations[1]);

        operation.Body!.Kind.ShouldBe(OperationKind.Return);
    }

    [Fact]
    public void GetOperation_ForPatternStatement_ExposesSourcePatternWithoutSyntheticLocal()
    {
        const string source = """
class C {
    func Test(values: (int, string)[]) {
        for let (1, name) in values {
            _ = name
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var forSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ForStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ForLoopOperation>(model.GetOperation(forSyntax));
        Assert.Same(operation, operation.Collection!.Parent);
        Assert.Same(operation, operation.Pattern!.Parent);
        Assert.Same(operation, operation.Body!.Parent);
        Assert.Same(operation.Collection, operation.ChildOperations[0]);
        Assert.Same(operation.Pattern, operation.ChildOperations[1]);
        Assert.Same(operation.Body, operation.ChildOperations[2]);
        var pattern = Assert.IsAssignableFrom<PositionalPatternOperation>(operation.Pattern);

        operation.Local.ShouldBeNull();
        pattern.Subpatterns[0].ShouldBeAssignableTo<ConstantPatternOperation>();
        pattern.Subpatterns[1].ShouldBeAssignableTo<DeclarationPatternOperation>();
        operation.ChildOperations.ShouldContain(operation.Pattern!);
    }

    [Fact]
    public void GetOperation_LoopStatement_ReturnsLoopWithStatementBody()
    {
        const string source = """
class C {
    func Test() {
        loop
            return
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var loopSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<LoopStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<LoopOperation>(model.GetOperation(loopSyntax));
        Assert.Same(operation, operation.Body!.Parent);
        Assert.Same(operation.Body, operation.ChildOperations[0]);

        operation.Kind.ShouldBe(OperationKind.Loop);
        operation.Body!.Kind.ShouldBe(OperationKind.Return);
    }

    [Fact]
    public void GetOperation_ParameterReference_ExposesNamedAccessor()
    {
        const string source = """
class C {
    func Test(param: int) -> int {
        return param
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var returnExpression = tree.GetRoot()
            .DescendantNodes()
            .OfType<ReturnStatementSyntax>()
            .Single()
            .Expression
            .ShouldBeOfType<IdentifierNameSyntax>();

        var operation = Assert.IsAssignableFrom<ParameterReferenceOperation>(model.GetOperation(returnExpression));

        operation.Parameter.ShouldBeSameAs(operation.Symbol);
        operation.Parameter.Name.ShouldBe("param");
    }

    [Theory]
    [InlineData("==", SyntaxKind.EqualsEqualsToken)]
    [InlineData("!=", SyntaxKind.NotEqualsToken)]
    [InlineData("<", SyntaxKind.LessThanToken)]
    [InlineData("<=", SyntaxKind.LessThanOrEqualsToken)]
    [InlineData(">", SyntaxKind.GreaterThanToken)]
    [InlineData(">=", SyntaxKind.GreaterThanOrEqualsToken)]
    public void ComparisonProjectionPreservesOperatorTokenWithEnclosingSyntax(string token, SyntaxKind expected)
    {
        var (compilation, tree) = CreateCompilation($"let value = 2\nlet result = match value {{\n {token} value => 1\n _ => 0\n}}");
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var syntax = root.DescendantNodes().OfType<ComparisonPatternSyntax>().Single();
        var bound = Assert.IsType<BoundComparisonPattern>(model.GetBoundNode(syntax));
        var projected = Assert.IsAssignableFrom<ComparisonPatternOperation>(OperationFactory.Create(model, root, bound));
        Assert.Equal(expected, projected.OperatorKind);
        Assert.Same(projected, projected.Value!.Parent);
    }

    [Fact]
    public void MatchProjectionUsesSyntaxResultsWhenArmCountsDiffer()
    {
        var (compilation, tree) = CreateCompilation("""
            let result = match 1 {
                1 => 10
                _ => 20
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MatchExpressionSyntax>().Single();
        var bound = Assert.IsType<BoundMatchExpression>(model.GetBoundNode(syntax));
        var incomplete = new BoundMatchExpression(bound.Expression, [bound.Arms[1]], bound.Type!);
        var operation = Assert.IsAssignableFrom<SwitchOperation>(OperationFactory.Create(model, syntax, incomplete));
        Assert.Equal(2, operation.ArmValues.Length);
        for (var i = 0; i < syntax.Arms.Count; i++)
        {
            Assert.Equal(syntax.Arms[i].Expression.Span, operation.ArmValues[i].Syntax.Span);
            Assert.Same(operation, operation.ArmValues[i].Parent);
        }
    }

    [Fact]
    public void MatchProjectionPostfixPreservesGuardAndLogicalPatternParents()
    {
        var (compilation, tree) = CreateCompilation("""
            let value = 3
            let result = value match {
                > 1 and < 5 when true => 1
                _ => 0
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var syntax = root.DescendantNodes().OfType<PostfixMatchExpressionSyntax>().Single();
        var operation = Assert.IsAssignableFrom<SwitchOperation>(model.GetOperation(syntax));
        var pattern = Assert.IsAssignableFrom<AndPatternOperation>(operation.Patterns[0]);
        Assert.Same(operation, pattern.Parent);
        Assert.Same(pattern, pattern.Left!.Parent);
        Assert.Same(pattern, pattern.Right!.Parent);
        Assert.Same(operation, Assert.Single(operation.Guards).Parent);
        Assert.Equal(2, operation.ArmValues.Length);
        var bound = Assert.IsType<BoundMatchExpression>(model.GetBoundNode(syntax));
        var projected = Assert.IsAssignableFrom<SwitchOperation>(OperationFactory.Create(model, root, bound));
        Assert.Null(projected.Value);
        Assert.Empty(projected.Patterns);
        Assert.Empty(projected.Guards);
        Assert.Empty(projected.ArmValues);
        Assert.Empty(projected.ChildOperations);
    }

    [Fact]
    public void GetOperation_MatchExpression_ExposesSwitchShapeAndPatternChildren()
    {
        const string source = """
var value = 1
var result = match value {
    not 1 or 2 when true => 10
    _ => 20
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var matchExpressionSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<MatchExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<SwitchOperation>(model.GetOperation(matchExpressionSyntax));

        Assert.Same(operation, operation.Value!.Parent);
        Assert.All(operation.Patterns, child => Assert.Same(operation, child.Parent));
        Assert.All(operation.Guards, child => Assert.Same(operation, child.Parent));
        Assert.All(operation.ArmValues, child => Assert.Same(operation, child.Parent));
        Assert.Equal(new[] { operation.Value }.Concat(operation.Patterns).Concat(operation.Guards).Concat(operation.ArmValues),
            operation.ChildOperations);
        operation.Patterns.Length.ShouldBe(2);
        operation.Guards.Length.ShouldBe(1);
        operation.ArmValues.Length.ShouldBe(2);

        var orPattern = Assert.IsAssignableFrom<OrPatternOperation>(operation.Patterns[0]);
        Assert.IsAssignableFrom<NotPatternOperation>(orPattern.Left);
        Assert.IsAssignableFrom<ConstantPatternOperation>(orPattern.Right);

        var notPattern = Assert.IsAssignableFrom<NotPatternOperation>(orPattern.Left);
        var innerConstant = Assert.IsAssignableFrom<ConstantPatternOperation>(notPattern.Pattern);
        Assert.Same(orPattern, notPattern.Parent);
        Assert.Same(orPattern, orPattern.Right!.Parent);
        Assert.Same(notPattern, innerConstant.Parent);
        Assert.Same(innerConstant, innerConstant.Value!.Parent);

        operation.Guards[0].Kind.ShouldBe(OperationKind.Literal);
        operation.ArmValues[0].Kind.ShouldBe(OperationKind.Literal);
        operation.ArmValues[1].Kind.ShouldBe(OperationKind.Literal);
    }

    [Fact]
    public void GetOperation_MatchExpression_ArmValue_SkipsInternalRequiredResultWrapper()
    {
        const string source = """
var value = match 0 {
    0 => 1
    _ => 2
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var matchExpressionSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<MatchExpressionSyntax>()
            .Single();

        var matchOperation = Assert.IsAssignableFrom<SwitchOperation>(model.GetOperation(matchExpressionSyntax));
        var operation = matchOperation.ArmValues[0];
        operation.Kind.ShouldBe(OperationKind.Literal);
        operation.ChildOperations.Length.ShouldBe(0);
    }

    [Fact]
    public void GetOperation_MatchStatement_ExposesSwitchShapeAndArms()
    {
        const string source = """
import System.Console.*

let value = 1

match value {
    1 => WriteLine("one")
    _ => WriteLine("other")
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var matchStatementSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<MatchStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<SwitchOperation>(model.GetOperation(matchStatementSyntax));
        operation.Kind.ShouldBe(OperationKind.Switch);
        Assert.Same(operation, operation.Value!.Parent);
        Assert.All(operation.Patterns, child => Assert.Same(operation, child.Parent));
        Assert.All(operation.Guards, child => Assert.Same(operation, child.Parent));
        Assert.All(operation.ArmValues, child => Assert.Same(operation, child.Parent));
        Assert.Equal(new[] { operation.Value }.Concat(operation.Patterns).Concat(operation.Guards).Concat(operation.ArmValues),
            operation.ChildOperations);
        operation.Patterns.Length.ShouldBe(2);
        operation.Guards.Length.ShouldBe(0);
        operation.ArmValues.Length.ShouldBe(2);
        operation.ArmValues[0].Kind.ShouldBe(OperationKind.Invocation);
        operation.ArmValues[1].Kind.ShouldBe(OperationKind.Invocation);
    }

    [Fact]
    public void PatternProjectionDeclarationVisitsEachCaptureOnce()
    {
        var (compilation, tree) = CreateCompilation("""
            let pair = (1, 2)
            let value = match pair {
                (let first, let second) => first + second
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<PositionalPatternSyntax>().Single();
        var operation = Assert.IsAssignableFrom<PositionalPatternOperation>(model.GetOperation(syntax));
        var declaration = Assert.IsAssignableFrom<DeclarationPatternOperation>(operation.Subpatterns[0]);
        var capture = Assert.IsAssignableFrom<SingleVariableDesignatorOperation>(declaration.Designator);
        Assert.Equal("first", capture.Local.Name);
        Assert.Same(declaration, capture.Parent);
        Assert.Same(capture, Assert.Single(declaration.ChildOperations.OfType<DesignatorOperation>()));
    }

    [Fact]
    public void PatternProjectionUnionCaseRetainsPayloadAndParent()
    {
        var (compilation, tree) = CreateCompilation("""
            union class Outcome {
                case Success(value: int)
                case Failure(message: string)
            }
            func Read(result: Outcome) -> int => match result {
                .Success(let value) => value
                .Failure(_) => 0
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MatchExpressionSyntax>().Single();
        var match = Assert.IsAssignableFrom<SwitchOperation>(model.GetOperation(syntax));
        var success = Assert.IsAssignableFrom<CasePatternOperation>(match.Patterns[0]);
        Assert.Equal("Success", success.CaseSymbol.Name);
        var argument = Assert.IsAssignableFrom<DeclarationPatternOperation>(Assert.Single(success.Arguments));
        Assert.Same(success, argument.Parent);
        Assert.Same(argument, Assert.Single(success.ChildOperations));
        var failure = Assert.IsAssignableFrom<CasePatternOperation>(match.Patterns[1]);
        var discard = Assert.Single(failure.Arguments);
        Assert.Equal(OperationKind.DiscardPattern, discard.Kind);
        Assert.Same(failure, discard.Parent);
    }

    [Fact]
    public void GetOperation_PositionalPattern_ExposesSubpatterns()
    {
        const string source = """
var tuple = (1, 2)
var result = match tuple {
    (let a, let b) => a
    _ => 0
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var positionalPatternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<PositionalPatternSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<PositionalPatternOperation>(model.GetOperation(positionalPatternSyntax));
        Assert.All(operation.Subpatterns, child => Assert.Same(operation, child.Parent));

        operation.Subpatterns.Length.ShouldBe(2);
        operation.Subpatterns[0].Kind.ShouldBe(OperationKind.DeclarationPattern);
        operation.Subpatterns[1].Kind.ShouldBe(OperationKind.DeclarationPattern);
    }

    [Fact]
    public void GetOperation_NominalDeconstructionPattern_ExposesRecursivePatternShape()
    {
        const string source = """
let value: object = Person("Ada", 42)
let result = match value {
    Person(let name, let age) => name
    _ => ""
}

record class Person(Name: string, Age: int)
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var patternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<NominalDeconstructionPatternSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<RecursivePatternOperation>(model.GetOperation(patternSyntax));
        Assert.All(operation.Arguments, child => Assert.Same(operation, child.Parent));
        operation.Kind.ShouldBe(OperationKind.RecursivePattern);
        operation.DeconstructMethod.Name.ShouldBe("Deconstruct");
        operation.Arguments.Length.ShouldBe(2);
        operation.Arguments[0].Kind.ShouldBe(OperationKind.DeclarationPattern);
        operation.Arguments[1].Kind.ShouldBe(OperationKind.DeclarationPattern);
    }

    [Fact]
    public void GetOperation_NominalDeconstructionPattern_WithNamedArguments_ExposesRecursivePatternShape()
    {
        const string source = """
let value: object = Person("Ada", 42, ["tea"])
let result = match value {
    Person(Items: let items, Name: let name, Age: 42) => name
    _ => ""
}

record class Person(Name: string, Age: int, Items: string[])
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var patternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<NominalDeconstructionPatternSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<RecursivePatternOperation>(model.GetOperation(patternSyntax));
        Assert.All(operation.Arguments, child => Assert.Same(operation, child.Parent));
        operation.Kind.ShouldBe(OperationKind.RecursivePattern);
        operation.DeconstructMethod.Name.ShouldBe("Deconstruct");
        operation.Arguments.Length.ShouldBe(3);
        operation.Arguments[0].Kind.ShouldBe(OperationKind.DeclarationPattern);
        operation.Arguments[1].Kind.ShouldBe(OperationKind.ConstantPattern);
        operation.Arguments[2].Kind.ShouldBe(OperationKind.DeclarationPattern);
    }

    [Fact]
    public void GetOperation_RangePattern_ExposesBoundsAndExclusivity()
    {
        const string source = """
let value: int = 9
let result = match value {
    2..10 => 1
    _ => 0
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var patternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<RangePatternSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<RangePatternOperation>(model.GetOperation(patternSyntax));
        operation.Kind.ShouldBe(OperationKind.RangePattern);
        operation.IsUpperExclusive.ShouldBeTrue();
        Assert.Same(operation, operation.LowerBound!.Parent);
        Assert.Same(operation, operation.UpperBound!.Parent);
        Assert.Same(operation.LowerBound, operation.ChildOperations[0]);
        Assert.Same(operation.UpperBound, operation.ChildOperations[1]);
        operation.LowerBound!.Kind.ShouldBe(OperationKind.Literal);
        operation.UpperBound!.Kind.ShouldBe(OperationKind.Literal);
    }

    [Fact]
    public void GetOperation_ComparisonPattern_ExposesOperatorAndValue()
    {
        const string source = """
let value: int = 9
let result = match value {
    > 2 => 1
    _ => 0
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var patternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ComparisonPatternSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ComparisonPatternOperation>(model.GetOperation(patternSyntax));
        operation.Kind.ShouldBe(OperationKind.ComparisonPattern);
        operation.OperatorKind.ShouldBe(SyntaxKind.GreaterThanToken);
        Assert.Same(operation, operation.Value!.Parent);
        operation.Value!.Kind.ShouldBe(OperationKind.Literal);
    }

    [Fact]
    public void GetOperation_PropertyPattern_ExposesMembersAndSubpatterns()
    {
        const string source = """
let value: object = Person("Ada", 42)
let result = match value {
    Person { Name: "Ada", Age: _ } => 1
    _ => 0
}

record class Person(Name: string, Age: int)
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var patternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<PropertyPatternSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<PropertyPatternOperation>(model.GetOperation(patternSyntax));
        Assert.All(operation.Subpatterns, child => Assert.Same(operation, child.Parent));
        operation.Kind.ShouldBe(OperationKind.PropertyPattern);
        operation.Members.Length.ShouldBe(2);
        operation.Members[0].Name.ShouldBe("Name");
        operation.Members[1].Name.ShouldBe("Age");
        operation.Subpatterns.Length.ShouldBe(2);
        operation.Subpatterns[0].Kind.ShouldBe(OperationKind.ConstantPattern);
        operation.Subpatterns[1].Kind.ShouldBe(OperationKind.DiscardPattern);
    }

    [Fact]
    public void GetOperation_DottedPropertyPattern_ExposesNestedPropertyOperations()
    {
        const string source = """
record class SizeInfo(Size: int)
record class Foo(Item: SizeInfo)

let value = Foo(SizeInfo(2))
let result = value is Foo { Item.Size: 2 }
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var patternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<PropertyPatternSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<PropertyPatternOperation>(model.GetOperation(patternSyntax));
        Assert.All(operation.Subpatterns, child => Assert.Same(operation, child.Parent));
        operation.Members.Single().Name.ShouldBe("Item");

        var nested = Assert.IsAssignableFrom<PropertyPatternOperation>(operation.Subpatterns.Single());
        Assert.Same(nested, Assert.Single(nested.Subpatterns).Parent);
        nested.Members.Single().Name.ShouldBe("Size");
        nested.Subpatterns.Single().Kind.ShouldBe(OperationKind.ConstantPattern);
    }

    [Fact]
    public void GetOperation_IfPatternStatement_WithPropertyPattern_ConditionExposesPropertyPattern()
    {
        const string source = """
record class Person(Name: string, Age: int)

func Test(value: object) -> int {
    if let Person { Name: "Ada", Age: age } = value {
        return age
    }

    return 0
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var ifPatternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<IfPatternStatementSyntax>()
            .Single();

        var conditional = Assert.IsAssignableFrom<ConditionalOperation>(model.GetOperation(ifPatternSyntax));
        var operation = Assert.IsAssignableFrom<IsPatternOperation>(conditional.Condition);
        var pattern = Assert.IsAssignableFrom<PropertyPatternOperation>(operation.Pattern);

        Assert.All(pattern.Subpatterns, child => Assert.Same(pattern, child.Parent));
        pattern.Kind.ShouldBe(OperationKind.PropertyPattern);
        pattern.Members.Length.ShouldBe(2);
        pattern.Members[0].Name.ShouldBe("Name");
        pattern.Members[1].Name.ShouldBe("Age");
        pattern.Subpatterns.Length.ShouldBe(2);
        pattern.Subpatterns[0].Kind.ShouldBe(OperationKind.ConstantPattern);
        pattern.Subpatterns[1].Kind.ShouldBe(OperationKind.DeclarationPattern);
    }

    [Fact]
    public void GetOperation_DictionaryPattern_ExposesKeysAndSubpatterns()
    {
        const string source = """
import System.Collections.Generic.*

let value: Dictionary<string, int> = ["Ada": 42, "Grace": 43]
let result = match value {
    ["Ada": let age, "Grace": _] => 1
    _ => 0
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var patternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<DictionaryPatternSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<DictionaryPatternOperation>(model.GetOperation(patternSyntax));
        Assert.All(operation.Keys, child => Assert.Same(operation, child.Parent));
        Assert.All(operation.Subpatterns, child => Assert.Same(operation, child.Parent));
        Assert.Equal(operation.Keys.Concat(operation.Subpatterns), operation.ChildOperations);
        operation.Kind.ShouldBe(OperationKind.DictionaryPattern);
        operation.ReceiverType.Name.ShouldBe("IDictionary");
        operation.KeyType.SpecialType.ShouldBe(SpecialType.System_String);
        operation.ValueType.SpecialType.ShouldBe(SpecialType.System_Int32);
        operation.Designator.ShouldBeNull();
        operation.Keys.Length.ShouldBe(2);
        operation.Keys[0].Kind.ShouldBe(OperationKind.Literal);
        operation.Keys[1].Kind.ShouldBe(OperationKind.Literal);
        operation.Subpatterns.Length.ShouldBe(2);
        operation.Subpatterns[0].Kind.ShouldBe(OperationKind.DeclarationPattern);
        operation.Subpatterns[1].Kind.ShouldBe(OperationKind.DiscardPattern);
    }

    [Fact]
    public void GetOperation_ComparisonPattern_ExposesEqualityOperandOperation()
    {
        const string source = """
var expected = 2
var tuple = (1, 2)
var result = match tuple {
    (let a, == expected) => a
    _ => 0
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var comparisonPatternSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ComparisonPatternSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ComparisonPatternOperation>(model.GetOperation(comparisonPatternSyntax));
        operation.OperatorKind.ShouldBe(SyntaxKind.EqualsEqualsToken);
        Assert.Same(operation, operation.Value!.Parent);
        operation.Value!.Kind.ShouldBe(OperationKind.LocalReference);
    }

    [Fact]
    public void FactoryPreservesDelegateCreationAddressAndTypeOfWithLeafSyntax()
    {
        var (compilation, tree) = CreateCompilation("let value = 42");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var type = compilation.GetSpecialType(SpecialType.System_Int32);
        var method = type.GetMembers("Parse").OfType<MethodSymbol>().First(m => m.Parameters.Length == 1);
        var group = new BoundMethodGroupExpression(null, [method], type);
        var creation = new BoundDelegateCreationExpression(group, compilation.GetSpecialType(SpecialType.System_Delegate));
        var address = new BoundAddressOfExpression(new BoundDefaultValueExpression(type));
        var typeOf = new BoundTypeOfExpression(type, compilation.GetSpecialType(SpecialType.System_Type));

        Check<DelegateCreationOperation>(creation, OperationKind.DelegateCreation);
        Check<AddressOfOperation>(address, OperationKind.AddressOf);
        Check<TypeOfOperation>(typeOf, OperationKind.TypeOf);

        void Check<T>(BoundExpression bound, OperationKind kind) where T : Operation
        {
            var operation = Assert.IsAssignableFrom<T>(OperationFactory.Create(model, syntax, bound));
            Assert.Equal(kind, operation.Kind);
            Assert.Same(bound.Type, operation.Type);
            Assert.Same(syntax, operation.Syntax);
            Assert.Empty(operation.ChildOperations);
        }
    }

    [Theory]
    [InlineData("^2..^1", true, true)]
    [InlineData("..^1", false, true)]
    [InlineData("^2..", true, false)]
    [InlineData("..", false, false)]
    public void RangeAndIndexPreserveEndpointPositionsAndParents(string expression, bool hasLeft, bool hasRight)
    {
        var (compilation, tree) = CreateCompilation($"let range = {expression}");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<RangeExpressionSyntax>().Single();
        var range = Assert.IsAssignableFrom<RangeOperation>(model.GetOperation(syntax));
        Assert.Equal(hasLeft, range.Left is not null);
        Assert.Equal(hasRight, range.Right is not null);
        var endpoints = new[] { range.Left, range.Right }.OfType<Operation>().ToArray();
        foreach (var endpoint in endpoints)
        {
            Assert.Same(range, endpoint.Parent);
            var index = Assert.IsAssignableFrom<IndexOperation>(endpoint);
            Assert.True(index.IsFromEnd);
            Assert.Same(index, index.Value!.Parent);
            Assert.Same(index.Value, Assert.Single(index.ChildOperations));
        }
        Assert.Equal(endpoints, range.ChildOperations.ToArray());
    }

    [Theory]
    [InlineData("^2")]
    [InlineData("^2..^1")]
    public void RangeAndIndexWithEnclosingSyntaxHaveNoSyntaxOperands(string expression)
    {
        var (compilation, tree) = CreateCompilation($"let value = {expression}");
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var syntax = root.DescendantNodes().First(node => node is RangeExpressionSyntax or IndexExpressionSyntax);
        var projected = Assert.IsAssignableFrom<Operation>(OperationFactory.Create(model, root, model.GetBoundNode(syntax)!));
        Assert.Equal(syntax is RangeExpressionSyntax ? OperationKind.Range : OperationKind.Index, projected.Kind);
        Assert.Empty(projected.ChildOperations);
    }

    [Fact]
    public void ElementAccessIndexerRetainsReceiverAndArgumentOrder()
    {
        var (compilation, tree) = CreateCompilation("func First(value: string) => value[0]");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<ElementAccessExpressionSyntax>().Single();
        var access = Assert.IsAssignableFrom<ElementAccessOperation>(model.GetOperation(syntax));
        Assert.Equal(OperationKind.IndexerElement, access.Kind);
        Assert.NotNull(access.Indexer);
        var argument = Assert.Single(access.Arguments);
        Assert.Same(access, argument.Parent);
        Assert.Same(access.Instance, access.ChildOperations[0]);
        Assert.Same(argument, access.ChildOperations[1]);
    }

    [Fact]
    public void GetOperation_ArrayElementAccess_ExposesInstanceAndArguments()
    {
        const string source = """
var numbers: int[] = [1, 2, 3]
var value = numbers[0]
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var elementAccessSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ElementAccessExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ElementAccessOperation>(model.GetOperation(elementAccessSyntax));

        operation.Kind.ShouldBe(OperationKind.ArrayElement);
        Assert.Same(operation, operation.Instance!.Parent);
        Assert.Same(operation, Assert.Single(operation.Arguments).Parent);
        operation.Arguments.Length.ShouldBe(1);
        operation.Arguments[0].Kind.ShouldBe(OperationKind.Argument);
        operation.Indexer.ShouldBeNull();
    }

    [Fact]
    public void GetOperation_TupleExpression_ExposesElements()
    {
        const string source = """
var tuple = (1, 2)
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var tupleSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<TupleExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<TupleOperation>(model.GetOperation(tupleSyntax));
        Assert.All(operation.Elements, element => Assert.Same(operation, element.Parent));

        operation.Elements.Length.ShouldBe(2);
        operation.Elements[0].Kind.ShouldBe(OperationKind.Argument);
        operation.Elements[1].Kind.ShouldBe(OperationKind.Argument);
    }

    [Fact]
    public void GetOperation_LambdaBlockRetainsCapturesAndParameters()
    {
        var (compilation, tree) = CreateCompilation("""
            func Run(seed: int) -> int {
                let add = (offset: int) -> int => {
                    return offset + seed
                }
                return add(2)
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        var operation = Assert.IsAssignableFrom<LambdaOperation>(model.GetOperation(syntax));
        Assert.Equal("seed", Assert.Single(operation.CapturedVariables).Name);
        Assert.Equal("offset", Assert.Single(operation.Parameters).Name);
        Assert.Same(operation, operation.Body!.Parent);
        Assert.Same(operation.Body, Assert.Single(operation.ChildOperations));
        Assert.Same(Assert.Single(operation.CapturedVariables), Assert.Single(model.GetCapturedVariables(syntax)));
    }

    [Fact]
    public void GetOperation_LambdaExpression_ExposesBodyAndParameters()
    {
        const string source = """
func Apply(value: int, projector: int -> int) -> int {
    return projector(value)
}

var result = Apply(1, v => v + 1)
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<SimpleFunctionExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<LambdaOperation>(model.GetOperation(lambdaSyntax));

        operation.Parameters.Length.ShouldBe(1);
        operation.Parameters[0].Name.ShouldBe("v");
        Assert.Same(operation, operation.Body!.Parent);
        Assert.Same(operation.Body, Assert.Single(operation.ChildOperations));
        operation.Body!.Kind.ShouldBe(OperationKind.Binary);
        operation.ReturnType.Name.ShouldBe("Int32");
    }

    [Fact]
    public void GetOperation_TryFinallyWithoutCatchesKeepsBothBlocks()
    {
        var (compilation, tree) = CreateCompilation("func Test() { try { () } finally { () } }");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<TryStatementSyntax>().Single();
        var operation = Assert.IsAssignableFrom<TryOperation>(model.GetOperation(syntax));
        Assert.Empty(operation.Catches);
        Assert.Same(operation, operation.Finally!.Parent);
        Assert.Same(operation.Body, operation.ChildOperations[0]);
        Assert.Same(operation.Finally, operation.ChildOperations[1]);
    }

    [Fact]
    public void GetOperation_TryStatement_ExposesBodyCatchesAndFinally()
    {
        const string source = """
class C {
    func Test() {
        try {
            return
        } catch (System.Exception ex) {
            return
        } finally {
            ()
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var tryStatementSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<TryStatementSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<TryOperation>(model.GetOperation(tryStatementSyntax));
        Assert.Same(operation, operation.Body!.Parent);
        Assert.Same(operation, operation.Catches[0].Parent);
        Assert.Same(operation, operation.Finally!.Parent);
        Assert.Same(operation.Catches[0], operation.Catches[0].Body!.Parent);
        Assert.Same(operation.Body, operation.ChildOperations[0]);
        Assert.Same(operation.Catches[0], operation.ChildOperations[1]);
        Assert.Same(operation.Finally, operation.ChildOperations[2]);

        operation.Body!.Kind.ShouldBe(OperationKind.Block);
        operation.Catches.Length.ShouldBe(1);
        operation.Catches[0].ExceptionType.Name.ShouldBe("Exception");
        operation.Catches[0].Local.ShouldNotBeNull();
        operation.Finally!.Kind.ShouldBe(OperationKind.Block);
    }

    [Fact, Trait("Target", "Shared")]
    public void BranchOperationsRetainTargetsAndShareTheMappedCondition()
    {
        var (compilation, tree) = CreateCompilation("let ready = true");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot();
        var literal = syntax.DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var target = Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture.Make<LabelSymbol>(SymbolKind.Label, "end");
        var type = compilation.GetSpecialType(SpecialType.System_Boolean);
        Operation? Project(BoundNode bound) => OperationFactory.Create(model, syntax, bound);

        Assert.Same(target, Assert.IsAssignableFrom<BreakOperation>(Project(new BoundBreakStatement(target))).TargetLabel);
        Assert.Same(target, Assert.IsAssignableFrom<ContinueOperation>(Project(new BoundContinueStatement(target))).TargetLabel);
        Assert.Same(target, Assert.IsAssignableFrom<BreakOperation>(Project(new BoundBreakExpression(target, type))).TargetLabel);
        Assert.Same(target, Assert.IsAssignableFrom<ContinueOperation>(Project(new BoundContinueExpression(target, type))).TargetLabel);
        Assert.Same(target, Assert.IsAssignableFrom<GotoOperation>(Project(new BoundGotoStatement(target))).Target);
        Assert.Same(target, Assert.IsAssignableFrom<LabeledOperation>(
            Project(new BoundLabeledStatement(target, new BoundBreakStatement()))).Label);

        var condition = Assert.IsAssignableFrom<BoundExpression>(model.GetBoundNode(literal));
        var branch = Assert.IsAssignableFrom<ConditionalGotoOperation>(
            Project(new BoundConditionalGotoStatement(target, condition, false)));
        Assert.Same(target, branch.Target);
        Assert.False(branch.JumpIfTrue);
        var child = Assert.IsAssignableFrom<LiteralOperation>(branch.Condition);
        Assert.Same(branch, child.Parent);
        Assert.Equal(true, child.Value);
        Assert.Same(child, Assert.Single(branch.ChildOperations));

        var unmapped = Assert.IsAssignableFrom<ConditionalGotoOperation>(
            Project(new BoundConditionalGotoStatement(target, new BoundDefaultValueExpression(type), true)));
        Assert.True(unmapped.JumpIfTrue);
        Assert.Null(unmapped.Condition);
        Assert.Empty(unmapped.ChildOperations);
    }

    [Fact, Trait("Target", "Shared")]
    public void InterpolationTypedChildrenPreserveOrderAndOmittedClauses()
    {
        var (compilation, tree) = CreateCompilation("""
            func Message(n: int) -> string => "N=${n,4:D2}/${n}"
            """);
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();
        var operation = Assert.IsAssignableFrom<InterpolatedStringOperation>(model.GetOperation(syntax));
        var contents = operation.Contents;

        Assert.Equal(4, contents.Length);
        Assert.All(contents, part => Assert.Same(operation, part.Parent));
        Assert.Equal("N=", Assert.IsAssignableFrom<InterpolatedStringTextOperation>(contents[0]).Text);
        var formatted = Assert.IsAssignableFrom<InterpolationOperation>(contents[1]);
        Assert.Equal(4, formatted.Alignment);
        Assert.Equal("D2", formatted.Format);
        Assert.Same(formatted, formatted.Expression!.Parent);
        Assert.Same(formatted, formatted.AlignmentExpression!.Parent);
        Assert.Collection(formatted.ChildOperations,
            value => Assert.Same(formatted.Expression, value),
            width => Assert.Same(formatted.AlignmentExpression, width));

        Assert.Equal("/", Assert.IsAssignableFrom<InterpolatedStringTextOperation>(contents[2]).Text);
        var plain = Assert.IsAssignableFrom<InterpolationOperation>(contents[3]);
        Assert.Null(plain.Alignment);
        Assert.Null(plain.AlignmentExpression);
        Assert.Null(plain.Format);
        Assert.Same(plain.Expression, Assert.Single(plain.ChildOperations));
        for (var i = 0; i < contents.Length; i++)
            Assert.Same(contents[i], operation.ChildOperations[i]);
    }

    [Fact]
    public void GetOperation_InterpolatedString_ExposesContentsAndInterpolation()
    {
        const string source = """
func Message(name: string) -> string {
    return "Hello ${name,-8:}"
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var interpolatedString = tree.GetRoot()
            .DescendantNodes()
            .OfType<InterpolatedStringExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<InterpolatedStringOperation>(model.GetOperation(interpolatedString));
        operation.Kind.ShouldBe(OperationKind.InterpolatedString);
        operation.Contents.Length.ShouldBeGreaterThan(0);

        var interpolation = operation.Contents.OfType<InterpolationOperation>().Single();
        interpolation.Alignment.ShouldBe(-8);
        interpolation.AlignmentExpression.ShouldNotBeNull();
        interpolation.Format.ShouldBe(string.Empty);
        interpolation.Expression.ShouldNotBeNull();
        interpolation.Expression!.Kind.ShouldBe(OperationKind.ParameterReference);
    }

    [Fact, Trait("Target", "Shared")]
    public void OperatorOperandsHaveParentsBeforeTraversal()
    {
        var (compilation, tree) = CreateCompilation("func Negate(value: int) -> int => -(value + 1)");
        var model = compilation.GetSemanticModel(tree);
        var prefix = tree.GetRoot().DescendantNodes().OfType<PrefixOperatorExpressionSyntax>().Single();
        var unary = Assert.IsAssignableFrom<UnaryOperation>(model.GetOperation(prefix));
        var grouped = Assert.IsAssignableFrom<ParenthesizedOperation>(unary.Operand);
        Assert.Same(unary, grouped.Parent);
        var sum = Assert.IsAssignableFrom<BinaryOperation>(grouped.Operand);
        Assert.Same(grouped, sum.Parent);
        var right = Assert.IsAssignableFrom<LiteralOperation>(sum.Right);
        Assert.Same(sum, right.Parent);
        var left = Assert.IsAssignableFrom<ParameterReferenceOperation>(sum.Left);
        Assert.Same(sum, left.Parent);
        Assert.Collection(sum.ChildOperations, child => Assert.Same(left, child), child => Assert.Same(right, child));
        Assert.Same(grouped, Assert.Single(unary.ChildOperations));
        Assert.Same(sum, Assert.Single(grouped.ChildOperations));
    }

    [Fact, Trait("Target", "Shared")]
    public void OperatorProjectionWithEnclosingSyntaxDoesNotInventOperands()
    {
        var (compilation, tree) = CreateCompilation("func Negate(value: int) -> int => -(value + 1)");
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var prefix = root.DescendantNodes().OfType<PrefixOperatorExpressionSyntax>().Single();
        var infix = root.DescendantNodes().OfType<InfixOperatorExpressionSyntax>().Single();
        var unary = Assert.IsType<BoundUnaryExpression>(model.GetBoundNode(prefix));
        var binary = Assert.IsType<BoundBinaryExpression>(model.GetBoundNode(infix));
        var value = new BoundDefaultValueExpression(compilation.GetSpecialType(SpecialType.System_Int32));
        var text = compilation.GetSpecialType(SpecialType.System_String);
        BoundExpression[] expressions = [unary, binary, new BoundParenthesizedExpression(value),
            new BoundNameOfExpression(text, text), new BoundNullCoalesceExpression(value, value, value.Type!)];

        foreach (var expression in expressions)
        {
            var operation = Assert.IsAssignableFrom<Operation>(OperationFactory.Create(model, root, expression));
            Assert.Same(root, operation.Syntax);
            Assert.Empty(operation.ChildOperations);
        }
    }

    [Fact]
    public void GetOperation_NameOfExpression_ReturnsNameOfOperation()
    {
        const string source = """
let memberName = nameof(System.Console.WriteLine)
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var nameofSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<NameOfExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<NameOfOperation>(model.GetOperation(nameofSyntax));
        operation.Kind.ShouldBe(OperationKind.NameOf);
        operation.Name.ShouldBe("WriteLine");
        operation.Operand.ShouldNotBeNull();
        Assert.Same(operation, operation.Operand!.Parent);
        Assert.Same(operation.Operand, Assert.Single(operation.ChildOperations));
    }

    [Fact]
    public void GetOperation_NullCoalesceExpression_ReturnsCoalesceOperation()
    {
        const string source = """
func M(name: string?) -> string {
    return name ?? "fallback"
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var nullCoalesceSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<NullCoalesceExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<CoalesceOperation>(model.GetOperation(nullCoalesceSyntax));
        operation.Kind.ShouldBe(OperationKind.Coalesce);
        operation.Left.ShouldNotBeNull();
        operation.Left!.Kind.ShouldBe(OperationKind.ParameterReference);
        operation.Right.ShouldNotBeNull();
        operation.Right!.Kind.ShouldBe(OperationKind.Literal);
        Assert.Same(operation, operation.Left.Parent);
        Assert.Same(operation, operation.Right.Parent);
        Assert.Collection(operation.ChildOperations,
            child => Assert.Same(operation.Left, child), child => Assert.Same(operation.Right, child));
    }

    [Fact]
    public void GetOperation_WithExpression_ReturnsWithOperation()
    {
        const string source = """
record class Person(Name: string, Age: int)

let bob = Person("Bob", 30)
let updated = bob with {
    Age = 31
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var withExpressionSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<WithExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<WithOperation>(model.GetOperation(withExpressionSyntax));
        operation.Kind.ShouldBe(OperationKind.With);
        Assert.Same(operation, operation.Receiver!.Parent);
        Assert.Same(operation, Assert.Single(operation.Values).Parent);
        operation.Members.Length.ShouldBe(1);
        operation.Members[0].Name.ShouldBe("Age");
        operation.Values.Length.ShouldBe(1);
        operation.Values[0].Kind.ShouldBe(OperationKind.Literal);
        operation.ChildOperations.Length.ShouldBe(2);
    }

    [Fact]
    public void GetOperation_UnionCaseExpression_ReturnsUnionCaseOperation()
    {
        const string source = """
union Error {
    case MissingName(message: string)
}

let error: Error = MissingName("x")
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var invocationSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<UnionCaseOperation>(model.GetOperation(invocationSyntax));
        operation.Kind.ShouldBe(OperationKind.UnionCase);
        operation.UnionType.Name.ShouldBe("Error");
        operation.CaseType.Name.ShouldBe("MissingName");
        Assert.Same(operation, Assert.Single(operation.Arguments).Parent);
        Assert.Same(operation.Arguments[0], Assert.Single(operation.ChildOperations));
        operation.Constructor.ShouldNotBeNull();
        operation.Arguments.Length.ShouldBe(1);
        operation.Arguments[0].Kind.ShouldBe(OperationKind.Literal);
    }

    [Fact]
    public void GetOperation_ReturnExpression_ReturnsReturnExpressionOperation()
    {
        const string source = """
func M(name: string?) -> string {
    let value = name ?? return "fallback"
    return value
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var returnExpressionSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ReturnExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ReturnOperation>(model.GetOperation(returnExpressionSyntax));
        operation.Kind.ShouldBe(OperationKind.ReturnExpression);
        operation.ReturnedValue.ShouldNotBeNull();
        operation.ReturnedValue!.Kind.ShouldBe(OperationKind.Literal);
        operation.ChildOperations.Length.ShouldBe(1);
    }

    [Fact]
    public void GetOperation_ThrowExpression_ReturnsThrowExpressionOperation()
    {
        const string source = """
import System.*

func M(name: string?) -> string {
    return name ?? throw InvalidOperationException("missing")
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var throwExpressionSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ThrowExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ThrowOperation>(model.GetOperation(throwExpressionSyntax));
        operation.Kind.ShouldBe(OperationKind.ThrowExpression);
        operation.Exception.ShouldNotBeNull();
        operation.Exception!.Kind.ShouldBe(OperationKind.ObjectCreation);
        operation.ChildOperations.Length.ShouldBe(1);
    }

    [Fact]
    public void GetOperation_PropagationExpression_ReturnsPropagationOperation()
    {
        const string source = """
union Optional<T> {
    case Some(T)
    case None
}

func test() -> Optional<int> {
    let r = test2()?
    return .Some(r)
}

func test2() -> Optional<int> {
    return .Some(1)
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var propagateSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<PropagateExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<PropagationOperation>(model.GetOperation(propagateSyntax));
        operation.Kind.ShouldBe(OperationKind.Propagate);
        operation.Operand.ShouldNotBeNull();
        operation.Operand!.Kind.ShouldBe(OperationKind.Invocation);
        operation.ChildOperations.Length.ShouldBe(1);
    }

    [Fact]
    public void GetOperation_DereferenceExpression_ReturnsDereferenceOperation()
    {
        const string source = """
class Test {
    unsafe static func Run() -> int {
        var value = 41
        let pointer: *int = &value
        return *pointer
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var dereferenceSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<PrefixOperatorExpressionSyntax>()
            .Single(node => node.Kind == SyntaxKind.DereferenceExpression);

        var operation = Assert.IsAssignableFrom<DereferenceOperation>(model.GetOperation(dereferenceSyntax));
        operation.Kind.ShouldBe(OperationKind.Dereference);
        operation.Operand.ShouldNotBeNull();
        operation.Operand!.Kind.ShouldBe(OperationKind.LocalReference);
        operation.ChildOperations.Length.ShouldBe(1);
    }

    [Fact, Trait("Target", "Shared")]
    public void StackAllocationWithEnclosingSyntaxPreservesKindAndType()
    {
        var (compilation, tree) = CreateCompilation("let length = 2");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var element = compilation.GetSpecialType(SpecialType.System_Int32);
        var pointer = compilation.CreatePointerTypeSymbol(element);
        var allocation = new BoundStackAllocExpression(element, new BoundDefaultValueExpression(element), pointer);

        var operation = OperationFactory.Create(model, syntax, allocation);

        Assert.NotNull(operation);
        Assert.Equal(OperationKind.StackAlloc, operation.Kind);
        Assert.Same(pointer, operation.Type);
        Assert.Same(syntax, operation.Syntax);
        Assert.Empty(operation.ChildOperations);
    }

    [Fact]
    public void GetOperation_StackAllocExpression_ReturnsStackAllocOperation()
    {
        const string source = """
class Test {
    unsafe static func Run(count: int) {
        let pointer = stackalloc int[count + 1]
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var stackAllocSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<StackAllocExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<StackAllocOperation>(model.GetOperation(stackAllocSyntax));
        operation.Kind.ShouldBe(OperationKind.StackAlloc);
        operation.Type.ShouldBeAssignableTo<NamedTypeSymbol>().Name.ShouldBe("Span");
        operation.ElementType.SpecialType.ShouldBe(SpecialType.System_Int32);
        Assert.Same(operation, operation.Count.Parent);
        operation.Count.Kind.ShouldBe(OperationKind.Binary);
        operation.ChildOperations.ShouldHaveSingleItem();
    }

    [Fact]
    public void GetOperation_PointerMemberAccess_ReturnsMemberReferenceOperation()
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
        var model = compilation.GetSemanticModel(tree);
        var pointerAccessSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Single(access => access.OperatorToken.Kind == SyntaxKind.ArrowToken);

        var operation = Assert.IsAssignableFrom<MemberReferenceOperation>(model.GetOperation(pointerAccessSyntax));
        operation.Kind.ShouldBe(OperationKind.FieldReference);
        operation.Symbol.Name.ShouldBe("Value");
    }

    [Fact]
    public void GetOperation_CollectionComprehensionElement_ReturnsComprehensionOperation()
    {
        const string source = """
let numbers = [1, 2, 3, 4]
let result = [for n in numbers if n % 2 == 0 => n * n]
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var collectionSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single(collection => collection.Elements.Any(element => element is CollectionComprehensionElementSyntax));

        var collectionOperation = Assert.IsAssignableFrom<CollectionOperation>(model.GetOperation(collectionSyntax));
        var operation = Assert.IsAssignableFrom<CollectionComprehensionOperation>(
            Assert.Single(collectionOperation.ChildOperations));
        operation.Kind.ShouldBe(OperationKind.CollectionComprehension);
        Assert.Same(operation, operation.Source!.Parent);
        operation.Source!.Kind.ShouldBe(OperationKind.LocalReference);
        Assert.Same(operation, operation.Condition!.Parent);
        operation.Condition!.Kind.ShouldBe(OperationKind.Binary);
        Assert.Same(operation, operation.Selector!.Parent);
        operation.Selector!.Kind.ShouldBe(OperationKind.Binary);
        operation.IterationLocal.Name.ShouldContain("n");
        operation.ChildOperations.Length.ShouldBe(3);
    }

    [Fact]
    public void GetOperation_DictionaryExpression_ExposesEntrySpreadAndComprehension()
    {
        const string source = """
import System.Collections.Generic.*

let other: Dictionary<string, int> = ["b": 2]
let xs = [1, 2, 3]
let map = [
    "a": 1,
    ...other,
    for x in xs if x > 1 => x.ToString(): x * 10
]
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var dictionarySyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single(collection => collection.Elements.Any(element => element is DictionarySpreadElementSyntax or DictionaryComprehensionElementSyntax or SpreadElementSyntax));

        var operation = Assert.IsAssignableFrom<DictionaryOperation>(model.GetOperation(dictionarySyntax));
        operation.Kind.ShouldBe(OperationKind.Dictionary);
        operation.Elements.Length.ShouldBe(3);
        Assert.All(operation.Elements, child => Assert.Same(operation, child.Parent));

        var entry = Assert.IsAssignableFrom<DictionaryElementOperation>(operation.Elements[0]);
        entry.Kind.ShouldBe(OperationKind.DictionaryElement);
        Assert.Same(entry, entry.Key!.Parent);
        Assert.Same(entry, entry.Value!.Parent);
        entry.Key!.Kind.ShouldBe(OperationKind.Literal);
        entry.Value!.Kind.ShouldBe(OperationKind.Literal);

        var spread = Assert.IsAssignableFrom<DictionarySpreadElementOperation>(operation.Elements[1]);
        spread.Kind.ShouldBe(OperationKind.DictionarySpreadElement);
        Assert.Same(spread, spread.Expression!.Parent);
        spread.Expression!.Kind.ShouldBe(OperationKind.LocalReference);

        var comprehension = Assert.IsAssignableFrom<DictionaryComprehensionOperation>(operation.Elements[2]);
        comprehension.Kind.ShouldBe(OperationKind.DictionaryComprehension);
        Assert.Same(comprehension, comprehension.Source!.Parent);
        comprehension.Source!.Kind.ShouldBe(OperationKind.LocalReference);
        Assert.Same(comprehension, comprehension.Condition!.Parent);
        comprehension.Condition!.Kind.ShouldBe(OperationKind.Binary);
        Assert.Same(comprehension, comprehension.KeySelector!.Parent);
        comprehension.KeySelector!.Kind.ShouldBe(OperationKind.Invocation);
        Assert.Same(comprehension, comprehension.ValueSelector!.Parent);
        comprehension.ValueSelector!.Kind.ShouldBe(OperationKind.Binary);
        comprehension.KeyType.SpecialType.ShouldBe(SpecialType.System_String);
        comprehension.ValueType.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Fact]
    public void AssignmentTypedChildrenHaveParentsBeforeTraversal()
    {
        var (compilation, tree) = CreateCompilation("var value = 0\nvalue = 1");
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<AssignmentStatementSyntax>().Single();
        var operation = Assert.IsAssignableFrom<AssignmentOperation>(model.GetOperation(syntax));
        Assert.Same(operation, operation.Target!.Parent);
        Assert.Same(operation, operation.Value!.Parent);
        Assert.Same(operation.Target, operation.ChildOperations[0]);
        Assert.Same(operation.Value, operation.ChildOperations[1]);
    }

    [Fact]
    public void WithProjectionWithEnclosingSyntaxPreservesMembersWithoutInventingChildren()
    {
        var (compilation, tree) = CreateCompilation("""
            record class Person(Age: int)
            let updated = Person(30) with { Age = 31 }
            """);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var syntax = root.DescendantNodes().OfType<WithExpressionSyntax>().Single();
        var bound = Assert.IsType<BoundWithExpression>(model.GetBoundNode(syntax));
        var operation = Assert.IsAssignableFrom<WithOperation>(OperationFactory.Create(model, root, bound));
        Assert.Equal("Age", Assert.Single(operation.Members).Name);
        Assert.Null(operation.Receiver);
        Assert.Empty(operation.Values);
        Assert.Empty(operation.ChildOperations);
    }

    [Fact]
    public void InitializerExpressionCountMismatchDoesNotBorrowTheFirstEntrySpan()
    {
        var (compilation, tree) = CreateCompilation("""
            class Box { }
            let box = Box {
                1
                2
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<ObjectInitializerExpressionSyntax>().Single();
        Assert.Equal(2, syntax.Entries.Count);
        var value = new BoundDefaultValueExpression(compilation.GetSpecialType(SpecialType.System_Int32));
        var bound = new BoundObjectInitializer([new BoundObjectInitializerExpressionEntry(value)]);
        var initializer = Assert.IsAssignableFrom<ObjectInitializerOperation>(OperationFactory.Create(model, syntax, bound));
        var entry = Assert.Single(initializer.Entries);
        Assert.Same(syntax, entry.Syntax);
        Assert.Same(initializer, entry.Parent);
    }

    [Fact]
    public void InitializerExpressionUsesItsOwnSyntaxAndParentsItsValue()
    {
        var (compilation, tree) = CreateCompilation("""
            class Box { }
            let box = Box { 42 }
            """);
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var creation = Assert.IsAssignableFrom<ObjectCreationOperation>(model.GetOperation(syntax));
        var initializer = Assert.IsAssignableFrom<ObjectInitializerOperation>(creation.Initializer);
        var entry = Assert.IsAssignableFrom<ObjectInitializerExpressionEntryOperation>(Assert.Single(initializer.Entries));
        Assert.Equal(syntax.Initializer!.Entries[0].Span, entry.Syntax.Span);
        Assert.Equal(syntax.Initializer.Entries[0].Kind, entry.Syntax.Kind);
        Assert.Same(initializer, entry.Parent);
        Assert.Same(entry, entry.Expression!.Parent);
        Assert.Same(entry.Expression, Assert.Single(entry.ChildOperations));
    }

    [Fact]
    public void GetOperation_ObjectCreationInitializer_ExposesEntries()
    {
        const string source = """
class Foo {
    var Name: string = ""
}

let foo = Foo {
    Name = "updated"
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var creationSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var creation = Assert.IsAssignableFrom<ObjectCreationOperation>(model.GetOperation(creationSyntax));
        var operation = Assert.IsAssignableFrom<ObjectInitializerOperation>(creation.Initializer);
        operation.Kind.ShouldBe(OperationKind.ObjectInitializer);
        operation.Entries.Length.ShouldBe(1);

        var entry = Assert.IsAssignableFrom<ObjectInitializerAssignmentOperation>(operation.Entries[0]);
        entry.Kind.ShouldBe(OperationKind.ObjectInitializerAssignment);
        entry.Member.Name.ShouldBe("Name");
        Assert.Equal(creationSyntax.Initializer!.Entries[0].Span, entry.Syntax.Span);
        Assert.Equal(creationSyntax.Initializer.Entries[0].Kind, entry.Syntax.Kind);
        Assert.Same(creation, operation.Parent);
        Assert.Same(operation, entry.Parent);
        Assert.Same(entry, entry.Value!.Parent);
        entry.Value!.Kind.ShouldBe(OperationKind.Literal);
    }

    [Fact]
    public void GetOperation_ObjectCreation_ExposesInitializerOperation()
    {
        const string source = """
class Foo(id: int) {
    var Name: string = ""
}

let foo = Foo(1) {
    Name = "updated"
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var creationSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var operation = Assert.IsAssignableFrom<ObjectCreationOperation>(model.GetOperation(creationSyntax));
        operation.Kind.ShouldBe(OperationKind.ObjectCreation);
        var argument = Assert.Single(operation.Arguments);
        Assert.Same(operation, argument.Parent);
        var initializer = Assert.IsAssignableFrom<ObjectInitializerOperation>(operation.Initializer);
        Assert.Same(operation, initializer.Parent);
        Assert.Same(argument, operation.ChildOperations[0]);
        Assert.Same(initializer, operation.ChildOperations[1]);
    }

    [Fact]
    public void GetOperation_MethodGroupWithOverloads_DoesNotThrow()
    {
        const string source = """
class C {
    func M(value: int) -> unit {}
    func M(value: string) -> unit {}

    func Test() -> unit {
        let methodRef = M
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: GetReferencesWithRavenCore());
        var model = compilation.GetSemanticModel(tree);
        var methodIdentifier = tree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(node => node.Identifier.ValueText == "M");

        var operation = Record.Exception(() => model.GetOperation(methodIdentifier));
        operation.ShouldBeNull();

        var methodReference = Assert.IsAssignableFrom<MethodReferenceOperation>(model.GetOperation(methodIdentifier));
        methodReference.Method.Name.ShouldBe("M");
    }

    private static Raven.CodeAnalysis.MetadataReference[] GetReferencesWithRavenCore()
    {
        var corePath = Path.Combine(AppContext.BaseDirectory, "Raven.Core.dll");
        if (!File.Exists(corePath))
            return TestMetadataReferences.Default;

        return [.. TestMetadataReferences.Default, Raven.CodeAnalysis.MetadataReference.CreateFromFile(corePath)];
    }
}
