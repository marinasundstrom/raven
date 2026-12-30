using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class PortablePreparedExpressionTests
{
    [Fact]
    [Trait("Target", "Shared")]
    public void UntypedCollectionInPreparedReturnReportsFailure()
    {
        var tree = SyntaxTree.ParseText("public static class Consumer { static func Read() -> int => 0 }");
        var compilation = Compilation.Create("UntypedReturn", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var method = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;
        var capabilities = ReflectionEmitCapabilities.Shared;
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        var prepared = new BoundBlockStatement([new BoundReturnStatement(new BoundEmptyCollectionExpression())]);
        plan = plan! with { PreparedBody = prepared };
        Assert.False(plan.TryLowerBody(compilation, _ => false, out var lowered, out var failure, capabilities));
        Assert.Null(lowered);
        Assert.Equal("lowered expression BoundEmptyCollectionExpression", failure?.Detail);
        Assert.Same(tree, failure!.Syntax.SyntaxTree);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void LocalRootedNestedTupleAssignmentSupportsBothAccessDirections()
    {
        var tree = SyntaxTree.ParseText("""
            public static class Consumer {
                static func Read() -> int {
                    var state = (left: 1, right: (first: 2, second: 3))
                    state.right.first = 38
                    return state.left + state.right.first + state.right.second
                }
            }
            """);
        var compilation = Compilation.Create("NestedTupleAssignment", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var method = (MethodSymbol)model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single())!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>());
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void GraphemeEqualityAllowsEarlyReturnOnlyInTheFirstOperand(bool inLeftOperand)
    {
        var tree = SyntaxTree.ParseText("public static class Consumer { static func Read(c: char, result: bool) -> bool => result }");
        var compilation = Compilation.Create("PreparedGrapheme", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithGraphemeChar(true));
        var model = compilation.GetSemanticModel(tree);
        var method = (MethodSymbol)model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single())!;
        var character = compilation.GetSpecialType(SpecialType.System_Char);
        var value = new BoundParameterAccess(method.Parameters[0]);
        var block = new BoundBlockExpression([
            new BoundReturnStatement(new BoundParameterAccess(method.Parameters[1])),
            new BoundExpressionStatement(value)
        ], compilation.GetSpecialType(SpecialType.System_Unit));
        Assert.True(BoundBinaryOperator.TryLookup(compilation, SyntaxKind.EqualsEqualsToken, character, character, out var equality));
        var expression = new BoundBinaryExpression(inLeftOperand ? block : value, equality, inLeftOperand ? value : block);
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsExternalValueSignatures: true, allowsExternalValueInstanceCalls: true, allowsManagedReferences: true);
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        plan = plan! with { PreparedBody = new BoundBlockStatement([new BoundReturnStatement(expression)]) };
        var admitted = plan.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities);
        Assert.Equal(inLeftOperand ? null : "value block cannot exit its enclosing expression", failure?.Detail);
        Assert.Equal(inLeftOperand, admitted);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void PreparedTupleReadRequiresAnExistingPosition(bool memberAccess, bool missing)
    {
        var tree = SyntaxTree.ParseText("""
            public static class Consumer {
                static func Read(pair: (int, int), triple: (int, int, int)) -> int => 0
            }
            """);
        var compilation = Compilation.Create("PreparedTuple", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var method = (MethodSymbol)model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single())!;
        var receiver = new BoundParameterAccess(method.Parameters[0]);
        var triple = Assert.IsAssignableFrom<TupleTypeSymbol>(method.Parameters[1].Type);
        var field = triple.TupleElements[missing ? 2 : 1];
        BoundExpression read = memberAccess ? new BoundMemberAccessExpression(receiver, field) : new BoundFieldAccess(receiver, field);
        var body = new BoundBlockStatement([new BoundReturnStatement(read)]);
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>());
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        plan = plan! with { PreparedBody = body };
        Assert.Equal(!missing, plan.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities));
        Assert.Equal(missing ? "unknown structural tuple element" : null, failure?.Detail);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void ShiftAllowsEarlyReturnOnlyBeforeTheFirstOperandIsOnTheStack(bool inLeftOperand)
    {
        var tree = SyntaxTree.ParseText("public static class Consumer { static func Read() -> int => 0 }");
        var compilation = Compilation.Create("PreparedShift", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var method = (MethodSymbol)model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single())!;
        var integer = compilation.GetSpecialType(SpecialType.System_Int32);
        var unit = compilation.GetSpecialType(SpecialType.System_Unit);
        BoundExpression Constant(int value) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, integer);
        var block = new BoundBlockExpression([
            new BoundReturnStatement(Constant(42)),
            new BoundExpressionStatement(Constant(2))
        ], unit);
        Assert.True(BoundBinaryOperator.TryLookup(compilation, SyntaxKind.LessThanLessThanToken, integer, integer, out var shift));
        var expression = new BoundBinaryExpression(inLeftOperand ? block : Constant(1), shift, inLeftOperand ? Constant(1) : block);
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>());
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        plan = plan! with { PreparedBody = new BoundBlockStatement([new BoundReturnStatement(expression)]) };

        var admitted = plan.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities);
        Assert.Equal(inLeftOperand, admitted);
        Assert.Equal(inLeftOperand ? null : "value block cannot exit its enclosing expression", failure?.Detail);
    }

    [Fact]
    public void LateLoweredArrayAssignmentValueCanReturnAtStatementBoundary()
    {
        var tree = SyntaxTree.ParseText("public static class Consumer { static func Read(values: int[]) -> int => 0 }");
        var compilation = Compilation.Create("PreparedArray", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var method = (MethodSymbol)model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single())!;
        var integer = compilation.GetSpecialType(SpecialType.System_Int32);
        var unit = compilation.GetSpecialType(SpecialType.System_Unit);
        BoundExpression Constant(int value) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, integer);
        var block = new BoundBlockExpression([
            new BoundReturnStatement(Constant(42)),
            new BoundExpressionStatement(Constant(2))
        ], unit);
        var access = new BoundArrayAccessExpression(new BoundParameterAccess(method.Parameters[0]), [Constant(0)], integer);
        var body = new BoundBlockStatement([
            new BoundExpressionStatement(new BoundArrayAssignmentExpression(access, block, unit)),
            new BoundReturnStatement(Constant(0))
        ]);
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsArrays: true);
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        plan = plan! with { PreparedBody = body };
        Assert.True(plan.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void LateLoweredValueBlocksCanReturnAtCallAndDiscardBoundaries(bool discard, bool terminalScope)
    {
        var tree = SyntaxTree.ParseText("""
            public static class Consumer {
                static func Pair(first: int, second: int) -> int => first + second
                static func Read() -> int => 0
            }
            """);
        var compilation = Compilation.Create("PreparedExpressions", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var methods = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().ToArray();
        var method = (MethodSymbol)model.GetDeclaredSymbol(methods.Single(m => m.Identifier.ValueText == "Read"))!;
        var pair = (MethodSymbol)model.GetDeclaredSymbol(methods.Single(m => m.Identifier.ValueText == "Pair"))!;
        var integer = compilation.GetSpecialType(SpecialType.System_Int32);
        var unit = compilation.GetSpecialType(SpecialType.System_Unit);
        var root = compilation.GetSpecialType(SpecialType.System_Object);
        BoundExpression Constant(int value) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, integer);
        // Runtime-await cancellation and cleanup return lowering introduce these
        // blocks after the ordinary source expression spill pass has already run.
        var block = new BoundBlockExpression([
            new BoundReturnStatement(Constant(42)),
            new BoundExpressionStatement(Constant(2))
        ], unit);
        if (terminalScope)
            block = new BoundBlockExpression([new BoundBlockStatement([new BoundReturnStatement(Constant(42))])], unit);
        BoundStatement statement = discard
            ? new BoundExpressionStatement(new BoundConversionExpression(new BoundRequiredResultExpression(block),
                root, compilation.ClassifyConversion(integer, root)))
            : new BoundReturnStatement(new BoundInvocationExpression(pair, [Constant(1), block]));
        var body = new BoundBlockStatement([statement, new BoundReturnStatement(Constant(0))]);
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsRootClassLocals: true, allowsRootClassSignatures: true, allowsExternalReferenceSignatures: true);
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        plan = plan! with { PreparedBody = body };
        Assert.True(plan.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
    }
}
