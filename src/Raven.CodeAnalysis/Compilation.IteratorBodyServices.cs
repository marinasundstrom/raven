using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation : IteratorLoweringServices
{
    AsyncReturnTypeServices IteratorLoweringServices.ReturnTypes => this;

    SynthesizedIteratorTypeSymbol IteratorLoweringServices.CreateIterator(MethodSymbol method, IteratorSignature signature, TypeSymbol? selfType) =>
        CreateIteratorStateMachine(method, signature.Kind, signature.ElementType, selfType);

    BinaryOperatorServices IteratorBodyServices.Operators => this;
    UseLoweringServices IteratorBodyServices.Disposal => this;
    NamedTypeSymbol? IteratorBodyServices.ResetExceptionType => GetTypeByMetadataName("System.NotSupportedException") as NamedTypeSymbol;

    BoundBlockStatement IteratorBodyServices.RewriteAwaitFor(MethodSymbol method, BoundBlockStatement body) =>
        AwaitForLowerer.Rewrite(method, body);

    IteratorMoveNextRewriter IteratorBodyServices.CreateMoveNextRewriter(SynthesizedIteratorTypeSymbol machine, SourceMethodSymbol owner) =>
        new MoveNextBuilder(this, machine, owner);

    bool IteratorBodyServices.ContainsAwait(BoundBlockStatement body) => AsyncLowerer.ContainsAwait(body);

    BoundBlockStatement IteratorBodyServices.RewriteAsync(SourceMethodSymbol method, BoundBlockStatement body) =>
        AsyncLowerer.Rewrite(method, body);

    private sealed class MoveNextBuilder(Compilation compilation, SynthesizedIteratorTypeSymbol machine, SourceMethodSymbol owner)
        : IteratorMoveNextRewriter(compilation, compilation, compilation, machine, owner)
    {
        protected override BoundExpression LowerMatchExpression(BoundMatchExpression expression) =>
            Lowerer.LowerExpression(owner, expression);

        protected override BoundStatement LowerMatchStatement(BoundMatchStatement statement) =>
            Lowerer.LowerStatement(owner, statement);
    }
}
