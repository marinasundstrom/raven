using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitCarrierConditionalAccessExpression(BoundCarrierConditionalAccessExpression node)
    {
        if (GetCompilation().Options.MetadataImportOptions?.UseNativeMetadata != true ||
            node.CarrierKind != BoundCarrierKind.Result ||
            node.WhenPresent.Type is not INamedTypeSymbol member ||
            node.ResultType is not INamedTypeSymbol result ||
            !SymbolEqualityComparer.Default.Equals(member.OriginalDefinition, result.OriginalDefinition) ||
            !SymbolEqualityComparer.Default.Equals(member.TypeArguments[0], result.TypeArguments[0]) ||
            SymbolEqualityComparer.Default.Equals(((INamedTypeSymbol)node.Receiver.Type!).TypeArguments[1], member.TypeArguments[1]) ||
            result.TypeArguments[1].TypeKind != TypeKind.Interface)
            return base.VisitCarrierConditionalAccessExpression(node);

        var compilation = GetCompilation();
        var output = CreateTempLocal("memberOutput", member.TypeArguments[0], isMutable: true);
        BoundExpression Success() => new BoundUnionCaseExpression(result, node.ResultOkCaseType!,
            node.ResultOkCtor, [new BoundLocalAccess(output)]);

        // Each input is evaluated into its own slot. Only the successful receiver
        // branch evaluates the member (including its argument expressions).
        BoundExpression Branch(BoundExpression input, ILocalSymbol payload, BoundExpression onSuccess)
        {
            var inputType = (INamedTypeSymbol)input.Type!;
            var saved = CreateTempLocal("chainInput", inputType, isMutable: true);
            var error = CreateTempLocal("chainError", inputType.TypeArguments[1], isMutable: true);
            BoundInvocationExpression Extract(string methodName, ILocalSymbol destination)
            {
                var method = inputType.GetMembers(methodName).OfType<IMethodSymbol>()
                    .Single(m => m.Parameters is [{ RefKind: RefKind.Out }] &&
                        SymbolEqualityComparer.Default.Equals(m.Parameters[0].GetByRefElementType(), destination.Type));
                return new BoundInvocationExpression(method, [new BoundAddressOfExpression(new BoundLocalAccess(destination))],
                    new BoundLocalAccess(saved), extensionReceiver: null, requiresReceiverAddress: inputType.IsValueType);
            }

            var targetError = result.TypeArguments[1];
            var widened = ApplyConversionIfNeeded(new BoundLocalAccess(error), targetError, compilation);
            var failure = new BoundBlockExpression([
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(error, null)]),
                new BoundIfStatement(Extract("TryGetResidual", error), new BoundBlockStatement([]),
                    new BoundThrowStatement(new BoundDefaultValueExpression(compilation.UnitTypeSymbol), compilerFailure: "Invalid Result carrier")),
                new BoundExpressionStatement(new BoundUnionCaseExpression(result, node.ResultErrorCaseType!, node.ResultErrorCtor, [widened]))
            ], compilation.UnitTypeSymbol);
            return new BoundBlockExpression([
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(saved, input)]),
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(payload, null)]),
                new BoundExpressionStatement(new BoundIfExpression(Extract("TryGetOutput", payload), onSuccess, failure))
            ], compilation.UnitTypeSymbol);
        }

        return VisitExpression(Branch(node.Receiver, node.PayloadLocal, Branch(node.WhenPresent, output, Success())));
    }
}
