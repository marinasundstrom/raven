using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitCarrierConditionalAccessExpression(BoundCarrierConditionalAccessExpression node)
    {
        if (node.CarrierKind != BoundCarrierKind.Result ||
            node.WhenPresent.Type is not NamedTypeSymbol member ||
            node.ResultType is not NamedTypeSymbol result ||
            !SymbolEqualityComparer.Default.Equals(member.OriginalDefinition, result.OriginalDefinition) ||
            !SymbolEqualityComparer.Default.Equals(member.TypeArguments[0], result.TypeArguments[0]) ||
            SymbolEqualityComparer.Default.Equals(((NamedTypeSymbol)node.Receiver.Type!).TypeArguments[1], member.TypeArguments[1]) ||
            result.TypeArguments[1].TypeKind != TypeKind.Interface)
            return base.VisitCarrierConditionalAccessExpression(node);


        var output = CreateTempLocal("memberOutput", member.TypeArguments[0], isMutable: true);
        BoundExpression Success() => new BoundUnionCaseExpression(result, node.ResultOkCaseType!,
            node.ResultOkCtor, [new BoundLocalAccess(output)]);

        // Each input is evaluated into its own slot. Only the successful receiver
        // branch evaluates the member (including its argument expressions).
        BoundExpression Branch(BoundExpression input, LocalSymbol payload, BoundExpression onSuccess)
        {
            var inputType = (NamedTypeSymbol)input.Type!;
            var saved = CreateTempLocal("chainInput", inputType, isMutable: true);
            var error = CreateTempLocal("chainError", inputType.TypeArguments[1], isMutable: true);
            BoundInvocationExpression Extract(string methodName, LocalSymbol destination)
            {
                var method = inputType.GetMembers(methodName).OfType<MethodSymbol>()
                    .Single(m => m.Parameters is [{ RefKind: RefKind.Out }] &&
                        SymbolEqualityComparer.Default.Equals(m.Parameters[0].GetByRefElementType(), destination.Type));
                return new BoundInvocationExpression(method, [new BoundAddressOfExpression(new BoundLocalAccess(destination))],
                    new BoundLocalAccess(saved), extensionReceiver: null, requiresReceiverAddress: inputType.IsValueType);
            }

            var targetError = result.TypeArguments[1];
            var widened = ApplyConversionIfNeeded(new BoundLocalAccess(error), targetError, _context.Operators);
            var failure = new BoundBlockExpression([
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(error, null)]),
                new BoundIfStatement(Extract("TryGetResidual", error), new BoundBlockStatement([]),
                    new BoundThrowStatement(new BoundDefaultValueExpression(_context.UnitTypeSymbol), compilerFailure: "Invalid Result carrier")),
                new BoundExpressionStatement(new BoundUnionCaseExpression(result, node.ResultErrorCaseType!, node.ResultErrorCtor, [widened]))
            ], _context.UnitTypeSymbol);
            return new BoundBlockExpression([
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(saved, input)]),
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(payload, null)]),
                new BoundExpressionStatement(new BoundIfExpression(Extract("TryGetOutput", payload), onSuccess, failure))
            ], _context.UnitTypeSymbol);
        }

        return VisitExpression(Branch(node.Receiver, node.PayloadLocal, Branch(node.WhenPresent, output, Success())));
    }
}
