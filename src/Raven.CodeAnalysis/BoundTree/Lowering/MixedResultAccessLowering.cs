using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly struct MixedResultAccessLowering(PropagationInitializerServices services,
    BoundCarrierConditionalAccessExpression node, NamedTypeSymbol result)
{
    internal static BoundExpression? Rewrite(BoundCarrierConditionalAccessExpression node, PropagationInitializerServices services)
    {
        // Only a flattened chain has the member's output and a different input error.
        var comparer = SymbolEqualityComparer.Default;
        if (node.Receiver.Type is not NamedTypeSymbol { TypeArguments.Length: 2 } receiver ||
            node.WhenPresent.Type is not NamedTypeSymbol { TypeArguments.Length: 2 } member ||
            node.ResultType is not NamedTypeSymbol { TypeArguments.Length: 2 } result ||
            !comparer.Equals(member.OriginalDefinition, result.OriginalDefinition) ||
            !comparer.Equals(member.TypeArguments[0], result.TypeArguments[0]) ||
            comparer.Equals(receiver.TypeArguments[1], member.TypeArguments[1]) ||
            result.TypeArguments[1].TypeKind != TypeKind.Interface)
            return null;

        var lowering = new MixedResultAccessLowering(services, node, result);
        var output = services.CreateLocal("memberOutput", member.TypeArguments[0], isMutable: true);
        var success = new BoundUnionCaseExpression(result, node.ResultOkCaseType!, node.ResultOkCtor, [new BoundLocalAccess(output)]);
        var continuation = lowering.Branch(node.WhenPresent, member, output, success);
        return lowering.Branch(node.Receiver, receiver, node.PayloadLocal, continuation);
    }

    // Save each input once. Only a successful receiver evaluates the member and its arguments.
    private BoundExpression Branch(BoundExpression input, NamedTypeSymbol inputType, LocalSymbol payload, BoundExpression onSuccess)
    {
        var saved = services.CreateLocal("chainInput", inputType, isMutable: true);
        var error = services.CreateLocal("chainError", inputType.TypeArguments[1], isMutable: true);
        var widened = services.ConvertIfNeeded(new BoundLocalAccess(error), result.TypeArguments[1]);
        var failure = new BoundBlockExpression([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(error, null)]),
            new BoundIfStatement(Extract(inputType, saved, "TryGetResidual", error), new BoundBlockStatement([]),
                new BoundThrowStatement(new BoundDefaultValueExpression(services.UnitType), compilerFailure: "Invalid Result carrier")),
            new BoundExpressionStatement(new BoundUnionCaseExpression(result, node.ResultErrorCaseType!, node.ResultErrorCtor, [widened]))
        ], services.UnitType);
        return new BoundBlockExpression([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(saved, input)]),
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(payload, null)]),
            new BoundExpressionStatement(new BoundIfExpression(Extract(inputType, saved, "TryGetOutput", payload), onSuccess, failure))
        ], services.UnitType);
    }

    private static BoundInvocationExpression Extract(NamedTypeSymbol inputType, LocalSymbol saved, string name, LocalSymbol destination)
    {
        MethodSymbol? match = null;
        foreach (var member in inputType.GetMembers(name))
        {
            if (member is not MethodSymbol { IsStatic: false, Parameters: [{ RefKind: RefKind.Out } parameter] } method ||
                !SymbolEqualityComparer.Default.Equals(parameter.GetByRefElementType(), destination.Type))
                continue;
            if (match is not null)
                throw new InvalidOperationException($"Ambiguous Result accessor {name}.");
            match = method;
        }

        return new BoundInvocationExpression(match ?? throw new InvalidOperationException($"Missing Result accessor {name}."),
            [new BoundAddressOfExpression(new BoundLocalAccess(destination))],
            new BoundLocalAccess(saved), extensionReceiver: null, requiresReceiverAddress: inputType.IsValueType);
    }
}
