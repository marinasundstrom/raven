using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    private static readonly DiagnosticDescriptor s_invalidRuntimeIterationContract = DiagnosticDescriptor.Create(
        "RAVT001", "Invalid runtime iteration contract", "", "",
        "Runtime iteration contract '{0}' cannot be used: {1}.", "compiler", DiagnosticSeverity.Error, true);

    protected virtual ForIterationInfo ClassifyIteration(BoundExpression collection, ExpressionSyntax syntax, bool asynchronous)
    {
        var type = collection.Type;
        if (type?.ContainsErrorType() == true)
            return ForIterationInfo.ForNonGeneric(AsyncReturns.ErrorTypeSymbol);

        if (!asynchronous)
        {
            if (collection is BoundRangeExpression range)
                return ClassifyRangeIteration(range, syntax);
            if (type is ArrayTypeSymbol array)
                return ForIterationInfo.ForArray(array);
        }

        if (AsyncReturns.RuntimeIterationContract is { } contract && (!asynchronous || contract.Async is not null))
        {
            var (iteration, reason) = FindTargetIteration(type, contract, asynchronous);
            if (iteration is not null)
                return iteration;
            var name = asynchronous ? contract.Async!.IterableTypeName : contract.IterableTypeName;
            _diagnostics.Report(Diagnostic.Create(s_invalidRuntimeIterationContract, syntax.GetLocation(), name, reason));
        }
        else
        {
            if (type is not null && FindDotNetEnumerator(type, asynchronous) is { } iteration)
                return iteration;
            ReportCannotConvertFromTypeToType(type ?? AsyncReturns.ErrorTypeSymbol,
                ExpectedEnumerable(asynchronous), syntax.GetLocation());
        }
        return ForIterationInfo.ForNonGeneric(AsyncReturns.ErrorTypeSymbol);
    }

    // Async delegation can still consume a synchronous sequence. Probe without reporting.
    protected virtual ForIterationInfo? FindAsyncIteration(TypeSymbol type)
        => AsyncReturns.RuntimeIterationContract is { Async: not null } contract
            ? FindTargetIteration(type, contract, true).Iteration
            : FindDotNetEnumerator(type, true);

    private TypeSymbol ExpectedEnumerable(bool asynchronous)
    {
        if (!asynchronous)
            return AsyncReturns.GetSpecialType(SpecialType.System_Collections_IEnumerable);
        var definition = AsyncReturns.GetTypeByMetadataName("System.Collections.Generic.IAsyncEnumerable`1");
        return definition?.Construct(AsyncReturns.GetSpecialType(SpecialType.System_Object)) ?? AsyncReturns.ErrorTypeSymbol;
    }
}
