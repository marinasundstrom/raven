namespace Raven.CodeAnalysis.CodeGen.Portable;

// Unported compilation/lowering adapter; declaration admission lives in the shared plan.
internal sealed partial record SourceCallablePlan
{
    internal bool TryLowerBody(Compilation compilation, Func<BoundInvocationExpression, bool> permitsConsoleWrite,
        out LinearMethodBody? body, out LinearBodyFailure? failure, EmissionCapabilities capabilities)
    {
        if (!IsSupportedBy(capabilities))
        {
            body = null;
            failure = new("target does not support declaration " + DeclarationKind + " or its signature", Syntax);
            return false;
        }
        if (Body is null)
        {
            body = null;
            failure = new("source callable body unavailable", Syntax);
            return false;
        }
        return LinearMethodBody.TryLower(Symbol, compilation.GetSemanticModel(Body.SyntaxTree), Body,
            permitsConsoleWrite, out body, out failure, capabilities, preparedBody: PreparedBody);
    }
}
