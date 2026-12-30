namespace Raven.CodeAnalysis.CodeGen.Portable;

// Recheck admission because a plan may have been collected without a target.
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
        if (Body is not { SyntaxTree: { } tree } source || !compilation.TryGetSemanticModel(tree, out var model))
        {
            body = null;
            failure = new("source callable body unavailable", Syntax);
            return false;
        }
        return LinearMethodBody.TryLower(Symbol, model, source,
            permitsConsoleWrite, out body, out failure, capabilities, preparedBody: PreparedBody);
    }
}
