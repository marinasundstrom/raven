namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearIndexEmitter
{
    RuntimeFailureContract? FailureContract { get; }
    NamespaceSymbol FailureNamespace { get; }
    bool IndexValue(BoundExpression expression);
    bool RejectIndex(string detail, BoundExpression expression);
}
