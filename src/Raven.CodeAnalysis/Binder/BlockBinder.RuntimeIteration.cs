namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    private static readonly DiagnosticDescriptor s_invalidRuntimeIterationContract = DiagnosticDescriptor.Create(
        "RAVT001", "Invalid runtime iteration contract", "", "",
        "Runtime iteration contract '{0}' cannot be used: {1}.", "compiler", DiagnosticSeverity.Error, true);
}
