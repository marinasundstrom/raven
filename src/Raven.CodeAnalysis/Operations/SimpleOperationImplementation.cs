using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

/// <summary>
/// Represents a basic operation with children derived from syntax nodes.
/// </summary>
internal sealed class SimpleOperationImplementation(
    SemanticModel semanticModel,
    OperationKind kind,
    SyntaxNode syntax,
    TypeSymbol? type,
    bool isImplicit)
    : OperationBase(semanticModel, kind, syntax, type, isImplicit)
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}
