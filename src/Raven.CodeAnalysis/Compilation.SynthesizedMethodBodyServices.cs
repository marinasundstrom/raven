using System.Diagnostics.CodeAnalysis;

namespace Raven.CodeAnalysis;

public partial class Compilation : SynthesizedMethodBodyServices, RecordHashServices, RecordEqualityServices
{
    NamedTypeSymbol? RecordHashServices.RecordHashCodeType => GetTypeByMetadataName("System.HashCode");

    NamedTypeSymbol RecordEqualityServices.RequireEqualityComparerDefinition()
        => GetTypeByMetadataName("System.Collections.Generic.EqualityComparer`1")
            ?? throw new System.InvalidOperationException("Failed to resolve EqualityComparer<T>.");

    BoundBlockStatement? SynthesizedMethodBodyServices.CreateBody(MethodSymbol method)
        => SynthesizedMethodBodyFactory.TryCreate(this, method, out var body) ? body : null;

    BoundBlockStatement SynthesizedMethodBodyServices.LowerBody(MethodSymbol method, BoundBlockStatement original)
        => Lowerer.LowerBlock(method, original);

    internal bool TryGetSynthesizedMethodBody(
        MethodSymbol? method, BoundTreeView view, [NotNullWhen(true)] out BoundBlockStatement? body)
    {
        body = GetSynthesizedMethodBody(this, method, view);
        return body is not null;
    }
}
