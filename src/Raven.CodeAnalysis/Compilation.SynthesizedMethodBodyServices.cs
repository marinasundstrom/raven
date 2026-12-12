using System.Diagnostics.CodeAnalysis;
using System.Linq;

namespace Raven.CodeAnalysis;

public partial class Compilation : SynthesizedMethodBodyServices, MethodBodyFactoryServices
{
    string MethodBodyFactoryServices.RecordCloneMethodName => RuntimeRecordCloneMethodName;

    NamedTypeSymbol UnionDisplayServices.StringMemberProvider => GetPrimitiveMemberProvider(SpecialType.System_String);

    MethodSymbol UnionDisplayServices.ResolveStringConcat(BoundExpression left, BoundExpression right)
        => OverloadResolver.ResolveOverload(
            GetPrimitiveMemberProvider(SpecialType.System_String).GetMembers(nameof(string.Concat)).OfType<MethodSymbol>(),
            [new BoundArgument(left, RefKind.None, null), new BoundArgument(right, RefKind.None, null)],
            this).Method ?? throw new MissingSynthesizedRuntimeMemberException("String.Concat", 2);

    NamedTypeSymbol? RecordHashServices.RecordHashCodeType => GetTypeByMetadataName("System.HashCode");

    NamedTypeSymbol RecordEqualityServices.RequireEqualityComparerDefinition()
        => GetTypeByMetadataName("System.Collections.Generic.EqualityComparer`1")
            ?? throw new System.InvalidOperationException("Failed to resolve EqualityComparer<T>.");

    NamedTypeSymbol RecordDisplayServices.RequireRecordStringBuilder()
        => GetTypeByMetadataName("System.Text.StringBuilder")
            ?? throw new MissingSynthesizedRuntimeMemberException("System.Text.StringBuilder", 0);

    MethodSymbol? RecordDisplayServices.RecordStackCheck
        => GetTypeByMetadataName("System.Runtime.CompilerServices.RuntimeHelpers")?
            .GetMembers("EnsureSufficientExecutionStack").OfType<MethodSymbol>()
            .FirstOrDefault(static candidate => candidate.IsStatic && !candidate.IsGenericMethod && candidate.Parameters.IsEmpty);

    BoundBlockStatement? SynthesizedMethodBodyServices.CreateBody(MethodSymbol method)
        => SynthesizedMethodBodyFactory.CreateBody(this, method);

    BoundBlockStatement SynthesizedMethodBodyServices.LowerBody(MethodSymbol method, BoundBlockStatement original)
        => Lowerer.LowerBlock(method, original);

    internal bool TryGetSynthesizedMethodBody(
        MethodSymbol? method, BoundTreeView view, [NotNullWhen(true)] out BoundBlockStatement? body)
    {
        body = GetSynthesizedMethodBody(this, method, view);
        return body is not null;
    }
}
