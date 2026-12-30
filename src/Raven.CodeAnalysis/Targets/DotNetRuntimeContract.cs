using System.Linq;

namespace Raven.CodeAnalysis.Targets;

internal sealed partial class DotNetRuntimeContract(CompilationOptions options) : CliRuntimeContract(options)
{
    internal override bool PreservesSequenceSlice(NamedTypeSymbol definition) =>
        definition.ToFullyQualifiedMetadataName() is "System.Collections.Generic.List`1" or
            "System.Collections.Immutable.ImmutableList`1" or "System.Collections.Immutable.ImmutableArray`1";

    internal override bool UsesDictionaryFactory(NamedTypeSymbol target) =>
        target.OriginalDefinition?.ToFullyQualifiedMetadataName() == "System.Collections.Immutable.ImmutableDictionary`2";

    internal override bool IsFormattableInterpolationTarget(TypeSymbol? type) =>
        type?.GetNonNullableType() is NamedTypeSymbol { Name: "FormattableString" or "IFormattable", Arity: 0 } named &&
        named.ToFullyQualifiedMetadataName() is "System.FormattableString" or "System.IFormattable";

    internal override bool IsInterpolationHandler(TypeSymbol? type) => (type is Symbols.RefTypeSymbol reference ? reference.ElementType : type) is NamedTypeSymbol named &&
        named.GetAttributes().Any(attribute => attribute.AttributeClass.ToFullyQualifiedMetadataName() ==
            "System.Runtime.CompilerServices.InterpolatedStringHandlerAttribute");

    protected override string ArraySliceMethodName => "GetSubArray";

    // Controlled callers still use the historical probe-core trigger without
    // selecting NeoCLR. Preserve that transport ABI without enabling native Self.
    internal override string TupleTypeName => NeoClrCliCompatibility.UsesLegacyContract(Options)
        ? "System.Tuple" : "System.ValueTuple";

    internal override string AsyncStateMachineTypeName => NeoClrCliCompatibility.UsesLegacyContract(Options)
        ? "System.Runtime.CompilerServices.AsyncStateMachine" : base.AsyncStateMachineTypeName;

    internal override string UnionInterfaceTypeName => NeoClrCliCompatibility.UsesLegacyContract(Options)
        ? "System.Runtime.CompilerServices.UnionValue" : base.UnionInterfaceTypeName;

    internal override bool UsesInhabitedDelegateResults => NeoClrCliCompatibility.UsesLegacyContract(Options);
    internal override bool HasNativeSelfContract => false;

    protected override string? GetPlatformConfigurationError()
        => Options.RuntimeSelfTypeContract is not null
            ? "native Self requires TargetPlatform.NeoCLR; it is not supported by the .NET target"
            : null;
}
