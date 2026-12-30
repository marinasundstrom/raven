namespace Raven.CodeAnalysis.Targets;

// Shared neoCLR semantic policy for the CLI bridge and bounded native metadata path.
// Broader native marker, type-handle and representation contracts remain incremental.
internal sealed partial class NeoClrCliRuntimeContract(CompilationOptions options) : CliRuntimeContract(options)
{
    protected override string ArraySliceMethodName => "GetSlice";

    protected override bool IsArraySliceResultType(TypeSymbol resultType, TypeSymbol elementType)
        => resultType is NamedTypeSymbol { IsRefLikeType: true, Arity: 1 } view &&
           view.OriginalDefinition.ToFullyQualifiedMetadataName() == "System.Span`1" &&
           SymbolEqualityComparer.Default.Equals(view.TypeArguments[0], elementType);

    internal override string UnionInterfaceTypeName => "System.Runtime.CompilerServices.UnionValue";
    internal override string AsyncStateMachineTypeName => "System.Runtime.CompilerServices.AsyncStateMachine";
    internal override string RecordEquatableTypeName => "System.EquatableTo`1";
    internal override string NeverMetadataName => "System.Never";
    internal override string NeverAssemblyName => PreferredSpecialTypeAssemblyName;
    internal override string TupleTypeName => "System.Tuple";
    internal override bool UsesStructuralTuples => true;
    internal override bool UsesModuleDeclarations => true;

    internal override bool UsesStructuralFunctions => true;
    internal override bool UsesStructuralCompositions => true;
    internal override bool UsesInhabitedDelegateResults => true;
    internal override bool HasNativeSelfContract => Options.RuntimeSelfTypeContract is not null;

    internal override bool AllowsSourceUnit => true;
    internal override bool UsesNativeNamespaceMemberIdentity => true;
    internal override bool UsesSourceObjectRoot => Options.MetadataImportOptions?.UseSourceObjectRoot == true;

    internal override bool UsesSelectedObjectRoot => UsesSourceObjectRoot || Options.MetadataImportOptions?.ObjectAssemblyName is not null;

    protected override string? GetPlatformConfigurationError()
        => NeoClrCliProfile.GetConfigurationError(Options);
}
