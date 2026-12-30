namespace Raven.CodeAnalysis.Symbols;

sealed partial class SynthesizedMainMethodSymbol : SourceMethodSymbol, SynthesizedEntryPointMethod
{

    public SynthesizedMainMethodSymbol(
        SynthesizedProgramClassSymbol type,
        Location[] location,
        SyntaxReference[] declaringSyntaxReferences,
        bool containsExecutableCode,
        bool returnsInt,
        MethodSymbol? asyncImplementation)
        : base(
            "Main",
            returnType: EntryPointSignature.ResolveReturnType(type.Services, returnsInt),
            parameters: [],
            type,
            type,
            type.ContainingNamespace,
            location,
            declaringSyntaxReferences,
            isStatic: true,
            methodKind: MethodKind.Ordinary)
    {
        AsyncImplementation = asyncImplementation;
        ContainsExecutableCode = containsExecutableCode;

        SetParameters([new SourceParameterSymbol("args", EntryPointSignature.CreateStringArrayType(type.Services), this, type, type.ContainingNamespace, location, declaringSyntaxReferences)]);
    }

    public override bool IsStatic => true;

    public override bool IsImplicitlyDeclared => true;

    public bool ContainsExecutableCode { get; }

    public MethodSymbol? AsyncImplementation { get; }
}
