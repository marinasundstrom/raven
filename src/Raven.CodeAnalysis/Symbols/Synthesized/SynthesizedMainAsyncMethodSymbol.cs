namespace Raven.CodeAnalysis.Symbols;

sealed class SynthesizedMainAsyncMethodSymbol : SourceMethodSymbol, MethodSymbol
{
    public SynthesizedMainAsyncMethodSymbol(
        SynthesizedProgramClassSymbol type,
        Location[] location,
        SyntaxReference[] declaringSyntaxReferences,
        bool returnsInt)
        : base(
            "MainAsync",
            EntryPointSignature.ResolveAsyncReturnType(type.Services, returnsInt),
            parameters: [],
            type,
            type,
            type.ContainingNamespace,
            location,
            declaringSyntaxReferences,
            isStatic: true,
            methodKind: MethodKind.Ordinary,
            isAsync: true)
    {
        SetParameters([new SourceParameterSymbol("args", EntryPointSignature.CreateStringArrayType(type.Services), this, type, type.ContainingNamespace, location, declaringSyntaxReferences)]);
    }

    public override bool IsStatic => true;

    public override bool IsImplicitlyDeclared => true;
}
