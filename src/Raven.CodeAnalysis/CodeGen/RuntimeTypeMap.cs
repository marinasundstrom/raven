using System;
using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal enum RuntimeTypeUsage
{
    Signature,
    MethodBody,
    CustomAttribute
}

internal sealed class RuntimeTypeMap(CodeGenerator codeGen)
{
    private readonly CodeGenerator _codeGen = codeGen ?? throw new ArgumentNullException(nameof(codeGen));

    public bool TryResolveTypeParameter(TypeParameterSymbol symbol, RuntimeTypeUsage usage, [NotNullWhen(true)] out Type? type)
    {
        ArgumentNullException.ThrowIfNull(symbol);

        return _codeGen.TryResolveRuntimeTypeParameter(symbol, usage, out type);
    }
}
