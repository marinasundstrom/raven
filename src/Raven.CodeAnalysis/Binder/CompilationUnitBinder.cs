using System.Collections.Generic;
using System.Linq;

namespace Raven.CodeAnalysis;

internal class CompilationUnitBinder(Binder parent, SemanticModel semanticModel) : Binder(parent)
{
    public override SemanticModel SemanticModel { get; } = semanticModel;

    public override TypeSymbol? LookupType(string name)
    {
        if (base.LookupType(name) is { } type)
            return type;

        foreach (var member in BindingRuntime.SymbolLookup.GetGlobalMembersSourceFirst(name))
            if (member is TypeSymbol globalType)
                return globalType;

        return null;
    }

    public override Symbol? LookupSymbol(string name)
        => LookupSymbols(name).FirstOrDefault();

    public override IEnumerable<Symbol> LookupSymbols(string name)
    {
        foreach (var symbol in base.LookupSymbols(name))
            yield return symbol;

        foreach (var symbol in BindingRuntime.SymbolLookup.GetGlobalMembersSourceFirst(name))
            yield return symbol;
    }
}
