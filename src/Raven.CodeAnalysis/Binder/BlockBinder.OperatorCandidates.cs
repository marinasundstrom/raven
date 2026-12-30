using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

partial class BlockBinder : OperatorCandidateServices
{
    IEnumerable<MethodSymbol> OperatorCandidateServices.Constrained(string name, TypeParameterSymbol operand) =>
        new SymbolQuery(name, operand, IsStatic: true).LookupMethods(this);

    IEnumerable<MethodSymbol> OperatorCandidateServices.Extensions(string name, TypeSymbol operand) =>
        LookupExtensionStaticMethods(name, operand);

    ImmutableArray<MethodSymbol> OperatorCandidateServices.Accessible(ImmutableArray<MethodSymbol> methods, Location? location) =>
        GetAccessibleMethods(methods, location ?? Location.None, reportIfInaccessible: true);
}
