using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen.Portable;

// Discover the entire bound declaration graph before target admission. This is not
// reachability analysis: an uncalled synthesized member is still part of the contract.
internal sealed record SourceUnionDeclarationPlan(
    SourceUnionSymbol Union, ImmutableArray<SourceUnionTypeDeclaration> Types)
{
    internal static SourceUnionDeclarationPlan Create(SourceUnionSymbol union)
    {
        var types = ImmutableArray.CreateBuilder<SourceUnionTypeDeclaration>();
        var seen = new HashSet<NamedTypeSymbol>(SymbolEqualityComparer.Default);
        Add(union);
        // Parenthesized unions contain existing alternatives, not generated cases.
        // They must not invent a shared non-generic companion across carrier arities.
        if (!union.DeclaredCaseTypes.IsEmpty)
        {
            var caseOwner = union.GetMetadataCaseContainer();
            if (!SymbolEqualityComparer.Default.Equals(caseOwner, union)) Add(caseOwner);
        }
        foreach (var @case in union.DeclaredCaseTypes) Add(@case);
        return new(union, types.ToImmutable());

        void Add(NamedTypeSymbol type)
        {
            if (!seen.Add(type)) return;
            var methods = ImmutableArray.CreateBuilder<MethodSymbol>();
            var seenMethods = new HashSet<MethodSymbol>(SymbolEqualityComparer.Default);
            var members = type.GetMembers()
                .Where(m => SymbolEqualityComparer.Default.Equals(m.ContainingType, type))
                .ToImmutableArray();
            foreach (var member in members)
            {
                if (member is MethodSymbol method) AddMethod(method);
                if (member is PropertySymbol property)
                {
                    AddMethod(property.GetMethod);
                    AddMethod(property.SetMethod);
                }
            }
            var owner = type is SourceUnionCaseTypeSymbol caseType ? caseType.MetadataContainingType : type.ContainingType;
            types.Add(new(type, owner, members, methods.ToImmutable()));
            foreach (var nested in members.OfType<NamedTypeSymbol>())
            {
                // Cases are added after their physical companion, not beneath a
                // semantic generic carrier that does not own their metadata.
                if (nested is not UnionCaseTypeSymbol) Add(nested);
            }
            void AddMethod(MethodSymbol? method)
            {
                if (method is not { } present)
                    return;
                if (seenMethods.Add(present))
                    methods.Add(present);
            }
        }
    }
}

internal sealed record SourceUnionTypeDeclaration(
    NamedTypeSymbol Symbol, NamedTypeSymbol? MetadataOwner,
    ImmutableArray<Symbol> Members, ImmutableArray<MethodSymbol> Methods)
{
    internal IEnumerable<FieldSymbol> Fields => Members.OfType<FieldSymbol>();
    internal IEnumerable<PropertySymbol> Properties => Members.OfType<PropertySymbol>();
}
