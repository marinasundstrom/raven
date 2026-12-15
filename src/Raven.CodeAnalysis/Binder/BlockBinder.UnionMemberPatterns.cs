using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : UnionMemberLookupServices
{
    IEnumerable<NamedTypeSymbol> UnionMemberLookupServices.Candidates(string name)
        => LookupNamedTypeCandidates(name);

    TypeSymbol UnionMemberLookupServices.ResolveMemberType(TypeSyntax syntax)
        => EnsureTypeAccessible(BindTypeSyntaxAsExpression(syntax).Type, syntax.GetLocation());
}
