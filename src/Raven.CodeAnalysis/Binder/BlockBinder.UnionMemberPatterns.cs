using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : NominalPatternDispatchServices
{
    UnionCasePatternServices NominalPatternDispatchServices.UnionCases => this;

    Symbol? NominalPatternDispatchServices.ContainingSymbol => _containingSymbol;

    TypeSymbol NominalPatternDispatchServices.ObjectType => Compilation.GetSpecialType(SpecialType.System_Object);

    BoundExpression NominalPatternDispatchServices.BindType(TypeSyntax syntax)
        => BindTypeSyntaxAsExpression(syntax);

    bool NominalPatternDispatchServices.HasCase(string name, int? arity)
        => HasUnionCase(name, arity);

    IEnumerable<NamedTypeSymbol> UnionMemberLookupServices.Candidates(string name)
        => LookupNamedTypeCandidates(name);

    TypeSymbol UnionMemberLookupServices.ResolveMemberType(TypeSyntax syntax)
    {
        // A namespace can qualify a type but cannot itself be a pattern type.
        var expression = BindTypeSyntaxAsExpression(syntax);
        return expression.Type is { } type
            ? EnsureTypeAccessible(type, syntax.GetLocation())
            : BindTypeSyntaxAndReport(syntax);
    }
}
