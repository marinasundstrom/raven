using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface UnionMemberLookupServices
{
    IEnumerable<NamedTypeSymbol> Candidates(string name);
    TypeSymbol ResolveMemberType(TypeSyntax syntax);
}

internal readonly record struct UnionMemberTarget(TypeSymbol Member, MethodSymbol Accessor);

internal static class UnionMemberPatternBinding
{
    internal static UnionMemberTarget? Resolve(UnionMemberLookupServices services, TypeSyntax syntax, TypeSymbol input)
    {
        var lookup = input.GetNonNullableType();
        var union = lookup.TryGetUnion() ?? lookup.TryGetUnionCase()?.Union;
        if (union is null)
            return null;

        var members = union.MemberTypes;
        if (members.IsDefaultOrEmpty)
            return null;

        if (syntax is IdentifierNameSyntax identifier &&
            Infer(members, services.Candidates(identifier.Identifier.ValueText)) is { } inferred &&
            UnionPatternAccessors.ForBinding(lookup, union, inferred) is { } accessor)
            return new UnionMemberTarget(inferred, accessor);

        var resolved = services.ResolveMemberType(syntax);
        if (resolved.TypeKind == TypeKind.Error)
            return null;

        foreach (var member in members)
        {
            if (!UnionPatternTargets.SameMember(member, resolved))
                continue;

            var method = UnionPatternAccessors.ForBinding(lookup, union, member);
            return method is null ? null : new UnionMemberTarget(member, method);
        }

        return null;
    }

    private static TypeSymbol? Infer(ImmutableArray<TypeSymbol> members, IEnumerable<NamedTypeSymbol> candidates)
    {
        // Count matching member slots, not the number of ways their definitions are in scope.
        var index = -1;
        foreach (var candidate in candidates)
        {
            var definition = candidate.OriginalDefinition ?? candidate;
            for (var i = 0; i < members.Length; i++)
            {
                var member = members[i];
                if (i == index || !SymbolEqualityComparer.Default.Equals(member.OriginalDefinition ?? member, definition))
                    continue;

                if (index >= 0)
                    return null;
                index = i;
            }
        }

        return index < 0 ? null : members[index];
    }

    internal static BoundPattern? TryBindMember(PositionalPatternServices services, DiagnosticBag diagnostics,
        MemberPatternSyntax syntax, TypeSymbol input, ImmutableArray<PatternSyntax> arguments)
    {
        var union = input.GetNonNullableType().TryGetUnion();
        if (union is null || !union.DeclaredCaseTypes.IsDefaultOrEmpty)
            return null;

        var members = union.MemberTypes;
        if (members.IsDefaultOrEmpty)
            return null;

        var name = syntax.Path.Identifier.ValueText;
        NamedTypeSymbol? selected = null;
        foreach (var candidate in members)
        {
            if (candidate is not NamedTypeSymbol named || !string.Equals(named.Name, name, StringComparison.Ordinal))
                continue;

            if (selected is not null)
                return null;
            selected = named;
        }

        if (selected is null || UnionPatternAccessors.ForBinding(input, union, selected) is not { } accessor)
            return null;

        BoundPattern inner;
        if (syntax.ArgumentList is null)
        {
            var designator = services.BindDesignation(syntax.Designation, selected) ?? new BoundDiscardDesignator(selected);
            inner = new BoundDeclarationPattern(selected, designator);
        }
        else if (services.FindMethod(selected, arguments.Length) is { } method)
        {
            inner = PositionalPatternBinding.BindArguments(services, arguments, method, selected, null, syntax.Designation);
        }
        else
        {
            diagnostics.ReportNominalDeconstructionPatternRequiresDeconstructableType(
                selected.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
            return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.NotFound);
        }

        return new BoundUnionMemberPattern(input, selected, accessor, inner);
    }
}
