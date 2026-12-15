using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface NominalPatternDispatchServices : NominalPatternServices, PositionalPatternServices, UnionMemberLookupServices
{
    UnionCasePatternServices UnionCases { get; }
    Symbol? ContainingSymbol { get; }
    TypeSymbol ObjectType { get; }
    BoundExpression BindType(TypeSyntax syntax);
    bool HasCase(string name, int? arity);
}

internal static class NominalPatternDispatch
{
    internal static BoundPattern Bind(NominalPatternDispatchServices services, DiagnosticBag diagnostics,
        NominalDeconstructionPatternSyntax syntax, TypeSymbol? input)
    {
        var lookup = input?.GetNonNullableType();
        var union = lookup?.TryGetUnion() ?? lookup?.TryGetUnionCase()?.Union;
        var declaredCase = false;
        if (GetHead(services, syntax.Type) is { } head)
        {
            var name = head.Identifier.ValueText;
            var qualifier = head.Qualifier;
            var canUseCase = qualifier is not null || services.HasCase(name, UnionPatternTargets.GetTypeArgumentCount(syntax.Type)) ||
                UnionPatternTargets.IsContainingCase(services.ContainingSymbol, input, name);
            var nameLocation = head.Identifier.GetLocation();
            if (!canUseCase && IsDeclaredCase(union, name))
            {
                diagnostics.ReportTheNameDoesNotExistInTheCurrentContext(name, nameLocation);
                return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.NotFound);
            }

            var location = syntax.ArgumentList.GetLocation();
            if (canUseCase && UnionCasePatternBinding.TryBind(services.UnionCases, diagnostics, name, qualifier,
                input, [], syntax.Designation, nameLocation, location, false, syntax) is { } variant)
                return variant;

            if (SealedCasePatternBinding.TryBind(services, diagnostics, name, qualifier, input, nameLocation,
                location, syntax.Designation, ImmutableArray<PatternSyntax>.Empty, syntax) is { } sealedCase)
                return sealedCase;

            declaredCase = canUseCase && union is not null && (qualifier is null || UnionPatternTargets.SameMember(qualifier, union)) &&
                IsDeclaredCase(union, name);
        }

        if (!declaredCase && input is not null && union is not null &&
            UnionMemberPatternBinding.Resolve(services, syntax.Type, input) is { } target)
        {
            var member = target.Member;
            if (member.TryGetUnionCase() is { ConstructorParameters.Length: 0 } && UnionPatternTargets.SameMember(input, member))
            {
                var designator = services.BindDesignation(syntax.Designation, member) ?? new BoundDiscardDesignator(member);
                return new BoundDeclarationPattern(member, designator);
            }

            var inner = NominalPatternBinding.Bind(services, diagnostics, syntax, input, member);
            return new BoundUnionMemberPattern(input, member, target.Accessor, inner);
        }

        var type = services.BindType(syntax.Type).Type ?? services.ErrorType;
        return NominalPatternBinding.Bind(services, diagnostics, syntax, input ?? services.ObjectType, type);
    }

    private readonly record struct Head(SyntaxToken Identifier, TypeSymbol? Qualifier);

    private static Head? GetHead(NominalPatternDispatchServices services, TypeSyntax syntax)
    {
        TypeSymbol? qualifier = null;
        if (syntax is QualifiedNameSyntax qualified)
        {
            // A namespace can qualify an ordinary type, but cannot select a case.
            if (services.BindType(qualified.Left) is not BoundTypeExpression type)
                return null;
            qualifier = type.TypeSymbol;
            syntax = qualified.Right;
        }

        if (syntax is not SimpleNameSyntax simple || string.IsNullOrEmpty(simple.Identifier.ValueText))
            return null;
        return new Head(simple.Identifier, qualifier);
    }

    private static bool IsDeclaredCase(UnionSymbol? union, string name)
    {
        if (union is null)
            return false;

        var cases = union.DeclaredCaseTypes;
        if (!cases.IsDefaultOrEmpty)
        {
            foreach (var candidate in cases)
            {
                if (string.Equals(candidate.Name, name, StringComparison.Ordinal))
                    return true;
            }
        }

        return false;
    }
}
