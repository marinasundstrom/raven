using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract TypeSymbol? GetSequenceInputElementType(TypeSymbol input);

    protected abstract TypeSymbol GetSequencePatternElementType(TypeSymbol valueType, TypeSymbol elementType,
        ImmutableArray<int> elementWidths, ImmutableArray<BoundPositionalPattern.SequenceElementKind> elementKinds,
        int restIndex, int elementIndex);

    private void EnsureMatchArmPatternValid(TypeSymbol input, PatternSyntax syntax, BoundPattern pattern)
    {
        while (syntax is ParenthesizedPatternSyntax parenthesized)
            syntax = parenthesized.Pattern;

        switch (pattern)
        {
            case BoundGuardedPattern guarded:
                EnsureMatchArmPatternValid(input, syntax is GuardedPatternSyntax guard ? guard.Pattern : syntax, guarded.Pattern);
                break;
            case BoundDeclarationPattern declaration:
                ValidateValuePattern(input, syntax, declaration.DeclaredType);
                break;
            case BoundConstantPattern constant:
                if (constant.Expression is null && constant.ConstantValue is null && !CanBeNull(input))
                    ReportInvalidPattern(input, "null", syntax);
                else if (constant.LiteralType is { } literal)
                    ValidateValuePattern(input, syntax, literal.UnderlyingType, literal);
                else if (constant.Expression?.Type is { } valueType)
                    ValidateValuePattern(input, syntax, valueType);
                break;
            case BoundUnionMemberPattern member:
                EnsureMatchArmPatternValid(member.MemberType, syntax, member.Pattern);
                break;
            case BoundCasePattern specific:
                ValidateCasePattern(input, syntax, specific);
                break;
            case BoundDeconstructPattern deconstruct:
                if (ValidateRecursivePattern(input, syntax, deconstruct.NarrowedType ?? deconstruct.ReceiverType) &&
                    syntax is NominalDeconstructionPatternSyntax nominal)
                {
                    var parameters = deconstruct.DeconstructMethod.Parameters;
                    var arguments = nominal.ArgumentList.Arguments;
                    var count = Math.Min(arguments.Count, Math.Min(parameters.Length, deconstruct.Arguments.Length));
                    for (var i = 0; i < count; i++)
                        EnsureMatchArmPatternValid(parameters[i].Type, arguments[i].Pattern, deconstruct.Arguments[i]);
                }
                break;
            case BoundPropertyPattern property:
                if (ValidateRecursivePattern(input, syntax, property.NarrowedType ?? property.ReceiverType) &&
                    syntax is PropertyPatternSyntax propertySyntax)
                {
                    var properties = propertySyntax.PropertyPatternClause.Properties;
                    var count = Math.Min(properties.Count, property.Properties.Length);
                    for (var i = 0; i < count; i++)
                    {
                        var child = property.Properties[i];
                        EnsureMatchArmPatternValid(child.Type, properties[i].Pattern, child.Pattern);
                    }
                }
                break;
            case BoundDictionaryPattern dictionary when syntax is DictionaryPatternSyntax keyed:
                if (dictionary.ValueType.TypeKind != TypeKind.Error)
                {
                    var entries = keyed.Entries;
                    var count = Math.Min(entries.Count, dictionary.Entries.Length);
                    for (var i = 0; i < count; i++)
                        EnsureMatchArmPatternValid(dictionary.ValueType, entries[i].Pattern, dictionary.Entries[i].Pattern);
                }
                break;
            case BoundBinaryPattern binary when syntax is BinaryPatternSyntax pair:
                EnsureMatchArmPatternValid(input, pair.Left, binary.Left);
                EnsureMatchArmPatternValid(input, pair.Right, binary.Right);
                break;
            case BoundNotPattern negated when syntax is UnaryPatternSyntax unary:
                EnsureMatchArmPatternValid(input, unary.Pattern, negated.Pattern);
                break;
            case BoundPositionalPattern positional:
                ValidatePositionalPattern(input, syntax, positional);
                break;
        }
    }

    private void ValidateValuePattern(TypeSymbol input, PatternSyntax syntax, TypeSymbol value, LiteralTypeSymbol? literal = null)
    {
        var type = UnwrapAlias(value);
        if (type.TypeKind == TypeKind.Error || (type is NullTypeSymbol ? CanBeNull(input) : PatternCanMatch(input, type)))
            return;

        // A bare null may also parse as a declaration type.
        if (type is NullTypeSymbol)
            ReportInvalidPattern(input, "null", syntax);
        else
            ReportInvalidPattern(input, GetMatchPatternDisplay(literal ?? type),
                syntax is DeclarationPatternSyntax declaration ? declaration.Type : syntax);
    }

    private void ValidateCasePattern(TypeSymbol input, PatternSyntax syntax, BoundCasePattern pattern)
    {
        var type = input.GetNonNullableType();
        var union = type.TryGetUnion() ?? type.TryGetUnionCase()?.Union;
        var symbol = pattern.CaseSymbol;
        if (union is null || !UnionPatternTargets.SameCarrier(UnwrapAlias(union), UnwrapAlias(symbol.Union)))
        {
            ReportInvalidPattern(input, $"for case '{symbol.Name}'", syntax);
            return;
        }

        if (syntax is MemberPatternSyntax { ArgumentList: { } list })
        {
            var parameters = symbol.ConstructorParameters;
            var arguments = list.Arguments;
            var count = Math.Min(arguments.Count, Math.Min(parameters.Length, pattern.Arguments.Length));
            for (var i = 0; i < count; i++)
                EnsureMatchArmPatternValid(parameters[i].Type, arguments[i], pattern.Arguments[i]);
        }
    }

    private void ValidatePositionalPattern(TypeSymbol input, PatternSyntax syntax, BoundPositionalPattern pattern)
    {
        var elements = pattern.Elements;
        if (syntax is SequencePatternSyntax sequence)
        {
            if (GetSequenceInputElementType(input) is not { } item)
                return;
            var parts = sequence.Elements;
            var count = Math.Min(elements.Length, parts.Count);
            for (var i = 0; i < count; i++)
            {
                var expected = GetSequencePatternElementType(input, item, pattern.ElementWidths,
                    pattern.ElementKinds, pattern.RestIndex, i);
                EnsureMatchArmPatternValid(expected, parts[i].Pattern, elements[i]);
            }
            return;
        }

        var type = UnwrapAlias(pattern.Type);
        if (type.TypeKind == TypeKind.Error)
            return;
        if (!PatternCanMatch(input, type))
        {
            ReportInvalidPattern(input, GetMatchPatternDisplay(type), syntax);
            return;
        }
        if (syntax is PositionalPatternSyntax tuple)
        {
            var types = GetTupleElementTypes(input);
            if (types.IsEmpty)
                types = GetTupleElementTypes(type);

            var parts = tuple.Elements;
            var count = Math.Min(elements.Length, parts.Count);
            for (var i = 0; i < count; i++)
                EnsureMatchArmPatternValid(i < types.Length ? types[i] : elements[i].Type, parts[i].Pattern, elements[i]);
        }
    }

    private bool ValidateRecursivePattern(TypeSymbol input, PatternSyntax syntax, TypeSymbol value)
    {
        var type = UnwrapAlias(value);
        if (type.TypeKind != TypeKind.Error && PatternCanMatch(input, type))
            return true;

        var explicitType = syntax switch
        {
            NominalDeconstructionPatternSyntax nominal => nominal.Type,
            PropertyPatternSyntax property => property.Type,
            _ => null
        };
        if (type.TypeKind == TypeKind.Error && explicitType is null)
            return true;

        var display = type.TypeKind == TypeKind.Error ? $"for type '{explicitType}'" : GetMatchPatternDisplay(type);
        ReportInvalidPattern(input, display, (SyntaxNode?)explicitType ?? syntax);
        return false;
    }

    private void ReportInvalidPattern(TypeSymbol input, string display, SyntaxNode syntax) =>
        _diagnostics.ReportMatchExpressionArmPatternInvalid(display,
            input.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());

    private static string GetMatchPatternDisplay(TypeSymbol patternType)
        => patternType switch
        {
            LiteralTypeSymbol literal => literal.Name,
            _ => $"for type '{patternType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat)}'"
        };

    protected bool PatternCanMatch(TypeSymbol scrutineeType, TypeSymbol patternType)
    {
        scrutineeType = UnwrapAlias(scrutineeType);
        patternType = UnwrapAlias(patternType);

        if (ReferenceEquals(scrutineeType, patternType) || scrutineeType.TypeKind == TypeKind.Error || patternType.TypeKind == TypeKind.Error)
            return true;

        if (TypeCoverageHelper.CanTypeParameterMatchPattern(scrutineeType, patternType))
            return true;

        if (patternType is NullTypeSymbol)
            return CanBeNull(scrutineeType);

        var nonNullableScrutineeType = scrutineeType.GetNonNullableType();
        if (!SymbolEqualityComparer.Default.Equals(nonNullableScrutineeType, scrutineeType) &&
            PatternCanMatch(nonNullableScrutineeType, patternType))
        {
            return true;
        }

        if (scrutineeType.TryGetUnion() is { } nominalUnion &&
            !nominalUnion.MemberTypes.IsDefaultOrEmpty)
        {
            foreach (var member in nominalUnion.MemberTypes)
            {
                var memberContentType = UnionContentNullability.GetNonNullContentType(member, out _);
                if (PatternCanMatch(memberContentType, patternType))
                    return true;
            }
        }

        if (patternType.TryGetUnionCase() is { } caseType)
        {
            var targetUnion = scrutineeType.TryGetUnion()
                ?? scrutineeType.TryGetUnionCase()?.Union;

            if (targetUnion is not null &&
                UnionPatternTargets.SameCarrier(UnwrapAlias(targetUnion), UnwrapAlias(caseType.Union)))
            {
                return true;
            }
        }

        // Runtime type tests admit explicit reference conversions too: an open
        // class may acquire an interface through a derived runtime type.
        if (BindingRuntime.ClassifyConversion(scrutineeType, patternType, false).IsReference)
            return true;

        return IsAssignable(patternType, scrutineeType, out _) ||
               IsAssignable(scrutineeType, patternType, out _);
    }

    protected static bool CanBeNull(TypeSymbol type)
    {
        type = UnwrapAlias(type);

        return type.TypeKind == TypeKind.Error || type is NullTypeSymbol || type.IsNullable ||
            type.TryGetUnion() is { ContentMayBeNull: true };
    }

    protected static ImmutableArray<TypeSymbol> GetTupleElementTypes(TypeSymbol type)
    {
        type = UnwrapAlias(type);

        if (type is NamedTypeSymbol named)
        {
            var elements = named.TupleElements;
            if (!elements.IsDefaultOrEmpty)
                return elements.Select(e => e.Type).ToImmutableArray();
        }

        if (type is TupleTypeSymbol tuple)
        {
            return tuple.TupleElements.Select(e => e.Type).ToImmutableArray();
        }

        return ImmutableArray<TypeSymbol>.Empty;
    }
}
