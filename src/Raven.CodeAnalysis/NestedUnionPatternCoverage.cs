using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class NestedUnionPatternCoverage
{
    internal static bool RequiresNeverPayload(UnionCaseTypeSymbol caseType) =>
        caseType.ConstructorParameters.Any(parameter => parameter.Type.IsNever());

    public static bool TryAreFiniteValuesCovered(
        TypeSymbol type,
        IEnumerable<BoundPattern> patterns,
        Func<TypeSymbol, BoundPattern, bool> isTotalPattern,
        out bool areCovered,
        bool includeUnnamedEnumValues = false)
    {
        if (!TryEnumerateFiniteValues(type, depth: 0, out var values, includeUnnamedEnumValues))
        {
            areCovered = false;
            return false;
        }

        var patternArray = patterns.ToImmutableArray();
        areCovered = values.All(value =>
            patternArray.Any(pattern => PatternCoversFiniteValue(type, pattern, value, isTotalPattern)));
        return true;
    }

    public static void AccumulateAndRemoveCoveredCase(
        HashSet<UnionCaseTypeSymbol> remaining,
        BoundPattern pattern,
        UnionSymbol union,
        Dictionary<UnionCaseTypeSymbol, List<BoundCasePattern>> patternsByCase,
        Func<TypeSymbol, BoundPattern, bool> isTotalPattern,
        bool includeUnnamedEnumValues = false)
    {
        foreach (var casePattern in EnumerateCasePatterns(pattern))
        {
            var matchedCase = union.DeclaredCaseTypes.FirstOrDefault(candidate =>
                AreSameCase(candidate, casePattern.CaseSymbol));
            if (matchedCase is null)
                continue;

            var entry = patternsByCase.FirstOrDefault(pair => AreSameCase(pair.Key, matchedCase));
            // FirstOrDefault can return a default pair with a null reference key.
            UnionCaseTypeSymbol? existingKey = entry.Key;
            if (existingKey is null)
            {
                entry = new KeyValuePair<UnionCaseTypeSymbol, List<BoundCasePattern>>(
                    matchedCase,
                    []);
                patternsByCase.Add(entry.Key, entry.Value);
            }

            entry.Value.Add(casePattern);

            if (CaseArgumentsAreCollectivelyCovered(matchedCase, entry.Value, isTotalPattern, includeUnnamedEnumValues))
                remaining.RemoveWhere(candidate => AreSameCase(candidate, matchedCase));
        }
    }

    private static bool CaseArgumentsAreCollectivelyCovered(
        UnionCaseTypeSymbol caseSymbol,
        IReadOnlyList<BoundCasePattern> patterns,
        Func<TypeSymbol, BoundPattern, bool> isTotalPattern,
        bool includeUnnamedEnumValues)
    {
        var parameters = caseSymbol.ConstructorParameters;
        if (parameters.Length == 0)
            return true;

        if (patterns.Any(pattern => ArgumentsAreTotal(parameters, pattern.Arguments, isTotalPattern)))
            return true;

        if (FiniteArgumentCombinationsAreCovered(parameters, patterns, isTotalPattern, includeUnnamedEnumValues))
            return true;

        // Combining constrained patterns is currently supported for the common
        // single-payload case when its domain cannot be enumerated as a small finite
        // product. Multiple non-finite payloads remain conservative.
        if (parameters.Length != 1)
            return false;

        var arguments = patterns
            .Where(pattern => pattern.Arguments.Length == 1)
            .SelectMany(pattern => ExpandOrPatterns(pattern.Arguments[0]))
            .ToImmutableArray();

        return PatternsCoverType(parameters[0].Type, arguments, isTotalPattern, includeUnnamedEnumValues);
    }

    private static bool FiniteArgumentCombinationsAreCovered(
        ImmutableArray<ParameterSymbol> parameters,
        IReadOnlyList<BoundCasePattern> patterns,
        Func<TypeSymbol, BoundPattern, bool> isTotalPattern,
        bool includeUnnamedEnumValues)
    {
        var domains = new ImmutableArray<FiniteValue>[parameters.Length];
        var combinationCount = 1;

        for (var i = 0; i < parameters.Length; i++)
        {
            if (!TryEnumerateFiniteValues(parameters[i].Type, depth: 0, out domains[i], includeUnnamedEnumValues))
                return false;

            if (domains[i].Length == 0 || combinationCount > 256 / domains[i].Length)
                return false;

            combinationCount *= domains[i].Length;
        }

        var values = new FiniteValue[parameters.Length];
        return AllCombinationsAreCovered(parameterIndex: 0);

        bool AllCombinationsAreCovered(int parameterIndex)
        {
            if (parameterIndex == parameters.Length)
            {
                return patterns.Any(pattern =>
                    pattern.Arguments.Length == parameters.Length &&
                    ArgumentsCoverValues(parameters, pattern.Arguments, values, isTotalPattern));
            }

            foreach (var value in domains[parameterIndex])
            {
                values[parameterIndex] = value;
                if (!AllCombinationsAreCovered(parameterIndex + 1))
                    return false;
            }

            return true;
        }
    }

    private static bool ArgumentsCoverValues(
        ImmutableArray<ParameterSymbol> parameters,
        ImmutableArray<BoundPattern> arguments,
        IReadOnlyList<FiniteValue> values,
        Func<TypeSymbol, BoundPattern, bool> isTotalPattern)
    {
        for (var i = 0; i < parameters.Length; i++)
        {
            if (!PatternCoversFiniteValue(parameters[i].Type, arguments[i], values[i], isTotalPattern))
                return false;
        }

        return true;
    }

    private static bool PatternCoversFiniteValue(
        TypeSymbol type,
        BoundPattern pattern,
        FiniteValue value,
        Func<TypeSymbol, BoundPattern, bool> isTotalPattern)
    {
        if (isTotalPattern(type, pattern))
            return true;

        if (pattern is BoundGuardedPattern guardedPattern)
        {
            return BoundNodeFacts.MatchArmGuardGuaranteesMatch(guardedPattern.GuardExpression) &&
                   PatternCoversFiniteValue(type, guardedPattern.Pattern, value, isTotalPattern) &&
                   (guardedPattern.GuardPattern is null ||
                    PatternCoversFiniteValue(type, guardedPattern.GuardPattern, value, isTotalPattern));
        }

        if (pattern is BoundOrPattern orPattern)
        {
            return PatternCoversFiniteValue(type, orPattern.Left, value, isTotalPattern) ||
                   PatternCoversFiniteValue(type, orPattern.Right, value, isTotalPattern);
        }

        if (pattern is BoundAndPattern andPattern)
        {
            return PatternCoversFiniteValue(type, andPattern.Left, value, isTotalPattern) &&
                   PatternCoversFiniteValue(type, andPattern.Right, value, isTotalPattern);
        }

        if (pattern is BoundNotPattern notPattern)
            return !PatternCoversFiniteValue(type, notPattern.Pattern, value, isTotalPattern);

        if (value is TupleFiniteValue tupleValue && pattern is BoundPositionalPattern positionalPattern)
        {
            if (positionalPattern.Elements.Length != tupleValue.Elements.Length)
                return false;

            var elementTypes = GetTupleElementTypes(type);
            if (elementTypes.Length != tupleValue.Elements.Length)
                return false;

            for (var i = 0; i < elementTypes.Length; i++)
            {
                if (!PatternCoversFiniteValue(
                        elementTypes[i],
                        positionalPattern.Elements[i],
                        tupleValue.Elements[i],
                        isTotalPattern))
                {
                    return false;
                }
            }

            return true;
        }

        if (value is BooleanFiniteValue booleanValue)
            return TryGetBooleanConstant(pattern, out var patternValue) && patternValue == booleanValue.Value;

        if (value is EnumFiniteValue enumValue && pattern is BoundConstantPattern enumPattern)
            return TryGetEnumField(enumPattern.Expression, out var patternField) &&
                   SymbolEqualityComparer.Default.Equals(patternField, enumValue.Field);

        // Qualified case names bind as type tests. A test for the case type
        // covers every payload value of that case, not just parameterless cases.
        if (value is UnionCaseFiniteValue declaredUnionValue &&
            pattern is BoundDeclarationPattern declaration &&
            declaration.DeclaredType.TryGetUnionCase() is { } declaredCase)
        {
            return AreSameCase(declaredCase, declaredUnionValue.CaseSymbol);
        }

        if (value is UnionCaseFiniteValue constantUnionValue &&
            TryGetParameterlessUnionCaseValue(pattern, out var constantCase))
        {
            return constantUnionValue.Arguments.IsEmpty &&
                   AreSameCase(constantCase, constantUnionValue.CaseSymbol);
        }

        if (value is not UnionCaseFiniteValue unionValue || pattern is not BoundCasePattern casePattern)
            return false;

        if (!AreSameCase(casePattern.CaseSymbol, unionValue.CaseSymbol) ||
            casePattern.Arguments.Length != unionValue.Arguments.Length)
        {
            return false;
        }

        var parameters = unionValue.CaseSymbol.ConstructorParameters;
        for (var i = 0; i < parameters.Length; i++)
        {
            if (!PatternCoversFiniteValue(
                    parameters[i].Type,
                    casePattern.Arguments[i],
                    unionValue.Arguments[i],
                    isTotalPattern))
            {
                return false;
            }
        }

        return true;
    }

    private static bool TryEnumerateFiniteValues(
        TypeSymbol type,
        int depth,
        out ImmutableArray<FiniteValue> values,
        bool includeUnnamedEnumValues)
    {
        if (depth > 16)
        {
            values = default;
            return false;
        }

        type = UnwrapAlias(type);
        if (type.SpecialType == SpecialType.System_Boolean)
        {
            values = [new BooleanFiniteValue(false), new BooleanFiniteValue(true)];
            return true;
        }

        if (type is NamedTypeSymbol { TypeKind: TypeKind.Enum } enumType)
        {
            // Named fields do not enumerate the runtime domain. Treat enum
            // payloads like other integral payloads in reachability proofs.
            if (includeUnnamedEnumValues)
            {
                values = default;
                return false;
            }

            values = enumType
                .GetMembers()
                .OfType<FieldSymbol>()
                .Where(field =>
                    field.IsConst &&
                    SymbolEqualityComparer.Default.Equals(UnwrapAlias(field.Type), enumType))
                .Select(field => (FiniteValue)new EnumFiniteValue(field))
                .ToImmutableArray();
            return !values.IsDefaultOrEmpty;
        }

        var tupleElementTypes = GetTupleElementTypes(type);
        if (!tupleElementTypes.IsDefaultOrEmpty)
        {
            var domains = new ImmutableArray<FiniteValue>[tupleElementTypes.Length];
            var combinationCount = 1;
            for (var i = 0; i < tupleElementTypes.Length; i++)
            {
                if (!TryEnumerateFiniteValues(tupleElementTypes[i], depth + 1, out domains[i], includeUnnamedEnumValues) ||
                    domains[i].Length == 0 ||
                    combinationCount > 256 / domains[i].Length)
                {
                    values = default;
                    return false;
                }

                combinationCount *= domains[i].Length;
            }

            var tupleBuilder = ImmutableArray.CreateBuilder<FiniteValue>(combinationCount);
            var elements = new FiniteValue[tupleElementTypes.Length];
            AddTupleCombinations(elementIndex: 0);
            values = tupleBuilder.ToImmutable();
            return true;

            void AddTupleCombinations(int elementIndex)
            {
                if (elementIndex == tupleElementTypes.Length)
                {
                    tupleBuilder.Add(new TupleFiniteValue([.. elements]));
                    return;
                }

                foreach (var element in domains[elementIndex])
                {
                    elements[elementIndex] = element;
                    AddTupleCombinations(elementIndex + 1);
                }
            }
        }

        var union = type.TryGetUnion() ?? type.TryGetUnionCase()?.Union;
        if (union is null || union.DeclaredCaseTypes.IsDefaultOrEmpty)
        {
            values = default;
            return false;
        }

        var builder = ImmutableArray.CreateBuilder<FiniteValue>();
        foreach (var caseSymbol in union.DeclaredCaseTypes)
        {
            var parameters = caseSymbol.ConstructorParameters;
            if (RequiresNeverPayload(caseSymbol))
                continue;
            if (parameters.Length == 0)
            {
                builder.Add(new UnionCaseFiniteValue(caseSymbol, []));
                continue;
            }

            var domains = new ImmutableArray<FiniteValue>[parameters.Length];
            var caseCombinationCount = 1;
            for (var i = 0; i < parameters.Length; i++)
            {
                if (!TryEnumerateFiniteValues(parameters[i].Type, depth + 1, out domains[i], includeUnnamedEnumValues))
                {
                    values = default;
                    return false;
                }

                if (domains[i].Length == 0 || caseCombinationCount > (256 - builder.Count) / domains[i].Length)
                {
                    values = default;
                    return false;
                }

                caseCombinationCount *= domains[i].Length;
            }

            var arguments = new FiniteValue[parameters.Length];
            AddCombinations(parameterIndex: 0);

            void AddCombinations(int parameterIndex)
            {
                if (parameterIndex == parameters.Length)
                {
                    builder.Add(new UnionCaseFiniteValue(caseSymbol, [.. arguments]));
                    return;
                }

                foreach (var argument in domains[parameterIndex])
                {
                    arguments[parameterIndex] = argument;
                    AddCombinations(parameterIndex + 1);
                }
            }
        }

        values = builder.ToImmutable();
        return true;
    }

    private static bool PatternsCoverType(
        TypeSymbol type,
        ImmutableArray<BoundPattern> patterns,
        Func<TypeSymbol, BoundPattern, bool> isTotalPattern,
        bool includeUnnamedEnumValues)
    {
        if (patterns.Any(pattern => isTotalPattern(type, pattern)))
            return true;

        if (TryEnumerateFiniteValues(type, depth: 0, out var values, includeUnnamedEnumValues))
        {
            return values.All(value =>
                patterns.Any(pattern => PatternCoversFiniteValue(type, pattern, value, isTotalPattern)));
        }

        if (UnwrapAlias(type).SpecialType == SpecialType.System_Boolean)
        {
            var coversTrue = false;
            var coversFalse = false;

            foreach (var pattern in patterns)
            {
                if (!TryGetBooleanConstant(pattern, out var value))
                    continue;

                coversTrue |= value;
                coversFalse |= !value;
            }

            return coversTrue && coversFalse;
        }

        var union = type.TryGetUnion() ?? type.TryGetUnionCase()?.Union;
        if (union is null || union.DeclaredCaseTypes.IsDefaultOrEmpty)
            return false;

        foreach (var nestedCase in union.DeclaredCaseTypes)
        {
            if (RequiresNeverPayload(nestedCase)) continue;
            var matchingPatterns = patterns
                .OfType<BoundCasePattern>()
                .Where(pattern =>
                    AreSameUnion(pattern.CaseSymbol.Union, union) &&
                    AreSameCase(pattern.CaseSymbol, nestedCase))
                .ToArray();

            if (matchingPatterns.Length == 0 ||
                !CaseArgumentsAreCollectivelyCovered(nestedCase, matchingPatterns, isTotalPattern, includeUnnamedEnumValues))
            {
                return false;
            }
        }

        return true;
    }

    private static bool TryGetBooleanConstant(BoundPattern pattern, out bool value)
    {
        if (pattern is BoundConstantPattern constant)
        {
            if (TryGetBooleanConstant(constant.Expression, out value))
                return true;

            if (constant.ConstantValue is bool constantValue)
            {
                value = constantValue;
                return true;
            }
        }

        value = default;
        return false;
    }

    private static bool TryGetBooleanConstant(BoundExpression? expression, out bool value)
    {
        switch (expression)
        {
            case BoundLiteralExpression { Value: bool literalValue }:
                value = literalValue;
                return true;
            case BoundConversionExpression conversion:
                return TryGetBooleanConstant(conversion.Expression, out value);
            default:
                value = default;
                return false;
        }
    }

    private static bool TryGetEnumField(BoundExpression? expression, [NotNullWhen(true)] out FieldSymbol? field)
    {
        switch (expression)
        {
            case BoundFieldAccess fieldAccess when fieldAccess.Field.IsConst:
                field = fieldAccess.Field;
                return true;
            case BoundMemberAccessExpression { Member: FieldSymbol memberField } when memberField.IsConst:
                field = memberField;
                return true;
            case BoundConversionExpression conversion:
                return TryGetEnumField(conversion.Expression, out field);
            default:
                field = null;
                return false;
        }
    }

    private static bool ArgumentsAreTotal(
        ImmutableArray<ParameterSymbol> parameters,
        ImmutableArray<BoundPattern> arguments,
        Func<TypeSymbol, BoundPattern, bool> isTotalPattern)
    {
        if (parameters.Length != arguments.Length)
            return false;

        for (var i = 0; i < parameters.Length; i++)
        {
            if (!isTotalPattern(parameters[i].Type, arguments[i]))
                return false;
        }

        return true;
    }

    private static IEnumerable<BoundCasePattern> EnumerateCasePatterns(BoundPattern pattern)
    {
        switch (pattern)
        {
            case BoundCasePattern casePattern:
                yield return casePattern;
                break;
            case BoundOrPattern orPattern:
                foreach (var nested in EnumerateCasePatterns(orPattern.Left))
                    yield return nested;
                foreach (var nested in EnumerateCasePatterns(orPattern.Right))
                    yield return nested;
                break;
        }
    }

    private static IEnumerable<BoundPattern> ExpandOrPatterns(BoundPattern pattern)
    {
        if (pattern is not BoundOrPattern orPattern)
        {
            yield return pattern;
            yield break;
        }

        foreach (var nested in ExpandOrPatterns(orPattern.Left))
            yield return nested;
        foreach (var nested in ExpandOrPatterns(orPattern.Right))
            yield return nested;
    }

    private static UnionCaseTypeSymbol Normalize(UnionCaseTypeSymbol caseSymbol)
        => caseSymbol.OriginalDefinition as UnionCaseTypeSymbol ?? caseSymbol;

    public static bool TryGetParameterlessUnionCaseValue(
        BoundPattern pattern,
        [NotNullWhen(true)] out UnionCaseTypeSymbol? caseSymbol)
    {
        if (pattern is BoundConstantPattern { Expression: { } expression } &&
            TryGetUnionCaseExpression(expression, out var unionCase) &&
            unionCase.CaseType.TryGetUnionCase() is { ConstructorParameters.IsEmpty: true } resolvedCase)
        {
            caseSymbol = resolvedCase;
            return true;
        }

        caseSymbol = null;
        return false;
    }

    private static bool TryGetUnionCaseExpression(
        BoundExpression expression,
        [NotNullWhen(true)] out BoundUnionCaseExpression? unionCase)
    {
        if (expression is BoundUnionCaseExpression directUnionCase)
        {
            unionCase = directUnionCase;
            return true;
        }

        if (expression is BoundConversionExpression conversion)
            return TryGetUnionCaseExpression(conversion.Expression, out unionCase);

        unionCase = null;
        return false;
    }

    public static bool AreSameCase(UnionCaseTypeSymbol left, UnionCaseTypeSymbol right)
    {
        left = Normalize(left);
        right = Normalize(right);
        return left.Ordinal == right.Ordinal && AreSameUnion(left.Union, right.Union);
    }

    private static bool AreSameUnion(UnionSymbol left, UnionSymbol right)
        => SymbolEqualityComparer.Default.Equals(
            UnwrapAlias((TypeSymbol)left),
            UnwrapAlias((TypeSymbol)right));

    private static TypeSymbol UnwrapAlias(TypeSymbol type)
    {
        while (type.IsAlias && type.UnderlyingSymbol is TypeSymbol alias)
            type = alias;

        return type;
    }

    private static ImmutableArray<TypeSymbol> GetTupleElementTypes(TypeSymbol type)
    {
        type = UnwrapAlias(type);

        if (type is NamedTypeSymbol { IsTupleType: true } namedTuple)
            return namedTuple.TupleElements.Select(element => element.Type).ToImmutableArray();

        if (type is TupleTypeSymbol tuple)
            return tuple.TupleElements.Select(element => element.Type).ToImmutableArray();

        return [];
    }

    private abstract record FiniteValue;

    private sealed record BooleanFiniteValue(bool Value) : FiniteValue;

    private sealed record EnumFiniteValue(FieldSymbol Field) : FiniteValue;

    private sealed record TupleFiniteValue(ImmutableArray<FiniteValue> Elements) : FiniteValue;

    private sealed record UnionCaseFiniteValue(
        UnionCaseTypeSymbol CaseSymbol,
        ImmutableArray<FiniteValue> Arguments) : FiniteValue;
}
