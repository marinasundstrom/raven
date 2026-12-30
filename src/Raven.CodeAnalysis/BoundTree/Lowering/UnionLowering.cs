using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface ConversionLoweringServices
{
    BoundExpression? TryRewriteExpressionTree(BoundConversionExpression node, BoundFunctionExpression lambda);
    Conversion ClassifyArgument(TypeSymbol source, TypeSymbol destination);
}

internal static class UnionLowering
{
    internal static BoundObjectCreationExpression CreateCase(BoundUnionCaseExpression node, BoundTreeRewriter? visitor)
    {
        var arguments = node.Arguments.IsDefault ? ImmutableArray<BoundExpression>.Empty : node.Arguments;
        if (visitor is not null && !arguments.IsEmpty)
        {
            ImmutableArray<BoundExpression>.Builder? changes = null;
            for (var i = 0; i < arguments.Length; i++)
            {
                var argument = arguments[i];
                var value = visitor.VisitExpression(argument) ?? argument;
                if (!ReferenceEquals(value, argument))
                    (changes ??= arguments.ToBuilder())[i] = value;
            }
            if (changes is not null)
                arguments = changes.MoveToImmutable();
        }

        var constructor = node.CaseConstructor ?? FindEmptyConstructor(node.CaseType)
            ?? throw new InvalidOperationException($"Missing case constructor for '{node.CaseType.Name}'.");
        var creation = arguments.IsEmpty
            ? CreateEmpty(constructor)
            : new BoundObjectCreationExpression(constructor, arguments);

        // A concrete case can itself be the expected type.
        if (node.UnionType.TryGetUnionCase() is not null)
            return creation;

        if (!node.UnionType.TryGetUnionCarrierConstructor(node.CaseType, out var carrier))
            throw new InvalidOperationException($"No constructor on '{node.UnionType.Name}' accepts '{node.CaseType.Name}'.");

        return new BoundObjectCreationExpression(carrier, [creation]);
    }

    private static MethodSymbol? FindEmptyConstructor(NamedTypeSymbol type)
    {
        MethodSymbol? unit = null;
        foreach (var candidate in type.Constructors)
        {
            if (candidate.IsStatic)
                continue;

            var parameters = candidate.Parameters;
            if (parameters.Length == 0)
                return candidate;
            if (parameters.Length == 1 && parameters[0].Type.SpecialType == SpecialType.System_Unit)
                unit ??= candidate;
        }
        return unit;
    }

    internal static BoundObjectCreationExpression? TryCreateEmpty(NamedTypeSymbol type)
        => FindEmptyConstructor(type) is { } constructor ? CreateEmpty(constructor) : null;

    private static BoundObjectCreationExpression CreateEmpty(MethodSymbol constructor)
    {
        var parameters = constructor.Parameters;
        if (parameters.Length == 1 && parameters[0].Type.SpecialType == SpecialType.System_Unit)
            return new BoundObjectCreationExpression(constructor, [new BoundUnitExpression(parameters[0].Type)]);

        return new BoundObjectCreationExpression(constructor, ImmutableArray<BoundExpression>.Empty);
    }

    internal static BoundExpression RewriteConversion(BoundConversionExpression node, BoundTreeRewriter visitor,
        ConversionLoweringServices services)
    {
        var lambda = node.Expression switch
        {
            BoundFunctionExpression direct => direct,
            BoundConversionExpression { Expression: BoundFunctionExpression nested, IsExplicit: false } => nested,
            _ => null
        };
        if (lambda is not null && services.TryRewriteExpressionTree(node, lambda) is { } tree)
            return tree;

        var value = visitor.VisitExpression(node.Expression) ?? node.Expression;
        if (node.Conversion.IsUnion && node.Type is NamedTypeSymbol union &&
            ResolveCarrier(node.Conversion.ConstructorSymbol, union, value.Type) is { } constructor)
        {
            if (value is BoundTypeExpression { Type: NamedTypeSymbol type } && TryCreateEmpty(type) is { } creation)
                value = creation;

            var parameter = constructor.Parameters[0].Type;
            if (value.Type is { } source && !SymbolEqualityComparer.Default.Equals(source, parameter) &&
                services.ClassifyArgument(source, parameter) is { Exists: true, IsImplicit: true } conversion)
                value = new BoundConversionExpression(value, parameter, conversion);

            return new BoundObjectCreationExpression(constructor, [value]);
        }

        return ReferenceEquals(value, node.Expression)
            ? node
            : new BoundConversionExpression(value, node.Type!, node.Conversion, node.IsNullableSuppression, node.IsChecked);
    }

    private static MethodSymbol? ResolveCarrier(MethodSymbol? selected, NamedTypeSymbol union, TypeSymbol? source)
    {
        if (selected is not null)
            return selected;
        if (source is not NamedTypeSymbol type)
            return null;

        var variant = type.TryGetUnionCase();
        if (variant is null)
            return union.TryGetUnionCarrierConstructor(type, out var member) ? member : null;

        if (union.IsGenericType && union.TypeArguments.Any(static argument => argument is TypeParameterSymbol))
            union = variant.Union;

        // Project the ordinal onto the target to keep synthesized case locals concrete.
        if (union is UnionSymbol target)
        {
            foreach (var candidate in target.DeclaredCaseTypes)
            {
                if (candidate.Ordinal == variant.Ordinal)
                {
                    variant = candidate;
                    break;
                }
            }
        }

        if (!union.TryGetUnionCarrierConstructor(variant, out var carrier))
            throw new InvalidOperationException($"No constructor on '{union.Name}' accepts '{variant.Name}'.");
        return carrier;
    }
}
