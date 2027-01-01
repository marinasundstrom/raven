using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

internal interface CollectionExpressionServices : DictionaryExpressionServices
{
    MapLiteralBinding? ResolveMapLiteral(NamedTypeSymbol target);
    LocalSymbol MapTemporary(string name, BoundExpression value, SyntaxNode syntax);
    BoundExpression InvalidMapElement(CollectionElementSyntax element, NamedTypeSymbol target);
    TypeSymbol? SpanItem(TypeSymbol? target);
    Conversion ClassifyArray(TypeSymbol array, NamedTypeSymbol target);
    BoundExpression ConvertUnion(BoundExpression expression, TypeSymbol target, SyntaxNode syntax);
    BoundExpression ApplyArray(BoundCollectionExpression array, NamedTypeSymbol target, Conversion conversion, SyntaxNode syntax);
    BoundExpression ConvertItem(BoundExpression item, TypeSymbol target, SyntaxNode node, SyntaxNode? diagnosticSite);
    void ValidateSpread(TypeSymbol source, TypeSymbol target, SyntaxNode syntax);
    int? KnownLength(IReadOnlyList<BoundExpression> elements, SyntaxNode syntax);
    TypeSymbol InferredArray(TypeSymbol element, int? length);
    BoundExpression InvalidCollection(SyntaxNode syntax, TypeSymbol? invalidArray);
}

internal readonly record struct EnumerableConversion(TypeSymbol Item, TypeSymbol Array, Conversion Conversion);

internal readonly record struct CollectionTarget(TypeSymbol Type, CollectionFactory? Factory, MethodSymbol? Insertion, EnumerableConversion? Enumerable);

internal static class CollectionExpressionBinding
{
    internal static BoundExpression Bind(CollectionBuilderServices services, DiagnosticBag diagnostics,
        SyntaxNode syntax, SeparatedSyntaxList<CollectionElementSyntax> elements, TypeSymbol? target, bool array)
    {
        var dictionary = false;
        for (var i = 0; i < elements.Count; i++)
        {
            if (elements[i] is DictionaryElementSyntax or DictionarySpreadElementSyntax or DictionaryComprehensionElementSyntax)
            {
                dictionary = true;
                break;
            }
        }

        target = Normalize(target);
        if (target.TryGetUnion() is { } union && UniqueTarget(services, union.MemberTypes, dictionary) is { } member)
        {
            var expression = BindCore(services, diagnostics, syntax, elements, Normalize(member.Type), array, dictionary, member);
            return services.ConvertUnion(expression, target!, syntax);
        }
        return BindCore(services, diagnostics, syntax, elements, target, array, dictionary);
    }

    private static TypeSymbol? Normalize(TypeSymbol? target) => target switch
    {
        { SpecialType: SpecialType.System_Unit or SpecialType.System_Void } => null,
        NullableTypeSymbol nullable => nullable.UnderlyingType,
        _ => target
    };

    internal static CollectionTarget? UniqueTarget(CollectionBuilderServices services, ImmutableArray<TypeSymbol> members, bool dictionary)
    {
        CollectionTarget? selected = null;
        foreach (var member in members)
        {
            var type = member;
            while (type.IsAlias && type.UnderlyingSymbol is TypeSymbol alias)
                type = alias;

            if (ReferenceEquals(selected?.Type, type))
                continue;
            CollectionFactory? factory = null;
            MethodSymbol? insertion = null;
            EnumerableConversion? enumerable = null;
            if (dictionary)
            {
                if (type is not NamedTypeSymbol keyed || !DictionaryExpressionBinding.IsCandidate(keyed))
                    continue;
            }
            else if (type is NamedTypeSymbol named)
            {
                factory = services.FindBuilder(named);
                if (factory is null)
                    insertion = CollectionDefaultBinding.FindInsertion(services, named, 1);
                if (factory is null && insertion is null)
                {
                    enumerable = ResolveEnumerable(services, named);
                    if (enumerable is null)
                        continue;
                }
            }
            else if (type is not ArrayTypeSymbol { IsSZArray: true })
                continue;

            if (selected is not { } previous)
                selected = new CollectionTarget(type, factory, insertion, enumerable);
            else if (!SymbolEqualityComparer.Default.Equals(previous.Type, type))
                return null;
        }
        return selected;
    }

    private static EnumerableConversion? ResolveEnumerable(CollectionExpressionServices services, NamedTypeSymbol target)
    {
        if (CollectionElementInference.EnumerableElement(target) is not { } item)
            return null;

        var array = services.ArrayType(item);
        var conversion = services.ClassifyArray(array, target);
        return conversion.Exists && conversion.IsImplicit ? new EnumerableConversion(item, array, conversion) : null;
    }

    private static BoundExpression BindCore(CollectionBuilderServices services, DiagnosticBag diagnostics,
        SyntaxNode syntax, SeparatedSyntaxList<CollectionElementSyntax> elements, TypeSymbol? target, bool array, bool dictionary, CollectionTarget? selected = null)
    {
        if (!array && (dictionary || elements.Count == 0) && target is NamedTypeSymbol mapTarget &&
            services.ResolveMapLiteral(mapTarget) is { } map)
            return RuntimeMapBinding.Bind(services, syntax, elements, mapTarget, map);

        if (elements.Count == 0)
        {
            if (target is not null)
                return CollectionBuilderBinding.Build(services, syntax, target, selected, [], []) ?? new BoundEmptyCollectionExpression(target);

            diagnostics.ReportEmptyCollectionLiteralRequiresTargetType(syntax.GetLocation());
            return services.InvalidCollection(syntax, null);
        }

        if (dictionary)
            return DictionaryExpressionBinding.Bind(services, diagnostics, syntax, elements, target, array);

        var span = target is ArrayTypeSymbol ? null : services.SpanItem(target);
        var insertion = span is null && target is NamedTypeSymbol named
            ? selected is { Factory: null } choice && ReferenceEquals(choice.Type, named)
                ? choice.Insertion : CollectionDefaultBinding.FindInsertion(services, named, 1)
            : null;
        var enumerableTarget = span is null && insertion is null && target is NamedTypeSymbol { TypeKind: TypeKind.Interface } contract
            ? ReferenceEquals(selected?.Type, contract) ? selected?.Enumerable : ResolveEnumerable(services, contract)
            : null;
        var item = target is ArrayTypeSymbol vector ? vector.ElementType : span ?? insertion?.Parameters[0].Type ?? enumerableTarget?.Item;
        // Builder-only collections have no Add parameter to target-type shorthand expressions.
        var builderTarget = selected;
        if (item is null && target is NamedTypeSymbol candidate)
        {
            if (!ReferenceEquals(selected?.Type, candidate))
                builderTarget = new CollectionTarget(candidate, services.FindBuilder(candidate), insertion, enumerableTarget);
            if (builderTarget?.Factory is not null)
                item = CollectionBuilderBinding.ElementType(candidate);
        }
        var expressions = new List<BoundExpression>(elements.Count);
        var nodes = new List<SyntaxNode>(elements.Count);
        var hasSpread = false;
        for (var i = 0; i < elements.Count; i++)
        {
            BoundExpression expression;
            switch (elements[i])
            {
                case ExpressionElementSyntax entry:
                    expression = entry.Expression is RangeExpressionSyntax range &&
                        ComprehensionSourceBinding.BindRangeElement(services, range) is { } expansion
                        ? expansion : services.BindPart(entry.Expression, item);
                    nodes.Add(entry.Expression);
                    break;
                case SpreadElementSyntax spread:
                    var source = services.BindPart(spread.Expression, null);
                    if (source.Type is not { } type || !CollectionElementInference.Spread(services, type).IsEnumerable)
                        diagnostics.ReportSpreadSourceMustBeEnumerable(
                            source.Type?.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat) ?? "error", spread.GetLocation());
                    expression = new BoundSpreadElement(source);
                    nodes.Add(spread.Expression);
                    break;
                case CollectionComprehensionElementSyntax comprehension:
                    expression = ComprehensionSourceBinding.BindCollection(services, diagnostics, comprehension, item);
                    nodes.Add(comprehension.Source);
                    break;
                default:
                    continue;
            }
            hasSpread |= expression is BoundSpreadElement;
            expressions.Add(expression);
        }

        if (target is ArrayTypeSymbol arrayType)
        {
            if (!arrayType.IsSZArray)
                return services.InvalidCollection(syntax, arrayType);

            var length = hasSpread ? services.KnownLength(expressions, syntax) : expressions.Count;
            if (arrayType.FixedLength is int expected && length is int actual && expected != actual)
                diagnostics.ReportPositionalDeconstructionElementCountMismatch(expected, actual, syntax.GetLocation());
            return new BoundCollectionExpression(arrayType, ConvertItems(services, expressions, nodes, arrayType.ElementType, syntax));
        }

        if (target is not null)
        {
            if (span is not null)
                return new BoundCollectionExpression(target, ConvertItems(services, expressions, nodes, span, syntax));
            if (CollectionBuilderBinding.Build(services, syntax, target, builderTarget, expressions, nodes) is { } built)
                return built;
            if (target is NamedTypeSymbol collection)
            {
                if (insertion is { } add)
                    return new BoundCollectionExpression(collection, ConvertItems(services, expressions, nodes, add.Parameters[0].Type, syntax), add);
                var conversion = collection.TypeKind == TypeKind.Interface ? enumerableTarget :
                    ReferenceEquals(selected?.Type, collection) ? selected?.Enumerable : ResolveEnumerable(services, collection);
                if (conversion is { } enumerable)
                {
                    var items = ConvertItems(services, expressions, nodes, enumerable.Item, syntax);
                    var values = new BoundCollectionExpression(enumerable.Array, items);
                    return services.ApplyArray(values, collection, enumerable.Conversion, syntax);
                }
            }
        }

        var inferred = CollectionElementInference.Infer(services, expressions);
        if (inferred.Conflict is { } conflict)
        {
            services.ReportConflict(inferred.Element, conflict, syntax);
            return services.InvalidCollection(syntax, null);
        }

        var converted = ConvertItems(services, expressions, nodes, inferred.Element, null);
        if (!array)
        {
            if (CollectionDefaultBinding.Resolve(services, syntax, services.ItemDefaults, [inferred.Element]) is not { } resolved)
                return services.InvalidCollection(syntax, null);
            var collection = new BoundCollectionExpression(resolved.Implementation, converted, resolved.Add);
            return services.ConvertCollection(collection, resolved.Exposed, syntax, inferred: true);
        }

        var size = hasSpread ? services.KnownLength(expressions, syntax) : expressions.Count;
        return new BoundCollectionExpression(services.InferredArray(inferred.Element, size), converted);
    }

    // Only explicit targets diagnose conversions here. Inference already checked compatibility.
    internal static ImmutableArray<BoundExpression> ConvertItems(CollectionExpressionServices services,
        IReadOnlyList<BoundExpression> expressions, IReadOnlyList<SyntaxNode> nodes, TypeSymbol item, SyntaxNode? diagnosticSite)
    {
        var converted = ImmutableArray.CreateBuilder<BoundExpression>(expressions.Count);
        for (var i = 0; i < expressions.Count; i++)
        {
            var expression = expressions[i];
            if (expression is BoundSpreadElement spread)
            {
                if (diagnosticSite is not null && spread.Expression.Type is { } source)
                    services.ValidateSpread(CollectionElementInference.Spread(services, source).Element, item, diagnosticSite);
                converted.Add(expression);
            }
            else
                converted.Add(services.ConvertItem(expression, item, nodes[i], diagnosticSite));
        }
        return converted.MoveToImmutable();
    }
}
