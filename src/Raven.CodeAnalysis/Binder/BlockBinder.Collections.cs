using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : CollectionExpressionServices
{
    TypeSymbol? CollectionExpressionServices.SpanItem(TypeSymbol? target)
        => TryGetSpanElementType(target, out var item) ? item : null;

    bool CollectionExpressionServices.HasBuilder(NamedTypeSymbol target)
        => TryGetCollectionBuilderInfo(target, out _, out _);

    bool CollectionExpressionServices.AcceptsArray(NamedTypeSymbol target)
    {
        if (!TryGetIEnumerableElementType(target, out var item))
            return false;
        var conversion = Compilation.ClassifyConversion(Compilation.CreateArrayTypeSymbol(item), target);
        return conversion.Exists && conversion.IsImplicit;
    }

    MethodSymbol? CollectionExpressionServices.LookupAdd(NamedTypeSymbol target)
        => new SymbolQuery("Add", target, IsStatic: false).Lookup(this)
            .OfType<MethodSymbol>().FirstOrDefault(static method => method.Parameters.Length == 1);

    BoundExpression CollectionExpressionServices.ConvertUnion(BoundExpression expression, TypeSymbol target, SyntaxNode syntax)
        => expression.Type is { } source && IsAssignable(target, source, out var conversion)
            ? ApplyConversion(expression, target, conversion, syntax) : expression;

    BoundExpression? CollectionExpressionServices.Build(SyntaxNode syntax, TypeSymbol target,
        IReadOnlyList<BoundExpression> elements, IReadOnlyList<SyntaxNode> nodes)
        => TryBindCollectionBuilderInvocation(syntax, target, elements, nodes, out var result) ? result : null;

    BoundExpression? CollectionExpressionServices.BindEnumerable(SyntaxNode syntax, NamedTypeSymbol target,
        IReadOnlyList<BoundExpression> elements, IReadOnlyList<SyntaxNode> nodes)
    {
        if (!TryGetIEnumerableElementType(target, out var item))
            return null;

        var array = Compilation.CreateArrayTypeSymbol(item);
        var conversion = Compilation.ClassifyConversion(array, target);
        if (!conversion.Exists || !conversion.IsImplicit)
            return null;

        var converted = CollectionExpressionBinding.ConvertItems(this, elements, nodes, item, syntax);
        return ApplyConversion(new BoundCollectionExpression(array, converted), target, conversion, syntax);
    }

    BoundExpression CollectionExpressionServices.ConvertItem(BoundExpression item, TypeSymbol target, SyntaxNode node, SyntaxNode? diagnosticSite)
    {
        if (target.TypeKind == TypeKind.Error || !ShouldAttemptConversion(item))
            return item;
        if (IsAssignable(target, item, out var conversion))
            return ApplyConversion(item, target, conversion, node);
        if (diagnosticSite is not null && item.Type is { } source)
            ReportCollectionConversion(diagnosticSite, source, target);
        return item;
    }

    void CollectionExpressionServices.ValidateSpread(TypeSymbol source, TypeSymbol target, SyntaxNode syntax)
    {
        if (!IsAssignable(target, source, out _))
            ReportCollectionConversion(syntax, source, target);
    }

    int? CollectionExpressionServices.KnownLength(IReadOnlyList<BoundExpression> elements, SyntaxNode syntax)
        => GetKnownArrayLength(elements, syntax);

    TypeSymbol CollectionExpressionServices.InferredArray(TypeSymbol element, int? length)
        => Compilation.CreateArrayTypeSymbol(element, fixedLength: length);

    BoundExpression CollectionExpressionServices.InvalidCollection(SyntaxNode syntax, TypeSymbol? invalidArray)
    {
        if (invalidArray is not null)
            ReportCannotConvertFromTypeToType("array expression",
                invalidArray.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
        return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
    }

    BoundExpression CollectionExpressionServices.DefaultCollection(SyntaxNode syntax, TypeSymbol inferredElementType,
        ImmutableArray<BoundExpression> converted)
    {
        var defaultTypes = Compilation.DefaultItemCollectionTypes;
        if (!TryResolveDefaultCollectionTypes(defaultTypes, [inferredElementType], syntax,
                out var exposedType, out var implementationType))
            return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);

        var inferredAddMethod = new SymbolQuery("Add", implementationType, IsStatic: false)
            .Lookup(this).OfType<MethodSymbol>()
            .FirstOrDefault(method => method.Parameters.Length == 1);
        if (inferredAddMethod is null || !implementationType.Constructors.Any(ctor => !ctor.IsStatic && ctor.Parameters.IsEmpty))
        {
            ReportCannotConvertFromTypeToType("collection literal", implementationType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
            return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
        }

        var collection = new BoundCollectionExpression(implementationType, converted, inferredAddMethod);
        return ConvertDefaultCollection(collection, exposedType, syntax);
    }
}
