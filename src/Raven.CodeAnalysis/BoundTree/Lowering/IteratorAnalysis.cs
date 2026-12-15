using System.Collections.Generic;

namespace Raven.CodeAnalysis;

internal readonly record struct IteratorSignature(IteratorMethodKind Kind, TypeSymbol ElementType);

internal static class IteratorAnalysis
{
    internal static bool ContainsYield(BoundNode body)
    {
        var finder = new YieldFinder();
        finder.Visit(body);
        return finder.Found;
    }

    internal static TypeSymbol? InferLambdaReturnType(AsyncReturnTypeServices services, BoundNode body, bool isAsync)
    {
        var collector = new YieldCollector();
        collector.Visit(body);
        if (!collector.Found)
            return null;

        var definition = isAsync
            ? services.GetTypeByMetadataName("System.Collections.Generic.IAsyncEnumerable`1")
            : services.GetSpecialType(SpecialType.System_Collections_Generic_IEnumerable_T);
        if (definition is null || definition.TypeKind == TypeKind.Error)
            return services.ErrorTypeSymbol;

        return definition.Construct(collector.InferElementType(services));
    }

    internal static IteratorSignature Classify(AsyncReturnTypeServices services, TypeSymbol? type)
    {
        var kind = Kind(type);
        if (kind == IteratorMethodKind.None)
            return new(kind, services.ErrorTypeSymbol);
        if (type!.SpecialType is SpecialType.System_Collections_IEnumerable or SpecialType.System_Collections_IEnumerator)
            return new(kind, services.GetSpecialType(SpecialType.System_Object));

        var arguments = ((NamedTypeSymbol)type).TypeArguments;
        return new(kind, arguments.Length == 1 ? arguments[0] : services.ErrorTypeSymbol);
    }

    internal static IteratorMethodKind Kind(TypeSymbol? type)
    {
        if (type is null || type.TypeKind == TypeKind.Error)
            return IteratorMethodKind.None;

        if (type.SpecialType == SpecialType.System_Collections_IEnumerable)
            return IteratorMethodKind.Enumerable;
        if (type.SpecialType == SpecialType.System_Collections_IEnumerator)
            return IteratorMethodKind.Enumerator;
        if (type is not NamedTypeSymbol named)
            return IteratorMethodKind.None;

        var definition = named.OriginalDefinition as NamedTypeSymbol ?? named.ConstructedFrom as NamedTypeSymbol ?? named;
        return definition.SpecialType switch
        {
            SpecialType.System_Collections_Generic_IEnumerable_T => IteratorMethodKind.Enumerable,
            SpecialType.System_Collections_Generic_IEnumerator_T => IteratorMethodKind.Enumerator,
            _ => AsyncKind(definition)
        };
    }

    internal static IteratorMethodKind AsyncKind(NamedTypeSymbol definition)
    {
        var kind = definition.MetadataName switch
        {
            "IAsyncEnumerable`1" => IteratorMethodKind.AsyncEnumerable,
            "IAsyncEnumerator`1" => IteratorMethodKind.AsyncEnumerator,
            _ => IteratorMethodKind.None
        };
        return kind != IteratorMethodKind.None && definition.ContainingType is null &&
            definition.ContainingNamespace is
            {
                Name: "Generic",
                ContainingNamespace: { Name: "Collections", ContainingNamespace: { Name: "System", ContainingNamespace.IsGlobalNamespace: true } }
            } ? kind : IteratorMethodKind.None;
    }

    private sealed class YieldCollector : BoundTreeWalker
    {
        private TypeSymbol? _first;
        private List<TypeSymbol>? _multiple;

        internal bool Found { get; private set; }

        internal TypeSymbol InferElementType(AsyncReturnTypeServices services) =>
            _multiple is { } types ? TypeSymbolNormalization.GetBestCommonType(types)
                : _first ?? services.GetSpecialType(SpecialType.System_Object);

        private void Add(TypeSymbol? type)
        {
            Found = true;
            if (type is null || type.TypeKind == TypeKind.Error)
                return;

            var normalized = TypeSymbolNormalization.NormalizeForInference(type);
            if (_first is null)
                _first = normalized;
            else
                (_multiple ??= [_first]).Add(normalized);
        }

        public override void VisitYieldStatement(BoundYieldStatement node)
        {
            Add(node.Iteration?.ElementType ?? node.Expression.Type);
            base.VisitYieldStatement(node);
        }

        public override void VisitYieldExpression(BoundYieldExpression node)
        {
            Add(node.Iteration?.ElementType ?? node.Expression.Type);
            base.VisitYieldExpression(node);
        }

        public override void VisitFunctionExpression(BoundFunctionExpression node) { }
        public override void VisitFunctionStatement(BoundFunctionStatement node) { }
    }

    private sealed class YieldFinder : BoundTreeWalker
    {
        internal bool Found { get; private set; }

        public override void VisitBlockStatement(BoundBlockStatement node)
        {
            foreach (var statement in node.Statements)
            {
                VisitStatement(statement);
                if (Found)
                    break;
            }
        }

        public override void VisitStatement(BoundStatement statement)
        {
            if (!Found)
                base.VisitStatement(statement);
        }

        public override void VisitExpression(BoundExpression node)
        {
            if (!Found)
                base.VisitExpression(node);
        }

        public override void VisitYieldStatement(BoundYieldStatement node) => Found = true;
        public override void VisitYieldExpression(BoundYieldExpression node) => Found = true;

        // A nested function owns its yields.
        public override void VisitFunctionExpression(BoundFunctionExpression node) { }
        public override void VisitFunctionStatement(BoundFunctionStatement node) { }
    }
}
