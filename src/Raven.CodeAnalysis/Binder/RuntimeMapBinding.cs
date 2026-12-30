using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

internal static class RuntimeMapBinding
{
    internal static BoundExpression Bind(CollectionExpressionServices services, SyntaxNode syntax,
        SeparatedSyntaxList<CollectionElementSyntax> elements, NamedTypeSymbol target, MapLiteralBinding binding)
    {
        var types = target.TypeArguments;
        // Capture the list once, then each key and value before adding its pair.
        var statements = ImmutableArray.CreateBuilder<BoundStatement>(2 + 3 * elements.Count);
        var items = Capture(services, syntax, statements, "entries", new BoundObjectCreationExpression(binding.ListConstructor, []));
        foreach (var element in elements)
        {
            ExpressionSyntax keySyntax, valueSyntax;
            switch (element)
            {
                case DictionaryElementSyntax entry:
                    (keySyntax, valueSyntax) = (entry.Key, entry.Value);
                    break;
                case DictionarySpreadElementSyntax spread:
                    (keySyntax, valueSyntax) = (spread.Key, spread.Value);
                    break;
                default:
                    return services.InvalidMapElement(element, target);
            }

            var key = Capture(services, syntax, statements, "key", BindPart(services, keySyntax, types[0]));
            var value = Capture(services, syntax, statements, "value", BindPart(services, valueSyntax, types[1]));
            var pair = new BoundObjectCreationExpression(binding.PairConstructor, [key, value]);
            statements.Add(new BoundExpressionStatement(new BoundInvocationExpression(binding.AddPair, [pair], items)));
        }

        // The checked bulk constructor detects duplicate keys after all entries have been evaluated.
        var result = new BoundObjectCreationExpression(binding.MapConstructor, [items, new BoundPropertyAccess(binding.Comparer)]);
        statements.Add(new BoundExpressionStatement(services.ConvertCollection(result, target, syntax, inferred: false)));
        return new BoundBlockExpression(statements.MoveToImmutable(), target);
    }

    private static BoundExpression BindPart(DictionaryExpressionServices services, ExpressionSyntax syntax, TypeSymbol type)
        => services.ConvertPart(syntax, services.BindPart(syntax, type), type);

    private static BoundLocalAccess Capture(CollectionExpressionServices services, SyntaxNode syntax,
        ImmutableArray<BoundStatement>.Builder statements, string name, BoundExpression value)
    {
        var local = services.MapTemporary(name, value, syntax);
        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, value)]));
        return new BoundLocalAccess(local);
    }
}
