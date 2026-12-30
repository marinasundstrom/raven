using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface TupleExpressionServices
{
    BoundExpression BindElement(ExpressionSyntax syntax, TypeSymbol? expected);
    BoundExpression BindMethodGroup(BoundMethodGroupExpression group, TypeSymbol target, ExpressionSyntax syntax);
    BoundExpression ConvertElement(BoundExpression value, TypeSymbol target, ArgumentSyntax argument);
}

internal static class TupleExpressionBinding
{
    internal static BoundTupleExpression Bind(TupleExpressionServices host, Compilation compilation,
        TupleExpressionSyntax syntax, TypeSymbol? target)
    {
        var arguments = syntax.Arguments;
        var count = arguments.Count;
        var elements = ImmutableArray.CreateBuilder<BoundExpression>(count);
        if (target is NamedTypeSymbol { TypeKind: TypeKind.Tuple } tuple && tuple.TupleElements.Length == count)
        {
            var fields = tuple.TupleElements;
            for (var i = 0; i < count; i++)
                elements.Add(BindTargeted(host, arguments[i], fields[i].Type));

            return new BoundTupleExpression(elements.MoveToImmutable(), tuple);
        }

        var inferred = new (string? name, TypeSymbol type)[count];
        var positions = count > 2 ? new Dictionary<string, int>(count, StringComparer.Ordinal) : null;
        for (var i = 0; i < count; i++)
        {
            var argument = arguments[i];
            var value = host.BindElement(argument.Expression, null);
            elements.Add(value);

            var name = argument.NameColon?.Name.ToValueString() ?? InferName(argument.Expression);
            if (name is not null)
            {
                // A pair needs only one comparison. For wider tuples remember the first
                // occurrence even after a collision so later inferred names also drop.
                var first = positions is null
                    ? (i == 1 && inferred[0].name == name ? 0 : i)
                    : positions.TryGetValue(name, out var previous) ? previous : i;
                if (first == i)
                    positions?.Add(name, i);
                else
                {
                    if (arguments[first].NameColon is null)
                        inferred[first].name = null;
                    if (argument.NameColon is null)
                        name = null;
                }
            }

            inferred[i] = (name, value.Type ?? compilation.ErrorTypeSymbol);
        }

        return new BoundTupleExpression(elements.MoveToImmutable(), compilation.CreateTupleTypeSymbol(inferred));
    }

    private static BoundExpression BindTargeted(TupleExpressionServices host, ArgumentSyntax argument, TypeSymbol target)
    {
        var value = host.BindElement(argument.Expression, target);
        if (target.ContainsErrorType())
            return value;

        // A method group needs a callable signature. Other conversions may depend on the constant value.
        return value is BoundMethodGroupExpression group
            ? host.BindMethodGroup(group, target, argument.Expression)
            : host.ConvertElement(value, target, argument);
    }

    private static string? InferName(ExpressionSyntax expression)
    {
        var name = expression switch
        {
            IdentifierNameSyntax identifier => identifier.Identifier.ValueText,
            MemberAccessExpressionSyntax member => member.Name.Identifier.ValueText,
            _ => null
        };
        if (name is null or "CompareTo" or "Deconstruct" or "Equals" or "GetHashCode" or "Rest" or "ToString")
            return null;
        if (name.StartsWith("Item", StringComparison.Ordinal) &&
            int.TryParse(name.AsSpan(4), out var position) && position > 0 && name == $"Item{position}")
            return null;
        return name;
    }
}
