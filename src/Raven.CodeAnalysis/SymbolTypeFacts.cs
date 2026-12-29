namespace Raven.CodeAnalysis;

internal static class SymbolTypeFacts
{
    internal static TypeSymbol? GetTypeFromSymbol(Symbol? symbol)
    {
        while (symbol is not null)
        {
            switch (symbol)
            {
                case LocalSymbol local:
                    return local.Type;
                case FieldSymbol field:
                    return field.Type;
                case PropertySymbol property:
                    return property.Type;
                case EventSymbol @event:
                    return @event.Type;
                case ParameterSymbol parameter:
                    return parameter.Type;
                // Cold queries can see a provisional return type before
                // the callable signature has been inferred.
                case LambdaSymbol lambda:
                    return lambda.DelegateType;
                case MethodSymbol { MethodKind: MethodKind.Constructor, ContainingType: { } containingType }:
                    return containingType;
                case MethodSymbol method:
                    return method.ReturnType;
                case TypeSymbol type:
                    return type;
            }

            var underlying = symbol.UnderlyingSymbol;
            if (ReferenceEquals(underlying, symbol))
                break;

            symbol = underlying;
        }

        return null;
    }
}
