using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface DictionaryExpressionServices : DictionaryElementServices, CollectionDefaultServices
{
    NamedTypeSymbol? InterfaceProvider(TypeSymbol key, TypeSymbol value);
    BoundExpression ConvertCollection(BoundExpression expression, NamedTypeSymbol target, SyntaxNode syntax, bool inferred);
    BoundExpression InvalidDictionary(SyntaxNode syntax, string? destination);
    BoundExpression BindPart(ExpressionSyntax syntax, TypeSymbol? target);
    BoundExpression ConvertPart(ExpressionSyntax syntax, BoundExpression expression, TypeSymbol target);
    void CheckSpread(ExpressionSyntax syntax, TypeSymbol source, TypeSymbol target);
}

internal static class DictionaryExpressionBinding
{
    internal static BoundExpression Bind(DictionaryExpressionServices services, DiagnosticBag diagnostics,
        SyntaxNode syntax, SeparatedSyntaxList<CollectionElementSyntax> elements, TypeSymbol? target, bool array)
    {
        if (array)
            return services.InvalidDictionary(syntax, "array element");

        for (var i = 0; i < elements.Count; i++)
        {
            if (elements[i] is not (DictionaryElementSyntax or DictionarySpreadElementSyntax or
                SpreadElementSyntax or DictionaryComprehensionElementSyntax))
                return services.InvalidDictionary(syntax, "collection element");
        }

        if (target is NamedTypeSymbol named)
        {
            if (named.TypeKind == TypeKind.Interface && Receiver(named) is { } contract)
            {
                var arguments = contract.TypeArguments;
                if (services.InterfaceProvider(arguments[0], arguments[1]) is { } provider)
                {
                    var concrete = BindTarget(services, diagnostics, syntax, elements, provider);
                    return services.ConvertCollection(concrete, named, syntax, inferred: false);
                }
            }
            return BindTarget(services, diagnostics, syntax, elements, named);
        }

        if (DictionaryElementInference.Infer(services, diagnostics, elements) is not { } types)
            return services.InvalidDictionary(syntax, null);

        var names = services.KeyedDefaults;
        TypeSymbol[] inferredArguments = [types.Key, types.Value];
        var exposedDefinition = services.LookupProvider(names.Exposed);
        NamedTypeSymbol? exposed = null;
        // A target can build its map in bulk without a default constructor or Add.
        if (names.Exposed != names.Implementation && exposedDefinition is not null && services is CollectionExpressionServices maps)
        {
            exposed = (NamedTypeSymbol)exposedDefinition.Construct(inferredArguments);
            if (maps.ResolveMapLiteral(exposed) is { } binding)
                return RuntimeMapBinding.Bind(maps, syntax, elements, exposed, binding);
        }

        if (CollectionDefaultBinding.ResolveProvider(services, syntax, names, inferredArguments, exposedDefinition, exposed) is not { } resolved)
            return services.InvalidDictionary(syntax, null);

        var dictionary = BindTarget(services, diagnostics, syntax, elements, resolved.Implementation, resolved.Add);
        return dictionary.Type?.TypeKind == TypeKind.Error
            ? dictionary : services.ConvertCollection(dictionary, resolved.Exposed, syntax, inferred: true);
    }

    private static BoundExpression BindTarget(DictionaryExpressionServices services, DiagnosticBag diagnostics,
        SyntaxNode syntax, SeparatedSyntaxList<CollectionElementSyntax> elements, NamedTypeSymbol target, MethodSymbol? insertion = null)
    {
        if ((insertion ?? CollectionDefaultBinding.FindInsertion(services, target, 2)) is not { } add)
            return services.InvalidDictionary(syntax, target.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat));

        var parameters = add.Parameters;
        var key = parameters[0].Type;
        var value = parameters[1].Type;
        var bound = ImmutableArray.CreateBuilder<DictionaryElementBinding>(elements.Count);
        for (var i = 0; i < elements.Count; i++)
        {
            switch (elements[i])
            {
                case DictionaryElementSyntax entry:
                    bound.Add(Entry(services, entry.Key, entry.Value, key, value));
                    break;
                case DictionarySpreadElementSyntax single:
                    bound.Add(Entry(services, single.Key, single.Value, key, value));
                    break;
                case SpreadElementSyntax spread:
                    var expression = services.BindPart(spread.Expression, null);
                    if (DictionaryElementInference.Spread(expression.Type) is { } pair)
                    {
                        services.CheckSpread(spread.Expression, pair.Key, key);
                        services.CheckSpread(spread.Expression, pair.Value, value);
                    }
                    else
                    {
                        diagnostics.ReportSpreadSourceMustBeEnumerable(
                            expression.Type?.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat) ?? "error",
                            spread.Expression.GetLocation());
                    }
                    bound.Add(new DictionarySpreadBinding(expression));
                    break;
                case DictionaryComprehensionElementSyntax comprehension:
                    bound.Add(ComprehensionSourceBinding.BindDictionary(services, diagnostics, comprehension, key, value));
                    break;
                default:
                    return services.InvalidDictionary(syntax, "collection element");
            }
        }
        return new BoundDictionaryExpression(target, bound.MoveToImmutable(), add);
    }

    private static DictionaryEntryBinding Entry(DictionaryExpressionServices services, ExpressionSyntax keySyntax,
        ExpressionSyntax valueSyntax, TypeSymbol keyType, TypeSymbol valueType)
    {
        var key = services.BindPart(keySyntax, keyType);
        var value = services.BindPart(valueSyntax, valueType);
        return new DictionaryEntryBinding(services.ConvertPart(keySyntax, key, keyType),
            services.ConvertPart(valueSyntax, value, valueType));
    }

    internal static bool IsCandidate(NamedTypeSymbol type) => Receiver(type) is not null || FindAdd(type) is not null;

    internal static MethodSymbol? FindAdd(NamedTypeSymbol type)
    {
        foreach (var member in type.GetMembers("Add"))
        {
            if (member is MethodSymbol { IsStatic: false, Parameters.Length: 2 } method)
                return method;
        }
        return null;
    }

    internal static NamedTypeSymbol? Receiver(NamedTypeSymbol type)
    {
        if (IsDictionary(type))
            return type;
        foreach (var contract in type.AllInterfaces)
        {
            if (IsDictionary(contract))
                return contract;
        }
        return null;
    }

    private static bool IsDictionary(NamedTypeSymbol type)
        => type.TypeArguments.Length == 2 && type.OriginalDefinition is NamedTypeSymbol definition &&
            definition.ToFullyQualifiedMetadataName() is "System.Collections.Generic.IDictionary`2" or
                "System.Collections.Generic.IReadOnlyDictionary`2";
}
