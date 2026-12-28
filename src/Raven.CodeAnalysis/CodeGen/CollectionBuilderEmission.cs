using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

// Expanded params collections can reach emission without a bound factory.
// Use symbols because source element types may still be under construction.
internal readonly struct CollectionBuilderEmission(ExpressionGenerator host) : CollectionBuilderLookup
{
    public NamedTypeSymbol? LookupBuilder(string metadataName) => host.Compilation.GetTypeByMetadataName(metadataName);

    internal static bool TryEmit(ExpressionGenerator host, NamedTypeSymbol target, BoundCollectionExpression? node)
    {
        if (node?.CollectionSymbol is MethodSymbol)
            return false;

        var emission = new CollectionBuilderEmission(host);
        if (CollectionBuilderDiscovery.Find(emission, target) is not { } factory)
            return false;

        var elements = node?.Elements ?? Array.Empty<BoundExpression>();
        var items = elements as IReadOnlyList<BoundExpression> ?? elements.ToArray();
        var spread = items.Any(static item => item is BoundSpreadElement);
        var element = CollectionBuilderBinding.ElementType(target);
        foreach (var member in factory.Builder.GetMembers(factory.Method))
        {
            if (member is not MethodSymbol { IsStatic: true } candidate ||
                !AccessibilityUtilities.IsAccessible(candidate, host.MethodSymbol) ||
                Close(candidate, target) is not { } method)
                continue;

            var parameters = method.Parameters;
            var packed = parameters.Length == 1 && element is not null &&
                emission.TryPack(element, parameters[0].Type, items, spread);
            if (packed || (!spread && emission.TryArguments(method, items)))
            {
                host.ILGenerator.Emit(OpCodes.Call, host.GetMethodInfo(method));
                return true;
            }
        }
        return false;
    }

    private static MethodSymbol? Close(MethodSymbol candidate, NamedTypeSymbol target)
    {
        if (!candidate.TypeParameters.IsEmpty)
        {
            if (candidate.TypeParameters.Length != target.TypeArguments.Length)
                return null;
            candidate = candidate.Construct(target.TypeArguments.ToArray());
        }
        return SymbolEqualityComparer.Default.Equals(candidate.ReturnType, target) ? candidate : null;
    }

    private bool TryPack(TypeSymbol element, TypeSymbol parameter, IReadOnlyList<BoundExpression> items, bool spread)
    {
        if (parameter.Name == "ReadOnlySpan" &&
            SymbolEqualityComparer.Default.Equals(CollectionLiteralEmission.SpanElement(parameter), element))
        {
            CollectionLiteralEmission.Emit(host, new BoundCollectionExpression(parameter, items));
            return true;
        }

        // An array is assignable to object, but a scalar factory would insert it as one item.
        if (SymbolEqualityComparer.Default.Equals(parameter, element) ||
            parameter is not ArrayTypeSymbol && (!spread || !ParameterCollectionTypes.TryGetElementType(parameter, out _)))
            return false;

        var array = host.Compilation.CreateArrayTypeSymbol(element);
        var conversion = host.Compilation.ClassifyConversion(array, parameter, includeUserDefined: false);
        if (!conversion.IsImplicit || !(conversion.IsIdentity || conversion.IsReference))
            return false;

        ArrayLiteralEmission.Emit(host, element, items);
        return true;
    }

    private bool TryArguments(MethodSymbol method, IReadOnlyList<BoundExpression> items)
    {
        var parameters = method.Parameters;
        var count = parameters.Length;
        ArrayTypeSymbol? rest = null;
        if (count > 0 && parameters[^1].IsVarParams && parameters[^1].Type is ArrayTypeSymbol { IsSZArray: true } array)
        {
            rest = array;
            count--;
        }
        if (items.Count < count || (rest is null && items.Count != count))
            return false;

        // Validate the entire signature before writing any instructions.
        BoundExpression[]? converted = null;
        for (var i = 0; i < items.Count; i++)
        {
            var destination = i < count ? parameters[i].Type : rest!.ElementType;
            if (items[i].Type is not { } source)
                return false;
            if (SymbolEqualityComparer.Default.Equals(source, destination))
                continue;

            var conversion = host.Compilation.ClassifyConversion(source, destination);
            if (!conversion.IsImplicit)
                return false;
            if (!conversion.IsIdentity)
            {
                converted ??= items.ToArray();
                converted[i] = new BoundConversionExpression(items[i], destination, conversion);
            }
        }

        items = converted ?? items;
        for (var i = 0; i < count; i++)
            host.EmitExpression(items[i]);
        if (rest is not null)
            ArrayLiteralEmission.Emit(host, rest.ElementType, count == 0 ? items : items.Skip(count));
        return true;
    }
}
