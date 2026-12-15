using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface DeconstructPatternServices
{
    TypeSymbol ErrorType { get; }
    TypeSymbol AccessibleType(TypeSymbol type, Location location);
    BoundPattern BindElement(PositionalPatternElementSyntax element, TypeSymbol? type, SyntaxKind? keyword, bool bindDesignation);
    BoundDesignator? BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type);
}

internal static class DeconstructPatternBinding
{
    internal static BoundDeconstructPattern Bind(DeconstructPatternServices services, DiagnosticBag diagnostics,
        SeparatedSyntaxList<PositionalPatternElementSyntax> elements, MethodSymbol method, TypeSymbol input,
        TypeSymbol? narrowed, VariableDesignationSyntax? designation, SyntaxKind? keyword)
    {
        var parameters = method.Parameters;
        var offset = method.IsExtensionMethod ? 1 : 0;
        var receiver = offset == 0 ? method.ContainingType : parameters[0].Type;
        var count = parameters.Length - offset;
        var ordered = ImmutableArray.CreateBuilder<BoundPattern>(count);
        BoundPattern?[]? slots = null;
        Dictionary<string, int>? names = null;
        var next = 0;

        // Bind in source order. Only named patterns need a parameter map and reorder buffer.
        foreach (var element in elements)
        {
            int index;
            if (element.NameColon?.Name is { Identifier.IsMissing: false } label &&
                !string.IsNullOrEmpty(label.Identifier.ValueText))
            {
                if (names is null)
                {
                    names = new Dictionary<string, int>(count, StringComparer.Ordinal);
                    slots = new BoundPattern?[count];
                    for (var i = 0; i < count; i++)
                        names.TryAdd(parameters[i + offset].Name, i);
                }

                var name = label.Identifier.ValueText;
                if (!names.TryGetValue(name, out index))
                {
                    diagnostics.ReportPropertyPatternMemberNotFound(name,
                        receiver.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), label.GetLocation());
                    services.BindElement(element, services.ErrorType, keyword, false);
                    continue;
                }

                if (index < ordered.Count || slots![index] is not null)
                {
                    diagnostics.ReportDuplicatePropertyPatternMember(name, label.GetLocation());
                    var duplicate = services.AccessibleType(parameters[index + offset].Type, element.GetLocation());
                    services.BindElement(element, duplicate, keyword, false);
                    continue;
                }
            }
            else
            {
                while (next < count && slots?[next] is not null)
                    next++;

                if (next >= count)
                {
                    services.BindElement(element, keyword is null ? null : services.ErrorType, keyword, false);
                    continue;
                }

                index = next++;
            }

            var expected = services.AccessibleType(parameters[index + offset].Type, element.GetLocation());
            var pattern = services.BindElement(element, expected, keyword, true);
            if (slots is null)
                ordered.Add(pattern);
            else
                slots[index] = pattern;
        }

        for (var i = ordered.Count; i < count; i++)
        {
            var argument = slots?[i];
            if (argument is null)
            {
                var location = elements.Count > 0 ? elements[0].GetLocation() : Location.None;
                var type = services.AccessibleType(parameters[i + offset].Type, location);
                argument = new BoundDiscardPattern(type, BoundExpressionReason.TypeMismatch);
            }

            ordered.Add(argument);
        }

        var designator = keyword is null ? services.BindDesignation(designation, narrowed ?? input) : null;
        return new BoundDeconstructPattern(input, receiver, narrowed, method, ordered.MoveToImmutable(), designator);
    }
}
