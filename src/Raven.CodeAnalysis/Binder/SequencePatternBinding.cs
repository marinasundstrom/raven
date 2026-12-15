using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using ElementKind = Raven.CodeAnalysis.BoundPositionalPattern.SequenceElementKind;

namespace Raven.CodeAnalysis;

internal interface SequencePatternServices
{
    TypeSymbol ErrorType { get; }
    TypeSymbol? GetElementType(TypeSymbol input);
    TypeSymbol GetSliceType(TypeSymbol input, TypeSymbol element, int? length);
    BoundPattern BindElement(PatternSyntax syntax, TypeSymbol type, SyntaxKind? keyword);
    BoundDesignator? BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type);
    void ReportInvalidDeconstruction(TypeSymbol type, Location location);
}

internal static class SequencePatternBinding
{
    internal static BoundPositionalPattern Bind(SequencePatternServices services, DiagnosticBag diagnostics,
        SequencePatternSyntax syntax, TypeSymbol input, SyntaxKind? keyword)
    {
        var source = keyword is null ? input.GetNonNullableType() : input;
        var item = services.GetElementType(source);
        var patternType = input;
        var reason = BoundExpressionReason.None;
        if (item is null)
        {
            if (keyword is null)
            {
                if (input.TypeKind != TypeKind.Error)
                    diagnostics.ReportMatchExpressionArmPatternInvalid("for a sequence pattern",
                        input.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
                reason = BoundExpressionReason.TypeMismatch;
            }
            else if (input.TypeKind != TypeKind.Error)
            {
                services.ReportInvalidDeconstruction(input, syntax.GetLocation());
                patternType = services.ErrorType;
            }

            item = services.ErrorType;
        }

        var elements = syntax.Elements;
        var widths = ImmutableArray.CreateBuilder<int>(elements.Count);
        var kinds = ImmutableArray.CreateBuilder<ElementKind>(elements.Count);
        var rest = -1;
        var requiredWidth = 0;
        var valid = true;
        for (var i = 0; i < elements.Count; i++)
        {
            var element = elements[i];
            var prefix = element.Prefix;
            var kind = ElementKind.Single;
            var width = 1;
            if (prefix.OperatorToken.Kind is SyntaxKind.DotDotToken or SyntaxKind.DotDotDotToken)
            {
                var token = prefix.SegmentLengthToken;
                if (token.Kind != SyntaxKind.NumericLiteralToken)
                {
                    if (rest < 0)
                        rest = i;
                    widths.Add(-1);
                    kinds.Add(ElementKind.RestSegment);
                    continue;
                }

                kind = ElementKind.FixedSegment;
                width = token.Value is int size ? size : -1;
            }

            if (width < 0 || width > int.MaxValue - requiredWidth)
            {
                diagnostics.ReportNumericLiteralOutOfRange(element.GetLocation());
                valid = false;
                width = 0;
            }

            requiredWidth += width;
            widths.Add(width);
            kinds.Add(kind);
        }

        var fixedLength = (source as ArrayTypeSymbol)?.FixedLength;
        if (valid && keyword is not null && fixedLength is int length &&
            (rest < 0 ? requiredWidth != length : requiredWidth > length))
            diagnostics.ReportPositionalDeconstructionElementCountMismatch(requiredWidth, length, syntax.GetLocation());

        var bound = ImmutableArray.CreateBuilder<BoundPattern>(elements.Count);
        for (var i = 0; i < elements.Count; i++)
        {
            var expected = item;
            if (kinds[i] != ElementKind.Single)
            {
                int? sliceLength = null;
                if (valid && fixedLength is int size)
                {
                    if (kinds[i] == ElementKind.FixedSegment)
                        sliceLength = widths[i];
                    else if (size >= requiredWidth)
                        sliceLength = size - requiredWidth;
                }

                expected = services.GetSliceType(source, item, sliceLength);
            }

            bound.Add(services.BindElement(elements[i].Pattern, expected, keyword));
        }

        var designator = keyword is null ? services.BindDesignation(syntax.Designation, input) : null;
        return new BoundPositionalPattern(patternType, bound.MoveToImmutable(), designator, reason,
            rest, widths.MoveToImmutable(), kinds.MoveToImmutable(), isSequence: true);
    }
}
