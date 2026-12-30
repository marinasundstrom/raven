using System.Globalization;
using System.Text;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class LiteralHoverPreviewFormatter
{
    private static readonly SymbolDisplayFormat PlainTypeFormat = SymbolDisplayFormat.RavenSignatureFormat
        .WithTypeQualificationStyle(SymbolDisplayTypeQualificationStyle.NameOnly)
        .WithKindOptions(SymbolDisplayKindOptions.None);

    public static bool TryCreatePreview(SemanticModel semanticModel, SyntaxToken token, out string preview, out TextSpan span)
    {
        preview = string.Empty;
        span = default;
        if (token.Parent is not { } parent)
            return false;

        if (parent.FirstAncestorOrSelf<DefaultExpressionSyntax>() is { } expression)
        {
            var defaultType = semanticModel.GetTypeInfo(expression).Type ?? ParameterType(semanticModel, expression);
            var value = DefaultValue(defaultType);
            var fallback = expression.Type ?? (value is null ? ParameterAnnotation(expression) : null);
            var display = defaultType is { TypeKind: not TypeKind.Error }
                ? defaultType.ToDisplayString(PlainTypeFormat)
                : fallback?.ToString();
            if (string.IsNullOrWhiteSpace(display))
                return false;

            value ??= DefaultValue(fallback);
            preview = value is null ? $"default({display})" : $"default({display}) = {value}";
            span = expression.Span;
            return true;
        }

        if (parent is not LiteralExpressionSyntax literal ||
            semanticModel.GetTypeInfo(literal).Type?.UnwrapLiteralType() is not { } literalType ||
            LiteralValue(token) is not { } text)
            return false;

        var name = literalType.ToDisplayString(PlainTypeFormat);
        preview = string.Equals(token.Text, text, StringComparison.Ordinal)
            ? $"{token.Text}: {name}"
            : $"{token.Text}: {name} = {text}";
        span = literal.Span;
        return true;
    }

    private static TypeSymbol? ParameterType(SemanticModel model, DefaultExpressionSyntax expression)
    {
        // Prefer a declared symbol at any level before falling back to annotations.
        foreach (var node in expression.AncestorsAndSelf())
        {
            if (node is ParameterSyntax parameter && model.GetDeclaredSymbol(parameter) is ParameterSymbol symbol)
                return symbol.Type;
        }
        foreach (var node in expression.AncestorsAndSelf())
        {
            if (node is ParameterSyntax { TypeAnnotation.Type: { } annotation } &&
                model.GetTypeInfo(annotation).Type is { } resolved)
                return resolved;
        }
        return null;
    }

    private static TypeSyntax? ParameterAnnotation(DefaultExpressionSyntax expression)
    {
        foreach (var node in expression.AncestorsAndSelf())
        {
            if (node is ParameterSyntax { TypeAnnotation.Type: { } annotation })
                return annotation;
        }
        return null;
    }

    private static string? DefaultValue(TypeSymbol? symbol)
    {
        if (symbol is null or { TypeKind: TypeKind.Error })
            return null;
        if (symbol.TypeKind is TypeKind.Nullable or TypeKind.Null || symbol.IsReferenceType)
            return "null";

        return symbol.SpecialType switch
        {
            SpecialType.System_Boolean => "false",
            SpecialType.System_Char => "'\\0'",
            SpecialType.System_Single or SpecialType.System_Double => "0.0",
            SpecialType.System_SByte or SpecialType.System_Byte or SpecialType.System_Int16 or SpecialType.System_UInt16 or
                SpecialType.System_Int32 or SpecialType.System_UInt32 or SpecialType.System_Int64 or SpecialType.System_UInt64 or
                SpecialType.System_IntPtr or SpecialType.System_UIntPtr or SpecialType.System_Decimal => "0",
            _ when symbol.TypeKind == TypeKind.Unit => "()",
            _ => null
        };
    }

    private static string? DefaultValue(TypeSyntax? syntax) => syntax switch
    {
        NullableTypeSyntax => "null",
        UnitTypeSyntax => "()",
        PredefinedTypeSyntax predefined => predefined.Keyword.Kind switch
        {
            SyntaxKind.BoolKeyword => "false",
            SyntaxKind.CharKeyword => "'\\0'",
            SyntaxKind.FloatKeyword or SyntaxKind.DoubleKeyword => "0.0",
            SyntaxKind.SByteKeyword or SyntaxKind.ByteKeyword or SyntaxKind.ShortKeyword or SyntaxKind.UShortKeyword or
                SyntaxKind.IntKeyword or SyntaxKind.UIntKeyword or SyntaxKind.LongKeyword or SyntaxKind.ULongKeyword or
                SyntaxKind.DecimalKeyword => "0",
            SyntaxKind.StringKeyword or SyntaxKind.ObjectKeyword => "null",
            _ => null
        },
        _ => null
    };

    private static string? LiteralValue(SyntaxToken token)
    {
        var value = token.Value;
        return value switch
        {
            EncodedStringLiteralValue encoded => $"{QuoteAndEscape(encoded.Text)} ({(encoded.Encoding == EncodedStringLiteralEncoding.Utf8 ? "utf8" : "ascii")})",
            string text when token.IsKind(SyntaxKind.StringLiteralToken) && token.Text.EndsWith("u8", StringComparison.Ordinal) => $"{QuoteAndEscape(text)} (utf8)",
            string text when token.IsKind(SyntaxKind.StringLiteralToken) && token.Text.EndsWith("ascii", StringComparison.Ordinal) => $"{QuoteAndEscape(text)} (ascii)",
            string text => QuoteAndEscape(text),
            char ch => QuoteAndEscape(ch.ToString(), '\''),
            bool flag => flag ? "true" : "false",
            float f => f.ToString("R", CultureInfo.InvariantCulture),
            double d => d.ToString("R", CultureInfo.InvariantCulture),
            decimal m => m.ToString(CultureInfo.InvariantCulture),
            sbyte or byte or short or ushort or int or uint or long or ulong => Convert.ToString(value, CultureInfo.InvariantCulture),
            null when token.IsKind(SyntaxKind.NullKeyword) => "null",
            null => null,
            _ => value.ToString() ?? string.Empty
        };
    }

    private static string QuoteAndEscape(string value, char quote = '"')
    {
        var builder = new StringBuilder(value.Length + 2);
        builder.Append(quote);
        foreach (var ch in value)
        {
            _ = ch switch
            {
                '\\' => builder.Append("\\\\"),
                _ when ch == quote => builder.Append('\\').Append(ch),
                '\n' => builder.Append("\\n"),
                '\r' => builder.Append("\\r"),
                '\t' => builder.Append("\\t"),
                '\0' => builder.Append("\\0"),
                _ when char.IsControl(ch) => builder.Append("\\u").Append(((int)ch).ToString("X4", CultureInfo.InvariantCulture)),
                _ => builder.Append(ch)
            };
        }
        return builder.Append(quote).ToString();
    }
}
