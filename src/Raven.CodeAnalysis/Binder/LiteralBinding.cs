using System.Globalization;
using System.Text;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface LiteralBindingServices
{
    Compilation Compilation { get; }
    DiagnosticBag Diagnostics { get; }
    TypeSymbol? LiteralTarget(ExpressionSyntax syntax);
    TypeSymbol ResolveDefaultType(TypeSyntax syntax);
    bool InvalidDefaultReturn(TypeSymbol type, BoundExpression expression, DefaultExpressionSyntax syntax);
}

internal static class LiteralBinding
{
    internal static BoundExpression Bind(LiteralBindingServices host, LiteralExpressionSyntax syntax)
    {
        var compilation = host.Compilation;
        if (syntax.Kind == SyntaxKind.NullLiteralExpression)
        {
            var target = host.LiteralTarget(syntax);
            if (target is not null &&
                compilation.ClassifyConversion(compilation.NullTypeSymbol, target) is { Exists: true, IsImplicit: true })
                return compilation.BoundNodeFactory.NullLiteral(target);

            return compilation.BoundNodeFactory.NullLiteral();
        }

        var token = syntax.Token;
        var payload = token.Value;
        // An unterminated character has no decoded value. The lexer already reported it.
        if (payload is null && syntax.Kind == SyntaxKind.CharacterLiteralExpression && token.ContainsDiagnostics)
            return compilation.BoundNodeFactory.ErrorExpression(reason: BoundExpressionReason.TypeMismatch);

        var value = payload ?? token.Text;
        if (value is EncodedStringLiteralValue encoded)
            return BindEncoded(compilation, host.Diagnostics, syntax, encoded);

        if (syntax.Kind == SyntaxKind.CharacterLiteralExpression && !IsValidCharacter(value, compilation.Options))
            return Invalid(host, syntax);

        var type = value switch
        {
            byte => SpecialType.System_Byte,
            int => SpecialType.System_Int32,
            long => SpecialType.System_Int64,
            float => SpecialType.System_Single,
            double => SpecialType.System_Double,
            decimal => SpecialType.System_Decimal,
            bool => SpecialType.System_Boolean,
            char or Rune or GraphemeLiteralValue => SpecialType.System_Char,
            string => SpecialType.System_String,
            _ => SpecialType.None
        };

        BoundLiteralExpressionKind? kind = syntax.Kind switch
        {
            SyntaxKind.NumericLiteralExpression => BoundLiteralExpressionKind.NumericLiteral,
            SyntaxKind.StringLiteralExpression => BoundLiteralExpressionKind.StringLiteral,
            SyntaxKind.CharacterLiteralExpression => BoundLiteralExpressionKind.CharLiteral,
            SyntaxKind.TrueLiteralExpression => BoundLiteralExpressionKind.TrueLiteral,
            SyntaxKind.FalseLiteralExpression => BoundLiteralExpressionKind.FalseLiteral,
            _ => null
        };

        if (type == SpecialType.None || kind is null)
            return Invalid(host, syntax);

        return new BoundLiteralExpression(kind.Value, value, compilation.GetSpecialType(type));
    }

    private static BoundExpression Invalid(LiteralBindingServices host, LiteralExpressionSyntax syntax)
    {
        host.Diagnostics.ReportInvalidExpressionTerm(syntax.Token.Text, syntax.GetLocation());
        return host.Compilation.BoundNodeFactory.ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
    }

    internal static bool IsValidCharacter(object? value, CompilationOptions options) => value switch
    {
        char ch => !char.IsSurrogate(ch) || (!options.UseGraphemeChar && !options.UseUnicodeScalarChar),
        Rune => options.UseGraphemeChar || options.UseUnicodeScalarChar,
        GraphemeLiteralValue grapheme => options.UseGraphemeChar && IsSingleGrapheme(grapheme.Text),
        _ => false
    };

    private static bool IsSingleGrapheme(string text)
    {
        if (text.Length == 0 || StringInfo.GetNextTextElementLength(text) != text.Length)
            return false;

        // Segmentation treats unpaired surrogates as replacement characters.
        for (var i = 0; i < text.Length; i++)
        {
            if (!char.IsSurrogate(text[i]))
                continue;
            if (!char.IsSurrogatePair(text, i))
                return false;
            i++;
        }
        return true;
    }

    private static BoundExpression BindEncoded(Compilation compilation, DiagnosticBag diagnostics,
        LiteralExpressionSyntax syntax, EncodedStringLiteralValue encoded)
    {
        var item = compilation.GetSpecialType(SpecialType.System_Byte);
        var array = compilation.CreateArrayTypeSymbol(item);
        if (encoded.ContainsInterpolation)
        {
            diagnostics.ReportEncodedStringLiteralInterpolationNotSupported(syntax.GetLocation());
            return compilation.BoundNodeFactory.ErrorExpression(array, reason: BoundExpressionReason.TypeMismatch);
        }

        byte[] bytes;
        if (encoded.Encoding == EncodedStringLiteralEncoding.Utf8)
        {
            bytes = Encoding.UTF8.GetBytes(encoded.Text);
        }
        else
        {
            foreach (var rune in encoded.Text.EnumerateRunes())
            {
                if (rune.IsAscii)
                    continue;

                diagnostics.ReportEncodedStringLiteralAsciiOutOfRange(rune.ToString(), syntax.GetLocation());
                return compilation.BoundNodeFactory.ErrorExpression(array, reason: BoundExpressionReason.TypeMismatch);
            }
            bytes = Encoding.ASCII.GetBytes(encoded.Text);
        }

        var elements = new BoundExpression[bytes.Length];
        for (var i = 0; i < bytes.Length; i++)
            elements[i] = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, bytes[i], item);

        return new BoundCollectionExpression(array, elements);
    }

    internal static BoundExpression BindDefault(LiteralBindingServices host, DefaultExpressionSyntax syntax)
    {
        if (syntax.Type is TypeSyntax explicitType)
            return new BoundDefaultValueExpression(host.ResolveDefaultType(explicitType).GetDefaultValueType());

        var target = host.LiteralTarget(syntax);
        if (target is null)
            host.Diagnostics.ReportDefaultLiteralRequiresTargetType(syntax.GetLocation());

        if (target is null || target.TypeKind == TypeKind.Error)
            return host.Compilation.BoundNodeFactory.ErrorExpression(reason: BoundExpressionReason.TypeMismatch);

        var expression = new BoundDefaultValueExpression(target.GetDefaultValueType());
        if (syntax.Parent is ArrowExpressionClauseSyntax && host.InvalidDefaultReturn(target, expression, syntax))
            return new BoundErrorExpression(target, null, BoundExpressionReason.OtherError);

        return expression;
    }
}
