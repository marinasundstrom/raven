using System.Globalization;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface StringInterpolationServices : BinaryExpressionServices
{
    TypeSymbol? Target(InterpolatedStringExpressionSyntax syntax);
    BoundExpression Formattable(InterpolatedStringExpressionSyntax syntax);
    BoundExpression Tagged(InterpolatedStringExpressionSyntax syntax, NamedTypeSymbol target);
    MethodSymbol? StringMethod(BoundExpression left, BoundExpression right, string name);
    TypeSymbol Provider(NamedTypeSymbol receiver, string name);
    BoundExpression[] Arguments(MethodSymbol method, BoundArgument[] arguments, SyntaxNode syntax);
}

internal static class StringInterpolationBinding
{
    internal static BoundExpression Bind(StringInterpolationServices host, InterpolatedStringExpressionSyntax syntax)
    {
        var target = host.Target(syntax);
        var compilation = host.Compilation;
        if (compilation.IsFormattableInterpolationTarget(target))
            return host.Formattable(syntax);
        var capture = compilation.IsInterpolationCapture(target);
        if (capture && target is NamedTypeSymbol { Name: "TaggedTemplate" } tag)
            return host.Tagged(syntax, tag);

        var writer = capture ? target as NamedTypeSymbol : compilation.InterpolationWriter;
        var stringType = compilation.GetSpecialType(SpecialType.System_String);
        BoundExpression? result = null;
        foreach (var part in InterpolationParts.Read(syntax))
        {
            var hole = part.Content as InterpolationSyntax;
            BoundExpression value;
            if (hole is not null)
            {
                value = host.Operand(hole.Expression, null);
                if (!capture && syntax.Contents.Count == 1 && hole.AlignmentExpression is null &&
                    string.IsNullOrEmpty(hole.FormatClauseToken.Text) && value.Type?.SpecialType == SpecialType.System_String)
                    return value;
            }
            else if (part.Content is InterpolatedStringTextSyntax)
                value = Text(stringType, part.Text!);
            else
            {
                host.Diagnostics.ReportInvalidExpressionTerm(part.Content.ToString(), part.Content.GetLocation());
                return new BoundErrorExpression(stringType, reason: BoundExpressionReason.TypeMismatch);
            }

            // Bind later holes for diagnostics even if the accumulator has failed.
            if (result is BoundErrorExpression)
                continue;
            if (value is BoundErrorExpression)
            {
                result = value;
                continue;
            }

            var clause = hole?.FormatClauseToken.Text ?? string.Empty;
            var width = hole?.AlignmentExpression;
            var alignment = 0;
            if (width is not null)
            {
                if (!host.Constant(host.Operand(width, null), width, out var constant) || constant is not int signedWidth)
                {
                    host.Diagnostics.ReportInvalidExpressionTerm(width.ToString(), width.GetLocation());
                    result = Error(host);
                    continue;
                }
                alignment = signedWidth;
            }
            if (clause.Length != 0 && (clause[0] != ':' || clause.Contains('{') || clause.Contains('}')))
            {
                host.Diagnostics.ReportInvalidExpressionTerm(clause, part.Content.GetLocation());
                result = Error(host);
                continue;
            }

            var formatted = clause.Length != 0 || width is not null;
            if (writer is null)
            {
                if (formatted)
                {
                    var widthText = width is null ? "" : "," + alignment.ToString(CultureInfo.InvariantCulture);
                    var template = Text(stringType, "{0" + widthText + clause + "}");
                    var method = host.StringMethod(template, value, "Format");
                    if (method is null)
                    {
                        result = Missing(host, "String.Format", 2, part.Content);
                        continue;
                    }
                    value = new BoundInvocationExpression(method, host.Arguments(method, [Argument(template), Argument(value)], part.Content));
                }
                result = Concat(host, syntax, stringType, result, value);
                continue;
            }

            result ??= Call(host, syntax, writer, "Begin", null, []);
            if (capture && hole is not null)
            {
                var name = Text(stringType, hole.Expression is IdentifierNameSyntax id ? id.Identifier.ValueText : string.Empty);
                result = formatted
                    ? Call(host, syntax, writer, "AppendFormattedHole", result,
                        [Argument(name), Argument(value), Format(stringType, clause), Width(host, alignment)])
                    : Call(host, syntax, writer, "AppendHole", result, [Argument(name), Argument(value)]);
            }
            else if (formatted)
                result = Call(host, syntax, writer, "AppendFormatted", result,
                    [Argument(value), Format(stringType, clause), Width(host, alignment)]);
            else
            {
                // Preserve implicit conversions to string when choosing the writer overload.
                var asText = hole is null || value.Type?.SpecialType == SpecialType.System_String ||
                    host.StringMethod(Text(stringType, string.Empty), value, "Concat")?.Parameters[1].Type.SpecialType == SpecialType.System_String;
                result = Call(host, syntax, writer, asText ? "AppendText" : "AppendValue", result, [Argument(value)]);
            }
        }

        if (writer is null || result is null || result is BoundErrorExpression)
            return result ?? Text(stringType, string.Empty);
        return Call(host, syntax, writer, "Finish", result, []);
    }

    private static BoundExpression Concat(StringInterpolationServices host, InterpolatedStringExpressionSyntax syntax,
        TypeSymbol stringType, BoundExpression? left, BoundExpression right)
    {
        if (left is null)
        {
            if (right.Type?.SpecialType == SpecialType.System_String)
                return right;
            left = Text(stringType, string.Empty);
        }
        else
        {
            if (left.Type is null or { TypeKind: TypeKind.Error } || right.Type is null or { TypeKind: TypeKind.Error })
                return Error(host);
            if (BinaryExpressionBinding.FoldStrings(host, left, right) is { } folded)
                return folded;
        }

        return host.Concat(left, right, syntax) ?? Missing(host, "String.Concat", 2, syntax);
    }

    private static BoundExpression Call(StringInterpolationServices host, InterpolatedStringExpressionSyntax syntax,
        NamedTypeSymbol writer, string name, BoundExpression? receiver, BoundArgument[] arguments)
    {
        if (receiver is BoundErrorExpression)
            return receiver;

        var provider = host.Provider(receiver?.Type as NamedTypeSymbol ?? writer, name);
        foreach (var member in provider.GetMembers(name))
        {
            if (member is MethodSymbol method && method.IsStatic == (receiver is null) && method.Parameters.Length == arguments.Length)
                return new BoundInvocationExpression(method, host.Arguments(method, arguments, syntax), receiver);
        }
        return Missing(host, writer.Name + "." + name, arguments.Length, syntax);
    }

    private static BoundLiteralExpression Text(TypeSymbol type, string value)
        => new(BoundLiteralExpressionKind.StringLiteral, value, type);

    private static BoundArgument Argument(BoundExpression value) => new(value, RefKind.None, null);

    private static BoundArgument Format(TypeSymbol type, string clause)
        => Argument(Text(type, clause.Length == 0 ? string.Empty : clause.Substring(1)));

    private static BoundArgument Width(StringInterpolationServices host, int alignment)
        => Argument(new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, alignment,
            host.Compilation.GetSpecialType(SpecialType.System_Int32)));

    private static BoundExpression Missing(StringInterpolationServices host, string method, int count, SyntaxNode syntax)
    {
        host.Diagnostics.ReportNoOverloadForMethod("method", method, count, syntax.GetLocation());
        return Error(host);
    }

    private static BoundErrorExpression Error(StringInterpolationServices host)
        => new(host.ErrorType, reason: BoundExpressionReason.OtherError);
}
