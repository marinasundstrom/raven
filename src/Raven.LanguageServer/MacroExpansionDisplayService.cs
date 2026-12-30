using System.Collections.Generic;
using System.Linq;
using System.Text;

using OmniSharp.Extensions.LanguageServer.Protocol.Models;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.LanguageServer;

using LspRange = OmniSharp.Extensions.LanguageServer.Protocol.Models.Range;

internal static class MacroExpansionDisplayService
{
    internal readonly record struct MacroExpansionDisplay(
        string MacroName,
        string InvocationDisplay,
        TextSpan Span,
        string PreviewText,
        string FullText);

    public static bool TryCreateForOffset(
        SourceText sourceText,
        SemanticModel semanticModel,
        SyntaxNode root,
        int offset,
        out MacroExpansionDisplay display)
    {
        display = default;

        var attribute = FindMacroAttachment(root, offset);
        if (attribute is not null)
            return TryCreateDisplay(semanticModel, attribute, out display);

        var macroExpression = FindFreestandingMacroExpression(root, offset);
        if (macroExpression is not null)
            return TryCreateDisplay(semanticModel, macroExpression, out display);

        var memberMacro = FindFreestandingMemberMacro(root, offset);
        if (memberMacro is not null)
            return TryCreateDisplay(semanticModel, memberMacro, out display);

        var macroDeclaration = FindFreestandingMacroDeclaration(root, offset);
        return macroDeclaration is not null &&
            TryCreateDisplay(semanticModel, macroDeclaration, out display);
    }

    public static bool TryCreateForRange(
        SourceText sourceText,
        SemanticModel semanticModel,
        SyntaxNode root,
        LspRange range,
        out MacroExpansionDisplay display)
    {
        display = default;

        var start = PositionHelper.ToOffset(sourceText, range.Start);
        var end = PositionHelper.ToOffset(sourceText, range.End);
        if (end < start)
            (start, end) = (end, start);

        var attribute = FindMacroAttachment(root, start)
            ?? FindMacroAttachment(root, start + ((end - start) / 2))
            ?? FindMacroAttachment(root, end)
            ?? FindMacroAttachment(root, end > start ? end - 1 : end)
            ?? root.DescendantNodes()
                .OfType<DeclarationAttachmentSyntax>()
                .FirstOrDefault(attributeSyntax =>
                    attributeSyntax.TryGetMacroName(out _) &&
                    Intersects(GetInvocationHeadSpan(attributeSyntax), start, end));

        if (attribute is not null)
            return TryCreateDisplay(semanticModel, attribute, out display);

        var macroExpression = FindFreestandingMacroExpression(root, start)
            ?? FindFreestandingMacroExpression(root, start + ((end - start) / 2))
            ?? FindFreestandingMacroExpression(root, end)
            ?? FindFreestandingMacroExpression(root, end > start ? end - 1 : end)
            ?? root.DescendantNodes()
                .OfType<FreestandingMacroExpressionSyntax>()
                .FirstOrDefault(expressionSyntax =>
                    Intersects(GetInvocationHeadSpan(expressionSyntax), start, end));

        if (macroExpression is not null)
            return TryCreateDisplay(semanticModel, macroExpression, out display);

        var memberMacro = FindFreestandingMemberMacro(root, start)
            ?? FindFreestandingMemberMacro(root, end)
            ?? root.DescendantNodes().OfType<FreestandingMacroMemberDeclarationSyntax>()
                .FirstOrDefault(member => Intersects(member.Name.Span, start, end));
        if (memberMacro is not null)
            return TryCreateDisplay(semanticModel, memberMacro, out display);

        var macroDeclaration = FindFreestandingMacroDeclaration(root, start)
            ?? FindFreestandingMacroDeclaration(root, start + ((end - start) / 2))
            ?? FindFreestandingMacroDeclaration(root, end)
            ?? FindFreestandingMacroDeclaration(root, end > start ? end - 1 : end)
            ?? root.DescendantNodes()
                .OfType<FreestandingMacroDeclarationSyntax>()
                .FirstOrDefault(declarationSyntax =>
                    Intersects(declarationSyntax.Name.Span, start, end));

        return macroDeclaration is not null &&
            TryCreateDisplay(semanticModel, macroDeclaration, out display);
    }

    private static bool TryCreateDisplay(
        SemanticModel semanticModel,
        DeclarationAttachmentSyntax attribute,
        out MacroExpansionDisplay display)
    {
        display = default;

        var expandedNodes = semanticModel.GetExpandedDeclaration(attribute);
        if (expandedNodes.IsDefaultOrEmpty)
            return false;

        var sections = expandedNodes.Select(FormatNode).ToList();

        if (sections.Count == 0)
            return false;

        attribute.TryGetMacroName(out var macroName);
        var fullText = string.Join("\n\n", sections.Where(static section => !string.IsNullOrWhiteSpace(section)));
        var previewText = CreatePreview(fullText);

        display = new MacroExpansionDisplay(
            macroName ?? attribute.Name.ToString(),
            attribute is MacroClauseSyntax ? $"{macroName}!" : $"#[{macroName}]",
            attribute.Span,
            previewText,
            fullText);
        return true;
    }

    private static bool TryCreateDisplay(
        SemanticModel semanticModel,
        FreestandingMacroExpressionSyntax macroExpression,
        out MacroExpansionDisplay display)
    {
        display = default;

        var expansion = semanticModel.GetMacroExpansion(macroExpression);
        if (expansion?.Node is not { } expandedNode)
            return false;

        if (!macroExpression.TryGetMacroName(out var macroName))
            macroName = macroExpression.Name.ToString();

        var fullText = FormatNode(expandedNode);
        if (string.IsNullOrWhiteSpace(fullText))
            return false;

        display = new MacroExpansionDisplay(
            macroName,
            CreateInvocationDisplay(macroExpression, macroName),
            macroExpression.Span,
            CreatePreview(fullText),
            fullText);
        return true;
    }

    private static bool TryCreateDisplay(
        SemanticModel semanticModel,
        FreestandingMacroDeclarationSyntax macroDeclaration,
        out MacroExpansionDisplay display)
    {
        display = default;

        var expansion = semanticModel.GetMacroExpansion(macroDeclaration);
        var nodes = expansion?.HasMemberExpansion == true
            ? expansion.Members.Cast<SyntaxNode>()
            : expansion?.Node is { } node
                ? [node]
                : [];
        var fullText = string.Join("\n\n", nodes.Select(FormatNode));
        if (string.IsNullOrWhiteSpace(fullText))
            return false;

        if (!macroDeclaration.TryGetMacroName(out var macroName))
            macroName = macroDeclaration.Name.ToString();

        var body = macroDeclaration.TokenTree is null ? string.Empty : " { ... }";
        display = new MacroExpansionDisplay(
            macroName,
            $"{macroName}! {macroDeclaration.Header.ToString().Trim()}{body}",
            macroDeclaration.Name.Span,
            CreatePreview(fullText),
            fullText);
        return true;
    }

    private static bool TryCreateDisplay(
        SemanticModel semanticModel,
        FreestandingMacroMemberDeclarationSyntax macroDeclaration,
        out MacroExpansionDisplay display)
    {
        display = default;

        var expansion = semanticModel.GetMacroExpansion(macroDeclaration);
        var nodes = expansion?.HasMemberExpansion == true
            ? expansion.Members.Cast<SyntaxNode>()
            : expansion?.Node is { } node
                ? [node]
                : [];
        var fullText = string.Join("\n\n", nodes.Select(FormatNode));
        if (string.IsNullOrWhiteSpace(fullText))
            return false;

        if (!macroDeclaration.TryGetMacroName(out var macroName))
            macroName = macroDeclaration.Name.ToString();

        var input = macroDeclaration.Carrier switch
        {
            ParenthesizedMacroCarrierSyntax => "(...)",
            ExpressionHeaderMacroCarrierSyntax header => $" {header.Expression}",
            _ => string.Empty
        };
        var body = macroDeclaration.TokenTree is null ? string.Empty : " { ... }";
        display = new MacroExpansionDisplay(
            macroName,
            $"{macroName}!{input}{body}",
            macroDeclaration.Name.Span,
            CreatePreview(fullText),
            fullText);
        return true;
    }

    private static string CreateInvocationDisplay(
        FreestandingMacroExpressionSyntax expression,
        string macroName)
    {
        var input = expression.Carrier switch
        {
            ParenthesizedMacroCarrierSyntax => "(...)",
            ExpressionHeaderMacroCarrierSyntax expressionHeader => $" {expressionHeader.Expression}",
            _ => string.Empty,
        };
        var body = expression.TokenTree is null ? string.Empty : " { ... }";
        return $"{macroName}!{input}{body}";
    }

    private static string FormatNode(SyntaxNode node)
    {
        try
        {
            var normalized = node.NormalizeWhitespace().ToFullString().Trim();
            return normalized.Length == 0 ? node.ToFullString().Trim() : normalized;
        }
        catch
        {
            return node.ToFullString().Trim();
        }
    }

    private static DeclarationAttachmentSyntax? FindMacroAttachment(SyntaxNode root, int offset)
    {
        foreach (var candidateOffset in NormalizeOffsets(offset, root.FullSpan.End))
        {
            SyntaxToken token;
            try
            {
                token = root.FindToken(candidateOffset);
            }
            catch
            {
                continue;
            }

            var attachment = token.Parent?.AncestorsAndSelf().OfType<MacroClauseSyntax>().FirstOrDefault();
            DeclarationAttachmentSyntax? attribute = attachment ?? (DeclarationAttachmentSyntax?)( token.Parent?.AncestorsAndSelf()
                .OfType<AttributeListSyntax>()
                .SelectMany(static list => list.Attributes)
                .FirstOrDefault(static attr => attr.IsMacroAttribute()));
            if (attribute is not null && !GetInvocationHeadSpan(attribute).Contains(candidateOffset))
                continue;

            if (attribute is not null)
                return attribute;
        }

        return null;
    }

    private static FreestandingMacroExpressionSyntax? FindFreestandingMacroExpression(SyntaxNode root, int offset)
    {
        foreach (var candidateOffset in NormalizeOffsets(offset, root.FullSpan.End))
        {
            SyntaxToken token;
            try
            {
                token = root.FindToken(candidateOffset);
            }
            catch
            {
                continue;
            }

            var expression = token.Parent?.AncestorsAndSelf().OfType<FreestandingMacroExpressionSyntax>().FirstOrDefault();
            if (expression is not null && !GetInvocationHeadSpan(expression).Contains(candidateOffset))
                continue;

            if (expression is not null)
                return expression;
        }

        return null;
    }

    private static FreestandingMacroDeclarationSyntax? FindFreestandingMacroDeclaration(SyntaxNode root, int offset)
    {
        foreach (var candidateOffset in NormalizeOffsets(offset, root.FullSpan.End))
        {
            SyntaxToken token;
            try
            {
                token = root.FindToken(candidateOffset);
            }
            catch
            {
                continue;
            }

            var declaration = token.Parent?.AncestorsAndSelf()
                .OfType<FreestandingMacroDeclarationSyntax>()
                .FirstOrDefault();
            if (declaration is not null && declaration.Name.Span.Contains(candidateOffset))
                return declaration;
        }

        return null;
    }

    private static FreestandingMacroMemberDeclarationSyntax? FindFreestandingMemberMacro(SyntaxNode root, int offset)
    {
        foreach (var candidateOffset in NormalizeOffsets(offset, root.FullSpan.End))
        {
            SyntaxToken token;
            try
            {
                token = root.FindToken(candidateOffset);
            }
            catch
            {
                continue;
            }

            var declaration = token.Parent?.AncestorsAndSelf()
                .OfType<FreestandingMacroMemberDeclarationSyntax>()
                .FirstOrDefault();
            if (declaration is not null && declaration.Name.Span.Contains(candidateOffset))
                return declaration;
        }

        return null;
    }

    private static IEnumerable<int> NormalizeOffsets(int offset, int maxExclusive)
    {
        if (maxExclusive <= 0)
        {
            yield return 0;
            yield break;
        }

        var clamped = offset;
        if (clamped < 0)
            clamped = 0;
        if (clamped >= maxExclusive)
            clamped = maxExclusive - 1;

        yield return clamped;

        if (clamped > 0)
            yield return clamped - 1;
    }

    private static string CreatePreview(string fullText)
    {
        var lines = fullText
            .Replace("\r\n", "\n")
            .Split('\n');

        if (lines.Length <= 12)
            return fullText;

        var builder = new StringBuilder();
        for (var i = 0; i < 12; i++)
        {
            if (i > 0)
                builder.Append('\n');

            builder.Append(lines[i]);
        }

        builder.Append("\n...");
        return builder.ToString();
    }

    private static TextSpan GetInvocationHeadSpan(DeclarationAttachmentSyntax attachment)
    {
        if (attachment is MacroClauseSyntax clause)
            return TextSpan.FromBounds(clause.Name.Span.Start, clause.ExclamationToken.Span.End);

        var attribute = (AttributeSyntax)attachment;
        var end = attribute.ArgumentList?.Span.Start ?? attribute.Span.End;
        return TextSpan.FromBounds(((AttributeListSyntax)attribute.Parent!).HashToken.Span.Start, end);
    }

    private static TextSpan GetInvocationHeadSpan(FreestandingMacroExpressionSyntax expression)
    {
        var end = expression.Carrier switch
        {
            ParenthesizedMacroCarrierSyntax parenthesized =>
                parenthesized.ArgumentList.OpenParenToken.Span.Start,
            ExpressionHeaderMacroCarrierSyntax expressionHeader =>
                expressionHeader.Expression.Span.Start,
            TokenTreeMacroCarrierSyntax tokenTree =>
                tokenTree.TokenTree.OpenBraceToken.Span.Start,
            _ => expression.Name.Span.End,
        };
        return TextSpan.FromBounds(expression.Span.Start, end);
    }

    private static bool Intersects(TextSpan span, int start, int end)
        => span.Start <= end && start <= span.End;

}
