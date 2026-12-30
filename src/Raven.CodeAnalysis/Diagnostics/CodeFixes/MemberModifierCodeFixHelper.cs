using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

internal static class MemberModifierCodeFixHelper
{
    public static TextChange? CreateMakePrivateChange(MemberDeclarationSyntax declaration, SourceText text)
    {
        var modifiers = declaration.Modifiers;
        for (var i = 0; i < modifiers.Count; i++)
        {
            var first = modifiers[i];
            if (!IsAccessibilityModifier(first.Kind))
                continue;

            if (i + 1 < modifiers.Count && IsAccessibilityModifier(modifiers[i + 1].Kind))
            {
                var second = modifiers[i + 1];
                for (var position = first.Span.End; position < second.SpanStart; position++)
                {
                    if (!char.IsWhiteSpace(text[position]))
                        return null;
                }
                return new TextChange(TextSpan.FromBounds(first.SpanStart, second.Span.End), "private");
            }

            return first.Kind == SyntaxKind.PrivateKeyword ? null : new TextChange(first.Span, "private");
        }

        var keyword = declaration switch
        {
            MethodDeclarationSyntax method => method.FuncKeyword,
            PropertyDeclarationSyntax property => property.BindingKeyword.Kind == SyntaxKind.None
                ? property.Identifier
                : property.BindingKeyword,
            FieldDeclarationSyntax field => field.FieldKeyword,
            EventDeclarationSyntax eventDecl => eventDecl.EventKeyword,
            IndexerDeclarationSyntax indexer => indexer.BindingKeyword,
            _ => default
        };
        if (keyword.IsMissing)
            return null;

        var start = modifiers.Count == 0 ? keyword.SpanStart : modifiers[0].SpanStart;
        return new TextChange(new TextSpan(start, 0), "private ");
    }

    public static TextChange? CreateMakeStaticChange(MethodDeclarationSyntax method)
    {
        var modifiers = method.Modifiers;
        var position = method.FuncKeyword.SpanStart;
        for (var i = 0; i < modifiers.Count; i++)
        {
            var modifier = modifiers[i];
            if (modifier.Kind == SyntaxKind.StaticKeyword)
                return null;
            if (!IsAccessibilityModifier(modifier.Kind))
                position = Math.Min(position, modifier.SpanStart);
        }

        return new TextChange(new TextSpan(position, 0), "static ");
    }

    private static bool IsAccessibilityModifier(SyntaxKind kind) =>
        kind is SyntaxKind.PublicKeyword or SyntaxKind.PrivateKeyword or SyntaxKind.ProtectedKeyword or SyntaxKind.InternalKeyword;
}
