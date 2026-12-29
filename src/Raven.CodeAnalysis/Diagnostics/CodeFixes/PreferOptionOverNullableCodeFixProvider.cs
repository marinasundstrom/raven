using System.Collections.Immutable;
using System.Text;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class PreferOptionOverNullableCodeFixProvider : CodeFixProvider
{
    private static readonly ImmutableArray<string> FixableIds = [NonNullDeclarationsAnalyzer.DiagnosticId];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!diagnostic.Location.IsInSource ||
            !string.Equals(diagnostic.Id, NonNullDeclarationsAnalyzer.DiagnosticId, StringComparison.OrdinalIgnoreCase))
            return;

        var args = diagnostic.GetMessageArgs();
        if (args.Length == 0 || args[0] is not string suggestedType || string.IsNullOrWhiteSpace(suggestedType))
            return;

        var document = context.Document;
        var span = diagnostic.Location.SourceSpan;
        var root = document.SyntaxTree?.GetRoot(context.CancellationToken);
        var declarator = root?.FindToken(span.Start).Parent?.FirstAncestorOrSelf<VariableDeclaratorSyntax>();
        if (declarator is null)
            return;

        var identifier = declarator.Identifier;
        var type = declarator.TypeAnnotation?.Type;
        var onType = type is not null && type.Span.IntersectsWith(span);
        if (!onType && !identifier.Span.IntersectsWith(span))
            return;

        var typeChange = type is null
            ? new TextChange(new TextSpan(identifier.Span.End, 0), ": " + suggestedType)
            : new TextChange(type.Span, suggestedType);
        if (onType)
        {
            context.RegisterCodeFix(CodeAction.Create($"Use '{suggestedType}'",
                (solution, token) =>
                {
                    token.ThrowIfCancellationRequested();
                    if (!ReferenceEquals(solution.GetDocument(document.Id)?.Text, document.Text))
                        return solution;
                    return solution.WithDocumentText(document.Id, document.Text.WithChange(typeChange));
                },
                $"{nameof(PreferOptionOverNullableCodeFixProvider)}.UseType:{suggestedType}"));
        }

        if (declarator.FirstAncestorOrSelf<LocalDeclarationStatementSyntax>() is not { } local ||
            local.Parent is not BlockStatementSyntax block || local.Declaration.Declarators.Count != 1 ||
            local.Declaration.BindingKeyword.Kind is not (SyntaxKind.ValKeyword or SyntaxKind.VarKeyword or SyntaxKind.LetKeyword))
            return;

        var name = identifier.ValueText;
        if (string.IsNullOrWhiteSpace(name) || name.StartsWith("maybe", StringComparison.Ordinal))
            return;

        var guard = FindGuard(block, local);
        if (guard is null || GetSomePattern(document.Text, guard.Condition, identifier) is not { } pattern)
            return;

        var maybeName = $"maybe{char.ToUpperInvariant(name[0])}{name[1..]}";
        if (!CanRename(block, guard, name, maybeName))
            return;

        var condition = guard.Condition.Span;
        context.RegisterCodeFix(CodeAction.Create("Rewrite nullable handling to Optional pattern matching",
            (solution, token) =>
            {
                token.ThrowIfCancellationRequested();
                if (!ReferenceEquals(solution.GetDocument(document.Id)?.Text, document.Text))
                    return solution;

                var change = CreateRewrite(document.Text, identifier.Span, typeChange, condition, maybeName, pattern);
                return solution.WithDocumentText(document.Id, document.Text.WithChange(change));
            },
            nameof(PreferOptionOverNullableCodeFixProvider) + ".RewriteNullableHandling"));
    }

    private static TextChange CreateRewrite(SourceText text, TextSpan identifier, TextChange typeChange,
        TextSpan condition, string maybeName, string pattern)
    {
        // Copy the intervening source verbatim and update the document only once.
        var source = text.ToString();
        var type = typeChange.Span;
        var builder = new StringBuilder();
        builder.Append(maybeName);
        builder.Append(source, identifier.End, type.Start - identifier.End);
        builder.Append(typeChange.NewText);
        builder.Append(source, type.End, condition.Start - type.End);
        builder.Append(maybeName).Append(" is ").Append(pattern);
        return new TextChange(TextSpan.FromBounds(identifier.Start, condition.End), builder.ToString());
    }

    private static IfStatementSyntax? FindGuard(BlockStatementSyntax block, LocalDeclarationStatementSyntax local)
    {
        foreach (var statement in block.Statements)
        {
            if (statement.Span.Start >= local.Span.End && statement is IfStatementSyntax guard)
                return guard;
        }
        return null;
    }

    private static string? GetSomePattern(SourceText text, ExpressionSyntax condition, SyntaxToken identifier)
    {
        var span = condition.Span;
        for (var i = span.Start; i < span.End; i++)
        {
            if (text[i] is '/' or '#')
                return null;
        }

        var name = identifier.ValueText;
        switch (Unwrap(condition))
        {
            case IsPatternExpressionSyntax test when IsName(test.Expression, name):
                if (test.Pattern is DeclarationPatternSyntax declaration)
                    return $".Some({text.ToString(declaration.Span)})";
                if (test.Pattern is UnaryPatternSyntax
                    {
                        Kind: SyntaxKind.NotPattern,
                        Pattern: ConstantPatternSyntax { Expression.Kind: SyntaxKind.NullLiteralExpression }
                    })
                    return $".Some(let {identifier.Text})";
                break;
            case InfixOperatorExpressionSyntax binary when binary.OperatorToken.Kind == SyntaxKind.NotEqualsToken:
                if ((IsName(binary.Left, name) && Unwrap(binary.Right).Kind == SyntaxKind.NullLiteralExpression) ||
                    (IsName(binary.Right, name) && Unwrap(binary.Left).Kind == SyntaxKind.NullLiteralExpression))
                    return $".Some(let {identifier.Text})";
                break;
        }

        return null;
    }

    private static bool CanRename(BlockStatementSyntax block, IfStatementSyntax guard, string name, string maybeName)
    {
        var scope = block.Ancestors().FirstOrDefault(static node => node is FunctionStatementSyntax or
            MethodDeclarationSyntax or ConstructorDeclarationSyntax or FunctionExpressionSyntax) ?? block;
        var bindsOriginal = Unwrap(guard.Condition) is not IsPatternExpressionSyntax { Pattern: DeclarationPatternSyntax };
        foreach (var node in scope.DescendantNodes())
        {
            var declared = node switch
            {
                VariableDeclaratorSyntax variable => variable.Identifier.ValueText,
                SingleVariableDesignationSyntax designation => designation.Identifier.ValueText,
                ParameterSyntax parameter => parameter.Identifier.ValueText,
                _ => null
            };
            if (declared == maybeName)
                return false;

            if (node is not IdentifierNameSyntax reference || !block.Span.Contains(reference.Span))
                continue;
            var used = reference.Identifier.ValueText;
            if (used == maybeName)
                return false;
            if (used != name || guard.Condition.Span.Contains(reference.Span))
                continue;
            if (!bindsOriginal || !guard.ThenStatement.Span.Contains(reference.Span) || IsWrite(reference))
                return false;
        }
        return true;
    }

    private static bool IsWrite(IdentifierNameSyntax reference)
    {
        SyntaxNode current = reference;
        while (current.Parent is ParenthesizedExpressionSyntax parent)
            current = parent;
        return current.Parent switch
        {
            AssignmentStatementSyntax assignment => assignment.Left.Span == current.Span,
            AssignmentExpressionSyntax assignment => assignment.Left.Span == current.Span,
            PrefixOperatorExpressionSyntax prefix => prefix.OperatorToken.Kind is SyntaxKind.PlusPlusToken or SyntaxKind.MinusMinusToken,
            PostfixOperatorExpressionSyntax postfix => postfix.OperatorToken.Kind is SyntaxKind.PlusPlusToken or SyntaxKind.MinusMinusToken,
            ArgumentSyntax argument => argument.RefKindKeyword.Kind is SyntaxKind.RefKeyword or SyntaxKind.OutKeyword,
            _ => false
        };
    }

    private static bool IsName(ExpressionSyntax expression, string name) =>
        Unwrap(expression) is IdentifierNameSyntax identifier && identifier.Identifier.ValueText == name;

    private static ExpressionSyntax Unwrap(ExpressionSyntax expression)
    {
        while (expression is ParenthesizedExpressionSyntax parent)
            expression = parent.Expression;
        return expression;
    }
}
