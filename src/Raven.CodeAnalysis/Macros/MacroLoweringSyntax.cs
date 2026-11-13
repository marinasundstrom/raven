using System.Text;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Macros;

internal static class MacroLoweringSyntax
{
    internal static bool IsInterfaceNamed(TypeSyntax type, string name)
        => string.Equals(
            type.DescendantTokens()
                .LastOrDefault(static token => token.Kind == SyntaxKind.IdentifierToken)
                .ValueText,
            name,
            StringComparison.Ordinal);

    internal static bool HasDeclaredMember(ClassDeclarationSyntax declaration, string name)
        => declaration.Members.Any(member => member switch
        {
            PropertyDeclarationSyntax property => property.Identifier.ValueText == name,
            MethodDeclarationSyntax method => method.Identifier.ValueText == name,
            _ => false,
        });

    internal static string EraseTypeParameters(
        string source,
        MemberDeclarationSyntax member,
        ISet<string> typeParameterNames)
    {
        var text = new StringBuilder(source.Substring(member.Span.Start, member.Span.Length));
        foreach (var token in member.DescendantTokens()
            .Where(static token => token.Kind == SyntaxKind.IdentifierToken)
            .Where(token => typeParameterNames.Contains(token.ValueText))
            .OrderByDescending(static token => token.Span.Start))
        {
            text.Remove(token.Span.Start - member.Span.Start, token.Span.Length);
            text.Insert(token.Span.Start - member.Span.Start, "object");
        }

        return text.ToString();
    }

    internal static string GetCapabilityInterface(string capability)
        => capability switch
        {
            "keywords" => "Raven.CodeAnalysis.Macros.IMacroKeywordProvider",
            "tokens" => "Raven.CodeAnalysis.Macros.IMacroTokenStreamProvider",
            "tokenKinds" => "Raven.CodeAnalysis.Macros.IMacroTokenKindProvider",
            "highlighting" => "Raven.CodeAnalysis.Macros.IMacroTokenClassifier",
            "fragments" => "Raven.CodeAnalysis.Macros.IMacroFragmentProvider",
            "symbols" => "Raven.CodeAnalysis.Macros.IMacroTokenSymbolProvider",
            "completion" => "Raven.CodeAnalysis.Macros.IMacroCompletionProvider",
            "projection" => "Raven.CodeAnalysis.Macros.IMacroEmbeddedLanguageProvider",
            _ => throw new InvalidOperationException($"Unknown macro capability '{capability}'.")
        };

    internal static void AppendCapabilityForwarder(
        StringBuilder builder,
        string capability,
        string handler)
    {
        var member = capability switch
        {
            "keywords" => $"    val Keywords: System.Collections.Immutable.ImmutableArray<Raven.CodeAnalysis.Macros.MacroKeyword> => {handler}()",
            "tokens" => $"    func CreateTokenStream(context: Raven.CodeAnalysis.Macros.MacroTokenStreamContext) -> Raven.CodeAnalysis.Macros.IMacroTokenStream {{ {handler}(context) }}",
            "tokenKinds" => $"    func GetTokenKindName(rawKind: int) -> string? {{ {handler}(rawKind) }}",
            "highlighting" => $"    func ClassifyToken(context: Raven.CodeAnalysis.Macros.TokenTreeMacroContext, token: Raven.CodeAnalysis.Syntax.SyntaxToken) -> Raven.CodeAnalysis.Macros.MacroTokenClassification {{ {handler}(context, token) }}",
            "fragments" => $"    func GetFragmentRegions(context: Raven.CodeAnalysis.Macros.TokenTreeMacroContext) -> System.Collections.Immutable.ImmutableArray<Raven.CodeAnalysis.Macros.MacroFragmentRegion> {{ {handler}(context) }}",
            "symbols" => $"    func GetTokenSymbol(context: Raven.CodeAnalysis.Macros.TokenTreeMacroContext, token: Raven.CodeAnalysis.Syntax.SyntaxToken) -> Raven.CodeAnalysis.Symbol? {{ {handler}(context, token) }}",
            "completion" => $"    func GetCompletions(context: Raven.CodeAnalysis.Macros.TokenTreeMacroContext, bodyRelativePosition: int) -> System.Collections.Immutable.ImmutableArray<Raven.CodeAnalysis.Macros.MacroCompletionItem> {{ {handler}(context, bodyRelativePosition) }}",
            "projection" => $"    func GetEmbeddedLanguageProjection(context: Raven.CodeAnalysis.Macros.TokenTreeMacroContext) -> Raven.CodeAnalysis.Macros.MacroEmbeddedLanguageProjection? {{ {handler}(context) }}",
            _ => throw new InvalidOperationException($"Unknown macro capability '{capability}'.")
        };

        builder.AppendLine(member);
    }

    internal static void AppendTargetBinding(
        StringBuilder builder,
        ParameterSyntax targetParameter,
        string resultName,
        string resultFactory,
        string contextVariableName)
    {
        var targetName = targetParameter.Identifier.ValueText;
        var syntaxType = targetParameter.TypeAnnotation?.Type.ToString() ??
            "Raven.CodeAnalysis.Syntax.SyntaxNode";

        builder.AppendLine(
            $"        let {targetName}: {syntaxType} = {contextVariableName}.CurrentDeclaration else {{");
        builder.AppendLine(
            $"            return Raven.CodeAnalysis.Macros.MacroExecutionResult.{resultFactory}({resultName}.Empty)");
        builder.AppendLine("        }");
    }

    internal static void AppendLoweredBody(
        StringBuilder builder,
        string source,
        MacroDeclarationSyntax declaration,
        string resultBuilderName,
        string buildMethod,
        string resultFactory)
    {
        if (declaration.Body is { } body)
        {
            var contentSpan = TextSpan.FromBounds(
                body.OpenBraceToken.Span.End,
                body.CloseBraceToken.Span.Start);
            var content = new StringBuilder(
                source.Substring(contentSpan.Start, contentSpan.Length));
            foreach (var contribution in GetContributions(body)
                .OrderByDescending(static contribution => contribution.Node.Span.Start))
            {
                var relativeStart = contribution.Node.Span.Start - contentSpan.Start;
                var expression = source.Substring(
                    contribution.Expression.Span.Start,
                    contribution.Expression.Span.Length);
                var lineStart = source.LastIndexOf(
                    '\n',
                    Math.Max(0, contribution.Node.Span.Start - 1));
                var indentationStart = lineStart < 0 ? 0 : lineStart + 1;
                var linePrefix = source.Substring(
                    indentationStart,
                    contribution.Node.Span.Start - indentationStart);
                var indentation = linePrefix.All(char.IsWhiteSpace)
                    ? linePrefix
                    : string.Empty;
                var instruction = contribution.Keyword.ValueText;
                var method = GetContributionMethod(instruction);
                content.Remove(relativeStart, contribution.Node.Span.Length);
                var loweredContribution = $"{resultBuilderName}.{method}({expression})";
                if (instruction == "expand")
                {
                    loweredContribution = contribution.IsExpression
                        ? $"{{ {loweredContribution}; return Raven.CodeAnalysis.Macros.MacroExecutionResult.{resultFactory}({resultBuilderName}.{buildMethod}()) }}"
                        : $"{loweredContribution}\n{indentation}return Raven.CodeAnalysis.Macros.MacroExecutionResult.{resultFactory}({resultBuilderName}.{buildMethod}())";
                }

                content.Insert(relativeStart, loweredContribution);
            }

            foreach (var line in content.ToString().Split('\n'))
                builder.AppendLine($"        {line}");
        }
        else if (declaration.ExpressionBody is { } expressionBody)
        {
            if (expressionBody.Expression is MacroExpansionExpressionSyntax contribution)
            {
                builder.AppendLine(
                    $"        {resultBuilderName}.{GetContributionMethod(contribution.Keyword.ValueText)}({contribution.Expression})");
            }
            else
            {
                builder.AppendLine(
                    $"        {resultBuilderName}.Expand({expressionBody.Expression})");
            }
        }
    }

    internal static string GetContributionMethod(string instruction)
        => instruction switch
        {
            "expand" => "Expand",
            "replace" => "Replace",
            "introduce" => "Introduce",
            "fragment" => "Fragment",
            "token" => "Token",
            _ => throw new InvalidOperationException()
        };

    private static IEnumerable<MacroContribution> GetContributions(SyntaxNode node)
    {
        foreach (var descendant in node.DescendantNodes())
        {
            switch (descendant)
            {
                case MacroExpansionStatementSyntax statement:
                    yield return new MacroContribution(
                        statement,
                        statement.Keyword,
                        statement.Expression,
                        IsExpression: false);
                    break;
                case MacroExpansionExpressionSyntax expression:
                    yield return new MacroContribution(
                        expression,
                        expression.Keyword,
                        expression.Expression,
                        IsExpression: true);
                    break;
            }
        }
    }

    private readonly record struct MacroContribution(
        SyntaxNode Node,
        SyntaxToken Keyword,
        ExpressionSyntax Expression,
        bool IsExpression);

    internal static string AllocateGeneratedName(
        ISet<string> usedNames,
        string baseName)
    {
        var candidate = baseName;
        var suffix = 0;
        while (!usedNames.Add(candidate))
            candidate = $"{baseName}{++suffix}";

        return candidate;
    }

    internal static string GetInvocationTargetsExpression(MacroInvocationTargets targets)
    {
        const string prefix = "Raven.CodeAnalysis.Macros.MacroInvocationTargets.";
        if (targets == MacroInvocationTargets.None)
            return prefix + nameof(MacroInvocationTargets.None);

        return string.Join(
            " | ",
            Enum.GetValues<MacroInvocationTargets>()
                .Where(static target =>
                    target != MacroInvocationTargets.None &&
                    ((int)target & ((int)target - 1)) == 0)
                .Where(target => targets.HasFlag(target))
            .Select(target => prefix + target));
    }

    internal static bool EndsWithExpand(MacroDeclarationSyntax declaration)
        => declaration.Body?.Statements.LastOrDefault() is MacroExpansionStatementSyntax statement &&
           statement.Keyword.ValueText == "expand";

    internal static string? GetMacroAlias(MacroDeclarationSyntax declaration)
    {
        foreach (var attribute in declaration.AttributeLists.SelectMany(static list => list.Attributes))
        {
            var attributeName = attribute.Name switch
            {
                IdentifierNameSyntax identifier => identifier.Identifier.ValueText,
                QualifiedNameSyntax { Right: IdentifierNameSyntax identifier } =>
                    identifier.Identifier.ValueText,
                _ => string.Empty
            };
            if (attributeName is not ("MacroAlias" or "MacroAliasAttribute") ||
                attribute.ArgumentList?.Arguments.Count != 1 ||
                attribute.ArgumentList.Arguments[0].Expression is not LiteralExpressionSyntax literal ||
                literal.Token.Kind != SyntaxKind.StringLiteralToken ||
                string.IsNullOrWhiteSpace(literal.Token.ValueText))
            {
                continue;
            }

            return literal.Token.ValueText;
        }

        return null;
    }

    internal static (string CarrierKinds, string? BodyRequirement)? GetMacroCarrier(
        MacroDeclarationSyntax declaration)
    {
        foreach (var attribute in declaration.AttributeLists.SelectMany(static list => list.Attributes))
        {
            var attributeName = attribute.Name switch
            {
                IdentifierNameSyntax identifier => identifier.Identifier.ValueText,
                QualifiedNameSyntax { Right: IdentifierNameSyntax identifier } =>
                    identifier.Identifier.ValueText,
                _ => string.Empty
            };
            if (attributeName is not ("MacroCarrier" or "MacroCarrierAttribute") ||
                attribute.ArgumentList is not { Arguments.Count: >= 1 and <= 2 } arguments)
            {
                continue;
            }

            return (
                arguments.Arguments[0].Expression.ToString(),
                arguments.Arguments.Count == 2
                    ? arguments.Arguments[1].Expression.ToString()
                    : null);
        }

        return null;
    }

    internal static string GetDeclaredNamespace(SyntaxNode declaration)
        => string.Join(
            ".",
            declaration.Ancestors()
                .OfType<BaseNamespaceDeclarationSyntax>()
                .Reverse()
                .Select(static namespaceDeclaration => namespaceDeclaration.Name.ToValueString()));

    internal static string EscapeString(string value)
        => value.Replace("\\", "\\\\", StringComparison.Ordinal)
            .Replace("\"", "\\\"", StringComparison.Ordinal)
            .Replace("$", "\\$", StringComparison.Ordinal)
            .Replace("\r", "\\r", StringComparison.Ordinal)
            .Replace("\n", "\\n", StringComparison.Ordinal)
            .Replace("\t", "\\t", StringComparison.Ordinal);
}
