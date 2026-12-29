using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class MatchExhaustivenessCodeFixProvider : CodeFixProvider
{
    private const string AddMissingArmsEquivalenceKey = nameof(MatchExhaustivenessCodeFixProvider) + ".AddMissingArms";
    private const string ReplaceCatchAllEquivalenceKey = nameof(MatchExhaustivenessCodeFixProvider) + ".ReplaceCatchAll";
    private const string RemoveCatchAllEquivalenceKey = nameof(MatchExhaustivenessCodeFixProvider) + ".RemoveCatchAll";
    private const string ThrowPlaceholderExpression = "throw System.NotImplementedException()";

    private static readonly ImmutableArray<string> FixableIds =
    [
        CompilerDiagnostics.MatchExpressionNotExhaustive.Id,
        CompilerDiagnostics.MatchExpressionCatchAllRedundant.Id
    ];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!diagnostic.Location.IsInSource)
            return;

        var add = string.Equals(diagnostic.Id, CompilerDiagnostics.MatchExpressionNotExhaustive.Id, StringComparison.OrdinalIgnoreCase);
        if (add)
        {
            if (!IsPrimaryMissingCaseDiagnostic(context, diagnostic))
                return;
        }
        else if (!string.Equals(diagnostic.Id, CompilerDiagnostics.MatchExpressionCatchAllRedundant.Id, StringComparison.OrdinalIgnoreCase))
        {
            return;
        }

        var position = diagnostic.Location.SourceSpan.Start;
        var node = context.Document.SyntaxTree?.GetRoot(context.CancellationToken).FindToken(position).Parent;
        if (FindContainingMatch(node) is not { } syntax)
            return;

        var model = context.Document.GetSemanticModelAsync(position, context.CancellationToken).GetAwaiter().GetResult();
        if (model is null)
            return;

        var semanticNode = model.SyntaxTree.GetRoot(context.CancellationToken).FindToken(position).Parent;
        if (FindContainingMatch(semanticNode) is not { } semanticMatch)
            return;

        var missing = GetMatchExhaustiveness(model, semanticMatch, new MatchExhaustivenessOptions(ignoreCatchAllPatterns: !add)).MissingCases;
        if (add)
            RegisterAddMissingArmFix(context, syntax, model, semanticMatch, missing);
        else if (node?.FirstAncestorOrSelf<MatchArmSyntax>() is { } arm)
            RegisterCatchAllFix(context, arm, model, semanticMatch, missing);
    }

    private static void RegisterAddMissingArmFix(CodeFixContext context, SyntaxNode syntax, SemanticModel model,
        SyntaxNode semanticMatch, ImmutableArray<string> missing)
    {
        if (missing.IsDefaultOrEmpty)
        {
            if (!TryGetMissingCase(context.Diagnostic, out var missingCase))
                return;
            missing = [missingCase];
        }

        var domain = model.GetTypeInfo(GetMatchScrutinee(semanticMatch)).Type?.GetNonNullableType();
        var hierarchy = IndexHierarchy(domain);
        var patterns = missing.Select(item => FormatPatternText(item, domain, hierarchy)).Distinct(StringComparer.Ordinal).ToArray();
        var text = context.Document.Text;
        var close = GetMatchCloseBraceToken(syntax).Span.Start;
        var line = CodeFixLine.GetLineStart(text, close);
        var indentEnd = CodeFixLine.GetIndentEnd(text, line, close);
        var ownLine = indentEnd == close;
        var indent = text.ToString(TextSpan.FromBounds(line, indentEnd));
        var newline = CodeFixLine.GetNewline(text, line);
        var armIndent = GetArmIndent(text, syntax, indent);
        var builder = new System.Text.StringBuilder();
        var start = line;
        if (!ownLine)
        {
            start = close;
            while (start > indentEnd && text[start - 1] is ' ' or '\t')
                start--;
            builder.Append(newline);
        }

        foreach (var pattern in patterns)
            builder.Append(armIndent).Append(pattern).Append(" => ").Append(ThrowPlaceholderExpression).Append(newline);
        if (!ownLine)
            builder.Append(indent);

        var change = new TextChange(TextSpan.FromBounds(start, ownLine ? line : close), builder.ToString());
        var title = patterns.Length == 1 ? $"Add missing match arm for '{patterns[0]}'" : "Add all missing match arms";
        context.RegisterCodeFix(CodeAction.CreateTextChange(title, context.Document.Id, change, AddMissingArmsEquivalenceKey));
    }

    private static string GetArmIndent(SourceText text, SyntaxNode syntax, string indent)
    {
        var arms = GetMatchArms(syntax);
        if (arms.Count > 0)
        {
            var start = arms[0].Span.Start;
            var line = CodeFixLine.GetLineStart(text, start);
            if (CodeFixLine.GetIndentEnd(text, line, start) == start)
                return text.ToString(TextSpan.FromBounds(line, start));
        }

        return indent + "    ";
    }

    private static bool IsPrimaryMissingCaseDiagnostic(CodeFixContext context, Diagnostic diagnostic)
    {
        foreach (var candidate in context.Diagnostics)
        {
            if (string.Equals(candidate.Id, diagnostic.Id, StringComparison.OrdinalIgnoreCase) &&
                candidate.Location.SourceSpan == diagnostic.Location.SourceSpan &&
                ReferenceEquals(candidate.Location.SourceTree, diagnostic.Location.SourceTree))
                return ReferenceEquals(candidate, diagnostic);
        }

        return true;
    }

    private static void RegisterCatchAllFix(CodeFixContext context, MatchArmSyntax arm, SemanticModel model,
        SyntaxNode semanticMatch, ImmutableArray<string> missing)
    {
        if (missing.IsDefaultOrEmpty)
        {
            var span = LineRemoval.GetSpan(context.Document.Text, arm.Span);
            if (span.Length > 0)
                context.RegisterCodeFix(CodeAction.CreateTextChange("Remove redundant catch-all arm", context.Document.Id,
                    new TextChange(span, string.Empty), RemoveCatchAllEquivalenceKey));
            return;
        }

        if (missing.Length != 1 || missing[0] == "_")
            return;

        var domain = model.GetTypeInfo(GetMatchScrutinee(semanticMatch)).Type?.GetNonNullableType();
        var pattern = FormatPatternText(missing[0], domain, IndexHierarchy(domain));
        context.RegisterCodeFix(CodeAction.CreateTextChange($"Replace catch-all with '{pattern}'", context.Document.Id,
            new TextChange(arm.Pattern.Span, pattern), ReplaceCatchAllEquivalenceKey));
    }

    private static bool TryGetMissingCase(Diagnostic diagnostic, out string missingCase)
    {
        missingCase = string.Empty;

        var args = diagnostic.GetMessageArgs();
        if (args.Length == 0 || args[0] is not string value || string.IsNullOrWhiteSpace(value))
            return false;

        missingCase = NormalizeMissingCase(value);
        return true;
    }

    private static string NormalizeMissingCase(string value)
    {
        const string prefix = "Missing match case:";

        value = value.Trim();
        if (!value.StartsWith(prefix, StringComparison.Ordinal))
            return value;

        var firstQuote = value.IndexOf('\'');
        var lastQuote = value.LastIndexOf('\'');
        if (firstQuote >= 0 && lastQuote > firstQuote)
            return value.Substring(firstQuote + 1, lastQuote - firstQuote - 1);

        return value.Substring(prefix.Length).Trim().TrimEnd('.');
    }

    private static Dictionary<string, NamedTypeSymbol>? IndexHierarchy(TypeSymbol? domain)
    {
        if (domain is null || !TypeCoverageHelper.TryGetSealedHierarchy(domain, out var root, out var projected))
            return null;

        var cases = new Dictionary<string, NamedTypeSymbol>(StringComparer.Ordinal);
        foreach (var type in TypeCoverageHelper.GetSealedHierarchyCoverageTypes(root, projected))
        {
            cases.TryAdd(type.Name, type);
            cases.TryAdd(type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), type);
        }
        return cases;
    }

    private static string FormatPatternText(string missingCase, TypeSymbol? patternDomainType,
        Dictionary<string, NamedTypeSymbol>? hierarchy)
    {
        if (patternDomainType is null || missingCase is "_" or "null" or "true" or "false" or "()" ||
            missingCase.StartsWith(".", StringComparison.Ordinal))
            return missingCase;

        var union = patternDomainType.TryGetUnion() ?? patternDomainType.TryGetUnionCase()?.Union;
        if (union is not null)
        {
            var (caseName, payloadDisplay) = SplitCaseDisplay(missingCase);
            var caseType = union.DeclaredCaseTypes.FirstOrDefault(candidate =>
                string.Equals(candidate.Name, caseName, StringComparison.Ordinal));
            if (caseType is not null)
            {
                if (payloadDisplay is not null)
                    return $".{caseName}({FormatNestedPayloadPattern(payloadDisplay)})";

                return caseType.ConstructorParameters.Length == 0
                    ? "." + caseName
                    : $".{caseName}({string.Join(", ", caseType.ConstructorParameters.Select(parameter => $"let {CreateBindingName(parameter.Name, "value")}"))})";
            }

            if (union.DeclaredCaseTypes.IsDefaultOrEmpty && !union.MemberTypes.IsDefaultOrEmpty)
                return FormatTypedDeclarationPattern(missingCase);
        }

        if (patternDomainType is NamedTypeSymbol { TypeKind: TypeKind.Enum } enumType &&
            enumType.GetMembers().OfType<FieldSymbol>().Any(field =>
                field.IsConst &&
                field.ContainingType?.TypeKind == TypeKind.Enum &&
                string.Equals(field.Name, missingCase, StringComparison.Ordinal)))
        {
            return "." + missingCase;
        }

        return hierarchy is not null && hierarchy.TryGetValue(missingCase, out var candidate)
            ? FormatSealedHierarchyPattern(candidate, missingCase)
            : missingCase;
    }

    private static string FormatSealedHierarchyPattern(NamedTypeSymbol caseType, string typeDisplay)
    {
        var definition = caseType.OriginalDefinition as NamedTypeSymbol ?? caseType;
        if (definition is SourceNamedTypeSymbol { IsRecord: true } or
            ConstructedNamedTypeSymbol { OriginalDefinition: SourceNamedTypeSymbol { IsRecord: true } })
        {
            var parameters = definition.DeclaringSyntaxReferences
                .Select(reference => reference.GetSyntax())
                .OfType<RecordDeclarationSyntax>()
                .Select(declaration => declaration.ParameterList)
                .FirstOrDefault(parameterList => parameterList is not null);
            if (parameters is { Parameters.Count: > 0 })
            {
                return $"{typeDisplay}({string.Join(", ", parameters.Parameters.Select(parameter =>
                    $"let {CreateBindingName(parameter.Identifier.ValueText, "value")}"))})";
            }

            return typeDisplay;
        }

        return $"{typeDisplay} {CreateTypeBindingName(caseType.Name)}";
    }

    private static string FormatTypedDeclarationPattern(string typeDisplay)
        => typeDisplay is "null" or "true" or "false" or "()"
            ? typeDisplay
            : $"{typeDisplay} v";

    private static string FormatNestedPayloadPattern(string payloadDisplay)
        => payloadDisplay.StartsWith(".", StringComparison.Ordinal) ||
           payloadDisplay is "null" or "true" or "false" or "()"
            ? payloadDisplay
            : FormatTypedDeclarationPattern(payloadDisplay);

    private static (string CaseName, string? PayloadDisplay) SplitCaseDisplay(string missingCase)
    {
        var openParen = missingCase.IndexOf('(');
        if (openParen <= 0 || !missingCase.EndsWith(')'))
            return (missingCase, null);

        return (
            missingCase.Substring(0, openParen),
            missingCase.Substring(openParen + 1, missingCase.Length - openParen - 2));
    }

    private static string CreateBindingName(string sourceName, string fallback)
    {
        var name = string.IsNullOrWhiteSpace(sourceName)
            ? fallback
            : char.ToLowerInvariant(sourceName[0]) + sourceName.Substring(1);
        return SyntaxFacts.TryParseKeyword(name, out _) ? "@" + name : name;
    }

    private static string CreateTypeBindingName(string typeName)
    {
        const string syntaxSuffix = "Syntax";
        if (typeName.EndsWith(syntaxSuffix, StringComparison.Ordinal) &&
            typeName.Length > syntaxSuffix.Length)
        {
            typeName = typeName.Substring(0, typeName.Length - syntaxSuffix.Length);
        }

        return CreateBindingName(typeName, "value");
    }

    private static SyntaxNode? FindContainingMatch(SyntaxNode? node)
    {
        for (var current = node; current is not null; current = current.Parent)
        {
            if (current is MatchExpressionSyntax or PostfixMatchExpressionSyntax or MatchStatementSyntax)
                return current;
        }

        return null;
    }

    private static MatchExhaustivenessInfo GetMatchExhaustiveness(
        SemanticModel semanticModel,
        SyntaxNode matchSyntax,
        MatchExhaustivenessOptions options)
        => matchSyntax switch
        {
            MatchExpressionSyntax keywordFirst => semanticModel.GetMatchExhaustiveness(keywordFirst, options),
            PostfixMatchExpressionSyntax postfix => semanticModel.GetMatchExhaustiveness(postfix, options),
            MatchStatementSyntax statement => semanticModel.GetMatchExhaustiveness(statement, options),
            _ => new MatchExhaustivenessInfo(isExhaustive: true, ImmutableArray<string>.Empty, hasCatchAll: false),
        };

    private static ExpressionSyntax GetMatchScrutinee(SyntaxNode matchSyntax)
        => matchSyntax switch
        {
            MatchExpressionSyntax keywordFirst => keywordFirst.Expression,
            PostfixMatchExpressionSyntax postfix => postfix.Expression,
            MatchStatementSyntax statement => statement.Expression,
            _ => throw new ArgumentException("Expected match syntax.", nameof(matchSyntax)),
        };

    private static SyntaxList<MatchArmSyntax> GetMatchArms(SyntaxNode matchSyntax)
        => matchSyntax switch
        {
            MatchExpressionSyntax keywordFirst => keywordFirst.Arms,
            PostfixMatchExpressionSyntax postfix => postfix.Arms,
            MatchStatementSyntax statement => statement.Arms,
            _ => default,
        };

    private static SyntaxToken GetMatchCloseBraceToken(SyntaxNode matchSyntax)
        => matchSyntax switch
        {
            MatchExpressionSyntax keywordFirst => keywordFirst.CloseBraceToken,
            PostfixMatchExpressionSyntax postfix => postfix.CloseBraceToken,
            MatchStatementSyntax statement => statement.CloseBraceToken,
            _ => default,
        };
}
