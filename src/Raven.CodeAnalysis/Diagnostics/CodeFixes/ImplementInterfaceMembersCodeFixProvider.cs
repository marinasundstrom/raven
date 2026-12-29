using System.Collections.Immutable;
using System.Text;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class ImplementInterfaceMembersCodeFixProvider : CodeFixProvider
{
    private const string EquivalenceKey = nameof(ImplementInterfaceMembersCodeFixProvider);
    private const string PlaceholderExpression = "throw System.NotImplementedException()";

    private static readonly ImmutableArray<string> FixableIds =
        [CompilerDiagnostics.TypeDoesNotImplementAbstractMember.Id];

    private static readonly SymbolDisplayFormat MemberDisplayFormat =
        SymbolDisplayFormat.MinimallyQualifiedFormat.WithMemberOptions(
            SymbolDisplayMemberOptions.IncludeParameters);

    private static readonly SymbolDisplayFormat PropertyDisplayFormat =
        MemberDisplayFormat.WithMemberOptions(SymbolDisplayMemberOptions.None);

    private static readonly SymbolDisplayFormat GeneratedTypeDisplayFormat =
        SymbolDisplayFormat.RavenSignatureFormat.WithTypeQualificationStyle(
            SymbolDisplayTypeQualificationStyle.NameAndContainingTypesAndNamespaces);

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!diagnostic.Location.IsInSource ||
            !string.Equals(
                diagnostic.Id,
                CompilerDiagnostics.TypeDoesNotImplementAbstractMember.Id,
                StringComparison.OrdinalIgnoreCase) ||
            !IsPrimaryDiagnostic(context, diagnostic))
        {
            return;
        }

        var syntaxTree = context.Document.SyntaxTree;
        var root = syntaxTree?.GetRoot(context.CancellationToken);
        if (root is null)
            return;

        var declaration = FindTypeDeclaration(root, diagnostic.Location.SourceSpan);
        if (declaration is null)
            return;

        var semanticModel = context.Document
            .GetSemanticModelAsync(diagnostic.Location.SourceSpan.Start, context.CancellationToken)
            .GetAwaiter()
            .GetResult();
        if (semanticModel is null)
            return;

        var semanticDeclaration = FindTypeDeclaration(
            semanticModel.SyntaxTree.GetRoot(context.CancellationToken),
            diagnostic.Location.SourceSpan);
        if (semanticDeclaration is null ||
            semanticModel.GetDeclaredSymbol(semanticDeclaration) is not NamedTypeSymbol typeSymbol)
        {
            return;
        }

        var missingMembers = GetMissingInterfaceMembers(context, typeSymbol, declaration.Identifier.Span);
        if (CreateInsertion(context.Document.Text, declaration, missingMembers) is not { } change)
            return;

        context.RegisterCodeFix(CodeAction.CreateTextChange(
            "Implement missing interface members", context.Document.Id, change, EquivalenceKey));
    }

    private static bool IsPrimaryDiagnostic(CodeFixContext context, Diagnostic diagnostic)
    {
        foreach (var candidate in context.Diagnostics)
        {
            if (Matches(candidate, diagnostic, diagnostic.Location.SourceSpan))
                return ReferenceEquals(candidate, diagnostic);
        }

        return true;
    }

    private static bool Matches(Diagnostic candidate, Diagnostic diagnostic, TextSpan span) =>
        string.Equals(candidate.Id, diagnostic.Id, StringComparison.OrdinalIgnoreCase) &&
        candidate.Location.SourceSpan == span &&
        ReferenceEquals(candidate.Location.SourceTree, diagnostic.Location.SourceTree);

    private static BaseTypeDeclarationSyntax? FindTypeDeclaration(SyntaxNode root, TextSpan diagnosticSpan)
    {
        var token = root.FindToken(diagnosticSpan.Start);
        return token.Parent?.FirstAncestorOrSelf<BaseTypeDeclarationSyntax>();
    }

    private static IEnumerable<Symbol> GetMissingInterfaceMembers(
        CodeFixContext context, NamedTypeSymbol typeSymbol, TextSpan identifierSpan)
    {
        var requested = new Dictionary<string, HashSet<string>>(StringComparer.Ordinal);
        foreach (var diagnostic in context.Diagnostics)
        {
            if (!Matches(diagnostic, context.Diagnostic, identifierSpan))
                continue;

            var args = diagnostic.GetMessageArgs();
            if (args.Length < 3 || args[0] is not string type || type != typeSymbol.Name ||
                args[1] is not string member || args[2] is not string contract)
                continue;

            if (!requested.TryGetValue(contract, out var names))
            {
                names = new HashSet<string>(StringComparer.Ordinal);
                requested.Add(contract, names);
            }

            names.Add(member);
        }

        var missing = new List<Symbol>();
        foreach (var contract in typeSymbol.AllInterfaces)
        {
            var display = contract.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
            if (!requested.TryGetValue(display, out var names))
                continue;

            foreach (var member in contract.GetMembers())
            {
                if (names.Count == 0)
                    break;

                var name = member switch
                {
                    MethodSymbol { AssociatedSymbol: null } method when method.MethodKind is not (MethodKind.Constructor or MethodKind.StaticConstructor)
                        => method.ToDisplayString(MemberDisplayFormat),
                    PropertySymbol property => property.ToDisplayString(PropertyDisplayFormat),
                    _ => null
                };
                if (name is not null && names.Remove(name))
                    missing.Add(member);
            }
        }

        return missing.OrderBy(static member => member.Locations
            .FirstOrDefault(static location => location.IsInSource)?.SourceSpan.Start ?? int.MaxValue);
    }

    private static TextChange? CreateInsertion(SourceText text, BaseTypeDeclarationSyntax declaration, IEnumerable<Symbol> missing)
    {
        var close = declaration.CloseBraceToken.Span.Start;
        var line = GetLineStart(text, close);
        var indentEnd = GetIndentEnd(text, line, close);
        var ownLine = indentEnd == close;
        var position = ownLine ? line : close;
        var indent = text.ToString(TextSpan.FromBounds(line, indentEnd));
        var memberIndent = indent + "    ";
        var newline = GetNewline(text, line);
        var generated = new HashSet<string>(StringComparer.Ordinal);
        var builder = new StringBuilder();
        foreach (var member in missing)
        {
            var stub = member switch
            {
                MethodSymbol method => GenerateMethod(method),
                PropertySymbol property => GenerateProperty(property),
                _ => string.Empty
            };
            if (stub.Length == 0 || !generated.Add(stub))
                continue;

            if (builder.Length > 0 || !ownLine || HasContent(text, declaration.OpenBraceToken.Span.End, position))
                builder.Append(newline);
            builder.Append(memberIndent);
            builder.Append(stub.Replace("\n", newline + memberIndent, StringComparison.Ordinal));
            builder.Append(newline);
        }

        if (builder.Length == 0)
            return null;
        if (!ownLine)
            builder.Append(indent);
        return new TextChange(new TextSpan(position, 0), builder.ToString());
    }

    private static bool HasContent(SourceText text, int start, int end)
    {
        for (var i = start; i < end; i++)
        {
            if (!char.IsWhiteSpace(text[i]))
                return true;
        }

        return false;
    }

    private static int GetLineStart(SourceText text, int position) =>
        position - text.GetLineAndColumn(position).column + 1;

    private static int GetIndentEnd(SourceText text, int start, int end)
    {
        var index = start;
        while (index < end && text[index] is ' ' or '\t')
            index++;
        return index;
    }

    private static string GetNewline(SourceText text, int line)
    {
        if (line > 0)
        {
            if (text[line - 1] == '\r')
                return "\r";
            return line > 1 && text[line - 2] == '\r' ? "\r\n" : "\n";
        }

        var index = 0;
        while (index < text.Length && text[index] is not ('\r' or '\n'))
            index++;
        if (index == text.Length || text[index] == '\n')
            return "\n";
        return index + 1 < text.Length && text[index + 1] == '\n' ? "\r\n" : "\r";
    }

    private static string GenerateMethod(MethodSymbol method)
    {
        var modifiers = method.IsStatic ? "static " : string.Empty;
        var name = EscapeIdentifier(method.Name);
        var typeParameters = method.TypeParameters.IsDefaultOrEmpty
            ? string.Empty
            : "<" + string.Join(", ", method.TypeParameters.Select(
                static typeParameter => EscapeIdentifier(typeParameter.Name))) + ">";
        var parameters = string.Join(", ", method.Parameters.Select(FormatParameter));
        var returnType = method.ReturnType.ToDisplayStringKeywordAware(GeneratedTypeDisplayFormat);
        var signature = $"{modifiers}func {name}{typeParameters}({parameters}) -> {returnType}";

        var constraints = FormatConstraints(method.TypeParameters);
        return signature + constraints + " => " + PlaceholderExpression;
    }

    private static string GenerateProperty(PropertySymbol property)
    {
        var bindingKeyword = property.SetMethod is null ? "val" : "var";
        var name = property.IsIndexer ? "self" : EscapeIdentifier(property.Name);
        var parameters = property.IsIndexer
            ? "[" + string.Join(", ", property.Parameters.Select(FormatParameter)) + "]"
            : string.Empty;
        var type = property.Type.ToDisplayStringKeywordAware(GeneratedTypeDisplayFormat);
        var modifiers = property.IsStatic ? "static " : string.Empty;
        var declaration = $"{modifiers}{bindingKeyword} {name}{parameters}: {type}";

        if (property.GetMethod is not null && property.SetMethod is null)
            return declaration + " => " + PlaceholderExpression;

        var accessors = new List<string>();
        if (property.GetMethod is not null)
            accessors.Add("get => " + PlaceholderExpression);
        if (property.SetMethod is not null)
        {
            var setterKeyword = property.SetMethod.MethodKind == MethodKind.InitOnly ? "init" : "set";
            accessors.Add(setterKeyword + " => " + PlaceholderExpression);
        }

        return declaration + " {\n    " + string.Join("\n    ", accessors) + "\n}";
    }

    private static string FormatParameter(ParameterSymbol parameter)
    {
        var prefix = parameter.RefKind switch
        {
            RefKind.Ref => "ref ",
            RefKind.Out => "out ",
            RefKind.In or RefKind.RefReadOnly or RefKind.RefReadOnlyParameter => "in ",
            _ => string.Empty
        };
        if (parameter.IsVarParams)
            prefix += "params ";

        var name = EscapeIdentifier(parameter.Name);
        var type = parameter.Type.ToDisplayStringKeywordAware(GeneratedTypeDisplayFormat);
        return $"{prefix}{name}: {type}";
    }

    private static string FormatConstraints(ImmutableArray<TypeParameterSymbol> typeParameters)
    {
        if (typeParameters.IsDefaultOrEmpty)
            return string.Empty;

        var builder = new StringBuilder();
        foreach (var typeParameter in typeParameters)
        {
            var constraints = new List<string>();
            var kind = typeParameter.ConstraintKind;
            if ((kind & TypeParameterConstraintKind.FunctionType) != 0)
                constraints.Add("func");
            if ((kind & TypeParameterConstraintKind.ReferenceType) != 0)
                constraints.Add("class");
            if ((kind & TypeParameterConstraintKind.ValueType) != 0)
                constraints.Add("struct");
            if ((kind & TypeParameterConstraintKind.NotNull) != 0)
                constraints.Add("notnull");

            constraints.AddRange(typeParameter.ConstraintTypes.Select(type =>
                type.ToDisplayStringKeywordAware(GeneratedTypeDisplayFormat)));

            if ((kind & TypeParameterConstraintKind.Constructor) != 0)
                constraints.Add("new()");
            if ((kind & TypeParameterConstraintKind.AllowByRefLike) != 0)
                constraints.Add("allows ref struct");

            if (constraints.Count > 0)
            {
                builder.Append(" where ");
                builder.Append(EscapeIdentifier(typeParameter.Name));
                builder.Append(": ");
                builder.Append(string.Join(", ", constraints.Distinct(StringComparer.Ordinal)));
            }
        }

        return builder.ToString();
    }

    private static string EscapeIdentifier(string identifier)
        => SyntaxFacts.EscapeIdentifier(identifier);
}
