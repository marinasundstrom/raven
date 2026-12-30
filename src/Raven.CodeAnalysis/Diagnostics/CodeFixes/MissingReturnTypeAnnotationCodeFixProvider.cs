using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

/// <summary>
/// Reference code fix that applies the inferred return type suggested by
/// <see cref="MissingReturnTypeAnnotationAnalyzer"/>.
/// </summary>
public sealed class MissingReturnTypeAnnotationCodeFixProvider : CodeFixProvider
{
    private const string EquivalenceKey = nameof(MissingReturnTypeAnnotationCodeFixProvider);
    private static readonly ImmutableArray<string> FixableIds = [MissingReturnTypeAnnotationAnalyzer.DiagnosticId];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!string.Equals(diagnostic.Id, MissingReturnTypeAnnotationAnalyzer.DiagnosticId, StringComparison.OrdinalIgnoreCase))
            return;

        if (!diagnostic.Location.IsInSource)
            return;

        var args = diagnostic.GetMessageArgs();
        if (args.Length < 2 || args[1] is not string returnType || string.IsNullOrWhiteSpace(returnType))
            return;

        var root = context.Document.SyntaxTree?.GetRoot(context.CancellationToken);
        var span = diagnostic.Location.SourceSpan;
        if (root is null || span.End > root.FullSpan.End)
            return;

        // RAV9001 points at the declaration's identifier, even inside another method.
        var token = root.FindToken(span.Start);
        var parameters = token.Parent switch
        {
            MethodDeclarationSyntax { ReturnType: null } method when method.Identifier.Span == span => method.ParameterList,
            FunctionStatementSyntax { ReturnType: null } function when function.Identifier.Span == span => function.ParameterList,
            _ => null
        };
        if (parameters is null || parameters.CloseParenToken.IsMissing)
            return;

        var change = new TextChange(new TextSpan(parameters.Span.End, 0), $" -> {returnType}");
        context.RegisterCodeFix(CodeAction.CreateTextChange(
            $"Add return type annotation '-> {returnType}'", context.Document.Id, change, EquivalenceKey));
    }
}
