using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

/// <summary>
/// Reports explicitly-qualified union case construction where a target union type is already known
/// (for example, invocation arguments with a discriminated-union parameter).
/// </summary>
public sealed class PreferTargetTypedUnionCaseInTargetTypedContextAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9011";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Prefer target-typed union case syntax",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Target type is already '{0}' here — you can use a case directly.",
        category: "Typing",
        defaultSeverity: DiagnosticSeverity.Info);

    public override void Initialize(AnalysisContext context)
    {
        context.RegisterSyntaxNodeAction(AnalyzeInvocation, SyntaxKind.InvocationExpression);
        context.RegisterSyntaxNodeAction(AnalyzeLocalDeclaration, SyntaxKind.LocalDeclarationStatement);
    }

    private static void AnalyzeInvocation(SyntaxNodeAnalysisContext context)
    {
        if (!SuggestionsDiagnosticProperties.IsSuggestionModeEnabled(context.Compilation))
            return;

        if (context.Node is not InvocationExpressionSyntax invocation)
            return;

        // Receiver-binding invocations can be present inside conditional-access forms (e.g. `f?(2)`).
        // Binding these directly through GetSymbolInfo can throw for unsupported paths; they are not
        // relevant to this analyzer's target-typed union-case preference.
        if (invocation.Expression is ReceiverBindingExpressionSyntax)
            return;

        MethodSymbol? method = null;
        var arguments = invocation.ArgumentList.Arguments;
        for (var i = 0; i < arguments.Count; i++)
        {
            var argument = arguments[i];
            if (UnionCaseAccess.GetMember(argument.Expression) is null)
                continue;

            if (method is null)
            {
                try
                {
                    method = context.SemanticModel.GetSymbolInfo(invocation, context.CancellationToken).Symbol as MethodSymbol;
                }
                catch (NotSupportedException)
                {
                    return;
                }
                if (method is null)
                    return;
            }

            if (GetTargetParameter(method, argument, i) is not { } parameter)
                continue;

            if (!TryCreateSuggestion(argument.Expression, parameter.Type, context.SemanticModel, out var suggestion))
                continue;

            Report(context, suggestion);
        }
    }

    internal static bool TryCreateSuggestion(
        ExpressionSyntax expression,
        TypeSymbol targetType,
        SemanticModel semanticModel,
        out Suggestion suggestion)
    {
        suggestion = default;

        if (UnionCaseAccess.GetMember(expression) is not { } member)
            return false;

        var targetUnion = targetType.TryGetUnion();
        if (targetUnion is null)
            return false;

        var qualifiedType = semanticModel.GetTypeInfo(member.Expression).Type;
        if (qualifiedType is null || qualifiedType.TypeKind == TypeKind.Error)
            return false;

        var qualifiedUnion = qualifiedType.TryGetUnion();
        if (qualifiedUnion is null)
            return false;

        if (!SymbolEqualityComparer.Default.Equals(qualifiedUnion, targetUnion))
            return false;

        if (!UnionCaseAccess.IsCase(qualifiedUnion, member))
            return false;

        var rewritten = UnionCaseAccess.Rewrite(expression, member);
        var original = expression.ToString().TrimEnd();

        if (string.Equals(original, rewritten, StringComparison.Ordinal))
            return false;

        var targetTypeText = targetUnion.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        suggestion = new Suggestion(expression.GetLocation(), original, rewritten, targetTypeText);
        return true;
    }

    internal static bool TryCreateSuggestion(
        ExpressionSyntax expression,
        SemanticModel semanticModel,
        out Suggestion suggestion)
    {
        suggestion = default;

        if (UnionCaseAccess.GetMember(expression) is null)
            return false;

        var typeInfo = semanticModel.GetTypeInfo(expression);
        if (typeInfo.ConvertedType is null || typeInfo.ConvertedType.TypeKind == TypeKind.Error)
            return false;

        return TryCreateSuggestion(expression, typeInfo.ConvertedType, semanticModel, out suggestion);
    }

    private static void AnalyzeLocalDeclaration(SyntaxNodeAnalysisContext context)
    {
        if (!SuggestionsDiagnosticProperties.IsSuggestionModeEnabled(context.Compilation))
            return;

        if (context.Node is not LocalDeclarationStatementSyntax localDeclaration)
            return;

        foreach (var declarator in localDeclaration.Declaration.Declarators)
        {
            if (declarator.TypeAnnotation is null || declarator.Initializer is null)
                continue;

            var targetType = context.SemanticModel.GetTypeInfo(declarator.TypeAnnotation.Type).Type;
            if (targetType is null || targetType.TypeKind == TypeKind.Error)
                continue;

            if (!TryCreateSuggestion(declarator.Initializer.Value, targetType, context.SemanticModel, out var suggestion))
                continue;

            Report(context, suggestion);
        }
    }

    private static void Report(SyntaxNodeAnalysisContext context, Suggestion suggestion)
    {
        var properties = SuggestionsDiagnosticProperties.CreateRewriteSuggestion(
            suggestion.OriginalExpressionText,
            suggestion.RewrittenExpressionText);

        var diagnostic = new Diagnostic(
            Descriptor,
            suggestion.Location,
            [suggestion.TargetUnionTypeText],
            properties: properties);

        context.ReportDiagnostic(diagnostic);
    }

    private static ParameterSymbol? GetTargetParameter(MethodSymbol method, ArgumentSyntax argument, int index)
    {
        var parameters = method.Parameters;
        if (argument.NameColon is not { } label)
            return index < parameters.Length ? parameters[index] : null;

        var name = label.Name.Identifier.ValueText;
        foreach (var parameter in parameters)
        {
            if (string.Equals(parameter.Name, name, StringComparison.OrdinalIgnoreCase))
                return parameter;
        }
        return null;
    }

    internal readonly record struct Suggestion(
        Location Location,
        string OriginalExpressionText,
        string RewrittenExpressionText,
        string TargetUnionTypeText);
}
