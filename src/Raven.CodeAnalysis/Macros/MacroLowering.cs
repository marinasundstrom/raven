using System.Text;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

using static Raven.CodeAnalysis.Macros.MacroLoweringSyntax;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroLowering
{
    public static SyntaxTree Lower(
        SyntaxTree syntaxTree,
        MacroLoweringServices services)
    {
        var macroDeclarations = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<MacroDeclarationSyntax>()
            .Cast<SyntaxNode>();
        var methodShapedClasses = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<ClassDeclarationSyntax>()
            .Where(LocalMacroSyntaxClassifier.IsMethodShapedMacroClass)
            .Cast<SyntaxNode>();
        var declarations = macroDeclarations
            .Concat(methodShapedClasses)
            .OrderByDescending(static declaration => declaration.Span.Start)
            .ToArray();
        if (declarations.Length == 0)
            return syntaxTree;

        var source = syntaxTree.GetText()!.ToString();
        var lowered = new StringBuilder(source);
        foreach (var declaration in declarations)
        {
            lowered.Remove(declaration.Span.Start, declaration.Span.Length);
            lowered.Insert(
                declaration.Span.Start,
                declaration switch
                {
                    MacroDeclarationSyntax macro => LowerDeclaration(source, macro, services),
                    ClassDeclarationSyntax methodClass => MacroMethodLowering.Lower(source, methodClass, services),
                    _ => throw new InvalidOperationException(),
                });
        }

        return SyntaxTree.ParseText(
            SourceText.From(lowered.ToString(), syntaxTree.Encoding),
            syntaxTree.Options,
            syntaxTree.FilePath);
    }

    private static string LowerDeclaration(
        string source,
        MacroDeclarationSyntax declaration,
        MacroLoweringServices services)
    {
        var providerName = MacroNaming.GetImplementationTypeName(declaration.Identifier.ValueText);
        var symbol = services.GetDeclaredSymbol(declaration) as MacroDeclarationSymbol;
        var isAttached = symbol?.ApplicationKind == MacroApplicationKind.Attached ||
            declaration.ParameterList.Parameters.Any(static parameter =>
                parameter.OnKeyword.Kind != SyntaxKind.None);
        var isPublic = symbol?.DeclaredAccessibility == Accessibility.Public;
        var parameters = declaration.ParameterList.Parameters
            .Select((syntax, index) => (
                Syntax: syntax,
                Role: symbol?.Parameters[index].MacroRole ?? MacroParameterRole.Value,
                Source: symbol?.ParameterBindings[index].Source ?? MacroParameterSource.Value,
                DeclarationOrdinal: index,
                Parameter: symbol?.Parameters[index],
                InvocationOrdinal: symbol?.ParameterBindings[index].InvocationArgumentOrdinal,
                ContextKind: symbol is null
                    ? MacroContextKind.None
                    : MacroParameterRoleFacts.GetContextKind(symbol.Parameters[index].Type)))
            .ToArray();
        var tokenStreamParameters = parameters
            .Where(static parameter =>
                parameter.Role == MacroParameterRole.TokenBody)
            .ToArray();
        var contextParameters = parameters
            .Where(static parameter =>
                parameter.ContextKind == MacroContextKind.TokenTree)
            .ToArray();
        var freestandingContextParameters = parameters
            .Where(static parameter =>
                parameter.ContextKind == MacroContextKind.Freestanding)
            .ToArray();
        var attachedContextParameters = parameters
            .Where(static parameter =>
                parameter.ContextKind == MacroContextKind.Attached)
            .ToArray();
        var declarationInputParameters = parameters
            .Where(static parameter =>
                parameter.Role == MacroParameterRole.DeclarationInput)
            .ToArray();
        var valueParameters = parameters
            .Where(static parameter =>
                parameter.Role is not (
                    MacroParameterRole.TokenBody or
                    MacroParameterRole.Context or
                    MacroParameterRole.AttachedTarget or
                    MacroParameterRole.DeclarationInput))
            .ToArray();
        var hasTokenTreeBody = tokenStreamParameters.Length > 0 || contextParameters.Length > 0;
        var hasEditorMetadataContributions = declaration.DescendantNodes()
            .OfType<MacroExpansionStatementSyntax>()
            .Any(static statement => statement.Keyword.ValueText is "fragment" or "token");
        var capabilityClauses = declaration.CapabilityClauses
            .GroupBy(static clause => clause.CapabilityKeyword.ValueText, StringComparer.Ordinal)
            .ToDictionary(
                static group => group.Key,
                static group => group.First(),
                StringComparer.Ordinal);
        var hasParameters = valueParameters.Length > 0;
        var usedNames = declaration.DescendantTokens()
            .Where(static token => token.Kind == SyntaxKind.IdentifierToken)
            .Select(static token => token.ValueText)
            .ToHashSet(StringComparer.Ordinal);
        var contextVariableName = AllocateGeneratedName(usedNames, "__macroContext");
        var executionVariableName = AllocateGeneratedName(usedNames, "__macroExecution");
        var resultBuilderName = AllocateGeneratedName(usedNames, "__macroResultBuilder");
        var interfaceName = "Raven.CodeAnalysis.Macros.IMacroExecutor";
        var contextName = hasTokenTreeBody
            ? "Raven.CodeAnalysis.Macros.TokenTreeMacroContext"
            : isAttached
            ? "Raven.CodeAnalysis.Macros.AttachedMacroContext"
            : "Raven.CodeAnalysis.Macros.FreestandingMacroContext";
        var categoryResultName = hasTokenTreeBody
            ? "Raven.CodeAnalysis.Macros.FreestandingMacroExpansionResult"
            : isAttached
            ? "Raven.CodeAnalysis.Macros.MacroExpansionResult"
            : "Raven.CodeAnalysis.Macros.FreestandingMacroExpansionResult";
        var buildMethod = isAttached && !hasTokenTreeBody ? "BuildAttached" : "BuildFreestanding";
        var resultFactory = isAttached && !hasTokenTreeBody ? "Attached" : "Freestanding";
        if (hasEditorMetadataContributions)
            interfaceName += ", Raven.CodeAnalysis.Macros.IMacroExpansionMetadataProvider";
        foreach (var capability in capabilityClauses.Keys)
            interfaceName += $", {GetCapabilityInterface(capability)}";

        var builder = new StringBuilder();
        if (declaration.TypeParameterList is { Parameters.Count: > 0 } typeParameterList)
        {
            for (var index = 0; index < typeParameterList.Parameters.Count; index++)
            {
                builder.AppendLine(
                    $"[Raven.CodeAnalysis.Macros.MacroExecutorTypeParameter(\"{EscapeString(typeParameterList.Parameters[index].Identifier.ValueText)}\", {index})]");
            }
        }
        foreach (var parameter in parameters)
        {
            var parameterType = GetParameterType(parameter);
            var typeDisplayName = parameter.Syntax.TypeAnnotation?.Type.ToString() ?? "object";
            var invocationOrdinal = parameter.InvocationOrdinal is { } ordinal
                ? ordinal.ToString(System.Globalization.CultureInfo.InvariantCulture)
                : "-1";
            var isRequired = parameter.InvocationOrdinal is not null &&
                parameter.Syntax.DefaultValue is null;
            var defaultValueDisplay = parameter.Syntax.DefaultValue?.Value.ToString() ?? string.Empty;
            builder.AppendLine(
                $"[Raven.CodeAnalysis.Macros.MacroExecutorParameter(\"{EscapeString(parameter.Syntax.Identifier.ValueText)}\", typeof({parameterType}), \"{EscapeString(typeDisplayName)}\", Raven.CodeAnalysis.Macros.MacroParameterSource.{parameter.Source}, {parameter.DeclarationOrdinal}, {invocationOrdinal}, {isRequired.ToString().ToLowerInvariant()}, \"{EscapeString(defaultValueDisplay)}\")]");
        }
        builder.AppendLine($"{(isPublic ? "public " : string.Empty)}class {providerName} : {interfaceName} {{");
        builder.AppendLine(
            $"    val Namespace: string => \"{EscapeString(GetDeclaredNamespace(declaration))}\"");
        builder.AppendLine(
            $"    val Name: string => \"{EscapeString(declaration.Identifier.ValueText)}\"");
        if (symbol?.GetDocumentationComment() is { } documentation &&
            !string.IsNullOrWhiteSpace(documentation.Content))
        {
            builder.AppendLine(
                $"    val Documentation: string? => \"{EscapeString(documentation.Content)}\"");
            builder.AppendLine(
                $"    val DocumentationFormat: Raven.CodeAnalysis.DocumentationFormat => Raven.CodeAnalysis.DocumentationFormat.{documentation.Format}");
        }
        if (GetMacroAlias(declaration) is { } alias)
        {
            builder.AppendLine(
                $"    val Alias: string? => \"{EscapeString(alias)}\"");
        }
        if (GetMacroCarrier(declaration) is { } carrier)
        {
            builder.AppendLine(
                $"    val CarrierKinds: Raven.CodeAnalysis.Macros.MacroCarrierKinds => {carrier.CarrierKinds}");
            if (carrier.BodyRequirement is { } bodyRequirement)
            {
                builder.AppendLine(
                    $"    val BodyRequirement: Raven.CodeAnalysis.Macros.MacroBodyRequirement => {bodyRequirement}");
            }
        }
        if (!isAttached)
        {
            builder.AppendLine(
                $"    val InvocationTargets: Raven.CodeAnalysis.Macros.MacroInvocationTargets => {GetInvocationTargetsExpression(symbol?.InvocationTargets ?? MacroInvocationTargets.Expression)}");
            if (TryGetExpressionResultType(symbol?.ReturnType, out var expressionResultType))
            {
                builder.AppendLine(
                    $"    val ExpressionResultType: System.Type? => typeof({expressionResultType})");
            }
        }
        if (isAttached)
        {
            builder.AppendLine(
                $"    val Targets: Raven.CodeAnalysis.Macros.MacroTarget => Raven.CodeAnalysis.Macros.MacroTarget.{symbol?.Targets ?? MacroTarget.None}");
        }

        builder.AppendLine(
            $"    val ApplicationKind: Raven.CodeAnalysis.Macros.MacroApplicationKind => Raven.CodeAnalysis.Macros.MacroApplicationKind.{(isAttached ? "Attached" : "Freestanding")}");
        if (hasTokenTreeBody)
            builder.AppendLine("    val HasTokenBody: bool => true");
        if (hasParameters)
            builder.AppendLine("    val AcceptsArguments: bool => true");

        foreach (var capability in capabilityClauses)
            AppendCapabilityForwarder(builder, capability.Key, capability.Value.Handler.ToString());

        builder.AppendLine(
            $"    func Expand({executionVariableName}: Raven.CodeAnalysis.Macros.MacroExecutionContext) -> Raven.CodeAnalysis.Macros.MacroExecutionResult {{");
        builder.AppendLine(
            $"        let {contextVariableName} = {executionVariableName}.GetContext<{contextName}>()");
        builder.AppendLine(
            $"        let {resultBuilderName} = Raven.CodeAnalysis.Macros.MacroExpansionResultBuilder()");

        foreach (var parameter in valueParameters)
        {
            var parameterType = GetParameterType(parameter);
            var argumentAccessor = parameter.Syntax.DefaultValue is null
                ? "GetArgument"
                : "GetArgumentOrDefault";
            var defaultArgument = parameter.Syntax.DefaultValue is null
                ? string.Empty
                : $", {parameter.Syntax.DefaultValue.Value}";
            builder.AppendLine(
                $"        let {parameter.Syntax.Identifier.ValueText}: {parameterType} = {executionVariableName}.{argumentAccessor}<{parameterType}>({parameter.InvocationOrdinal ?? 0}, \"{EscapeString(parameter.Syntax.Identifier.ValueText)}\"{defaultArgument})");
        }

        if (tokenStreamParameters.Length > 0)
        {
            var tokenStreamParameter = tokenStreamParameters[0];
            builder.AppendLine(
                $"        let {tokenStreamParameter.Syntax.Identifier.ValueText}: Raven.CodeAnalysis.Macros.IMacroTokenStream = {contextVariableName}.CreateTokenStream()");
        }
        foreach (var contextParameter in contextParameters)
        {
            builder.AppendLine(
                $"        let {contextParameter.Syntax.Identifier.ValueText}: Raven.CodeAnalysis.Macros.TokenTreeMacroContext = {contextVariableName}");
        }
        foreach (var contextParameter in freestandingContextParameters)
        {
            builder.AppendLine(
                $"        let {contextParameter.Syntax.Identifier.ValueText}: Raven.CodeAnalysis.Macros.FreestandingMacroContext = {contextVariableName}");
        }
        foreach (var contextParameter in attachedContextParameters)
        {
            builder.AppendLine(
                $"        let {contextParameter.Syntax.Identifier.ValueText}: Raven.CodeAnalysis.Macros.AttachedMacroContext = {contextVariableName}");
        }
        foreach (var declarationInputParameter in declarationInputParameters)
        {
            builder.AppendLine(
                $"        let {declarationInputParameter.Syntax.Identifier.ValueText}: Raven.CodeAnalysis.Syntax.FreestandingMacroDeclarationSyntax = {executionVariableName}.GetDeclarationInput<Raven.CodeAnalysis.Syntax.FreestandingMacroDeclarationSyntax>()");
        }

        if (!hasTokenTreeBody && parameters.FirstOrDefault(static parameter =>
                parameter.Role == MacroParameterRole.AttachedTarget) is { Syntax: { } targetParameter })
        {
            AppendTargetBinding(
                builder,
                targetParameter,
                categoryResultName,
                resultFactory,
                contextVariableName);
        }

        AppendLoweredBody(
            builder,
            source,
            declaration,
            resultBuilderName,
            buildMethod,
            resultFactory);
        if (!EndsWithExpand(declaration))
            builder.AppendLine(
                $"        return Raven.CodeAnalysis.Macros.MacroExecutionResult.{resultFactory}({resultBuilderName}.{buildMethod}())");
        builder.AppendLine("    }");
        builder.AppendLine("}");
        return builder.ToString();
    }

    private static string GetParameterType(
        (
            ParameterSyntax Syntax,
            MacroParameterRole Role,
            MacroParameterSource Source,
            int DeclarationOrdinal,
            ParameterSymbol? Parameter,
            int? InvocationOrdinal,
            MacroContextKind ContextKind) parameter)
        => parameter.Parameter?.Type.TypeKind == TypeKind.TypeParameter
            ? "object"
            : MacroParameterRoleFacts.GetLoweredTypeName(
                parameter.Syntax,
                parameter.Role);

    private static bool TryGetExpressionResultType(
        TypeSymbol? returnType,
        out string expressionResultType)
    {
        if (returnType is NamedTypeSymbol { TypeArguments.Length: 1 } namedType &&
            MacroParameterRoleFacts.IsExpressionSyntaxFacade(namedType))
        {
            expressionResultType = namedType.TypeArguments[0].ToDisplayString(
                SymbolDisplayFormat.RavenCodeGenerationFormat);
            return true;
        }

        expressionResultType = string.Empty;
        return false;
    }

    internal static string? GetMacroAlias(MacroDeclarationSyntax declaration)
        => MacroLoweringSyntax.GetMacroAlias(declaration);

    internal static (string CarrierKinds, string? BodyRequirement)? GetMacroCarrier(MacroDeclarationSyntax declaration)
        => MacroLoweringSyntax.GetMacroCarrier(declaration);
}
