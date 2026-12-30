using System.Text;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Macros.MacroLoweringSyntax;

namespace Raven.CodeAnalysis.Macros;

internal static class MacroMethodLowering
{
    internal static string Lower(
        string source,
        ClassDeclarationSyntax declaration,
        MacroLoweringServices services)
    {
        var expand = declaration.Members
            .OfType<MethodDeclarationSyntax>()
            .Single(static method => method.Identifier.ValueText == "Expand");
        var methodSymbol = services.GetDeclaredSymbol(expand) as MethodSymbol;
        var parameters = expand.ParameterList.Parameters
            .Select((syntax, index) =>
            {
                var parameter = methodSymbol?.Parameters[index];
                var role = parameter is null
                    ? MacroParameterRole.Value
                    : MacroParameterRoleFacts.GetRole(parameter.Type);
                return (
                    Syntax: syntax,
                    Parameter: parameter,
                    Role: role,
                    ContextKind: parameter is null
                        ? MacroContextKind.None
                        : MacroParameterRoleFacts.GetContextKind(parameter.Type));
            })
            .ToArray();
        var isAttached = parameters.Any(static parameter => parameter.ContextKind == MacroContextKind.Attached) ||
            methodSymbol?.ReturnType.Name == nameof(MacroExpansionResult);
        var hasTokenTreeBody = parameters.Any(static parameter =>
            parameter.Role == MacroParameterRole.TokenBody ||
            parameter.ContextKind == MacroContextKind.TokenTree);
        var invocationOrdinal = 0;
        var parameterMetadata = parameters
            .Select((parameter, declarationOrdinal) =>
            {
                var source = isAttached &&
                    parameter.Parameter is not null &&
                    MacroParameterRoleFacts.IsAttachedTargetType(parameter.Parameter.Type)
                        ? MacroParameterSource.AttachedTarget
                        : parameter.Role switch
                        {
                            MacroParameterRole.SyntaxInput => MacroParameterSource.SyntaxInput,
                            MacroParameterRole.Context => MacroParameterSource.Context,
                            MacroParameterRole.TokenBody => MacroParameterSource.TokenBody,
                            MacroParameterRole.DeclarationInput => MacroParameterSource.DeclarationInput,
                            _ => MacroParameterSource.Value,
                        };
                return (
                    parameter.Syntax,
                    parameter.Parameter,
                    parameter.Role,
                    Source: source,
                    DeclarationOrdinal: declarationOrdinal,
                    InvocationOrdinal: source is MacroParameterSource.Value or MacroParameterSource.SyntaxInput
                        ? invocationOrdinal++
                        : -1);
            })
            .ToArray();
        var usedNames = declaration.DescendantTokens()
            .Where(static token => token.Kind == SyntaxKind.IdentifierToken)
            .Select(static token => token.ValueText)
            .ToHashSet(StringComparer.Ordinal);
        var executionName = AllocateGeneratedName(usedNames, "__macroExecution");
        var resultName = AllocateGeneratedName(usedNames, "__macroResult");
        var helperName = AllocateGeneratedName(usedNames, "__ExpandAuthored");
        var declaredName = declaration.Identifier.ValueText.EndsWith("Macro", StringComparison.Ordinal)
            ? declaration.Identifier.ValueText[..^"Macro".Length]
            : declaration.Identifier.ValueText;
        var namespaceName = GetDeclaredNamespace(declaration);
        var builder = new StringBuilder();

        foreach (var attributeList in declaration.AttributeLists)
            builder.AppendLine(source.Substring(attributeList.Span.Start, attributeList.Span.Length));

        foreach (var typeParameter in (declaration.TypeParameterList?.Parameters ?? []).Select((syntax, ordinal) => (syntax, ordinal)))
        {
            builder.AppendLine(
                $"[Raven.CodeAnalysis.Macros.MacroExecutorTypeParameter(\"{EscapeString(typeParameter.syntax.Identifier.ValueText)}\", {typeParameter.ordinal})]");
        }
        foreach (var parameter in parameterMetadata)
        {
            var runtimeType = parameter.Parameter?.Type.TypeKind == TypeKind.TypeParameter
                ? "object"
                : MacroParameterRoleFacts.GetLoweredTypeName(parameter.Syntax, parameter.Role);
            var typeDisplay = parameter.Syntax.TypeAnnotation?.Type.ToString() ?? "object";
            var isRequired = parameter.InvocationOrdinal >= 0 && parameter.Syntax.DefaultValue is null;
            var defaultDisplay = parameter.Syntax.DefaultValue?.Value.ToString() ?? string.Empty;
            builder.AppendLine(
                $"[Raven.CodeAnalysis.Macros.MacroExecutorParameter(\"{EscapeString(parameter.Syntax.Identifier.ValueText)}\", typeof({runtimeType}), \"{EscapeString(typeDisplay)}\", Raven.CodeAnalysis.Macros.MacroParameterSource.{parameter.Source}, {parameter.DeclarationOrdinal}, {parameter.InvocationOrdinal}, {isRequired.ToString().ToLowerInvariant()}, \"{EscapeString(defaultDisplay)}\")]");
        }

        var visibility = declaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.PublicKeyword)
            ? "public "
            : string.Empty;
        var capabilityInterfaces = declaration.BaseList?.Types
            .Where(static baseType => !IsInterfaceNamed(baseType.Type, nameof(IMacroDefinition)))
            .Select(static baseType => baseType.Type.ToString()) ?? [];
        var executorInterfaces = string.Join(
            ", ",
            new[] { "Raven.CodeAnalysis.Macros.IMacroExecutor" }.Concat(capabilityInterfaces));
        builder.AppendLine($"{visibility}class {declaration.Identifier.ValueText} : {executorInterfaces} {{");
        if (!HasDeclaredMember(declaration, nameof(IMacroDefinition.Namespace)))
            builder.AppendLine($"    val Namespace: string => \"{EscapeString(namespaceName)}\"");
        if (!HasDeclaredMember(declaration, nameof(IMacroDefinition.Name)))
            builder.AppendLine($"    val Name: string => \"{EscapeString(declaredName)}\"");
        builder.AppendLine(
            $"    val ApplicationKind: Raven.CodeAnalysis.Macros.MacroApplicationKind => Raven.CodeAnalysis.Macros.MacroApplicationKind.{(isAttached ? "Attached" : "Freestanding")}");
        if (parameterMetadata.Any(static parameter => parameter.InvocationOrdinal >= 0))
            builder.AppendLine("    val AcceptsArguments: bool => true");
        if (hasTokenTreeBody)
            builder.AppendLine("    val HasTokenBody: bool => true");

        builder.AppendLine($"    func Expand({executionName}: Raven.CodeAnalysis.Macros.MacroExecutionContext) -> Raven.CodeAnalysis.Macros.MacroExecutionResult {{");
        foreach (var parameter in parameterMetadata)
        {
            var runtimeType = parameter.Parameter?.Type.TypeKind == TypeKind.TypeParameter
                ? "object"
                : MacroParameterRoleFacts.GetLoweredTypeName(parameter.Syntax, parameter.Role);
            var value = parameter.Source switch
            {
                MacroParameterSource.Context => $"{executionName}.GetContext<{runtimeType}>()",
                MacroParameterSource.TokenBody => $"{executionName}.GetContext<Raven.CodeAnalysis.Macros.TokenTreeMacroContext>().CreateTokenStream()",
                MacroParameterSource.AttachedTarget => $"{executionName}.GetAttachedTarget<{runtimeType}>()",
                MacroParameterSource.DeclarationInput => $"{executionName}.GetDeclarationInput<{runtimeType}>()",
                _ when parameter.Syntax.DefaultValue is { } defaultValue =>
                    $"{executionName}.GetArgumentOrDefault<{runtimeType}>({parameter.InvocationOrdinal}, \"{EscapeString(parameter.Syntax.Identifier.ValueText)}\", {defaultValue.Value})",
                _ => $"{executionName}.GetArgument<{runtimeType}>({parameter.InvocationOrdinal}, \"{EscapeString(parameter.Syntax.Identifier.ValueText)}\")",
            };
            builder.AppendLine($"        let {parameter.Syntax.Identifier.ValueText}: {runtimeType} = {value}");
        }
        builder.AppendLine($"        let {resultName} = {helperName}({string.Join(", ", parameterMetadata.Select(static parameter => parameter.Syntax.Identifier.ValueText))})");
        AppendMethodResult(builder, methodSymbol?.ReturnType, expand.ReturnType?.Type, resultName, isAttached);
        builder.AppendLine("    }");

        var helperParameters = string.Join(", ", parameterMetadata.Select(parameter =>
        {
            var runtimeType = parameter.Parameter?.Type.TypeKind == TypeKind.TypeParameter
                ? "object"
                : MacroParameterRoleFacts.GetLoweredTypeName(parameter.Syntax, parameter.Role);
            return $"{parameter.Syntax.Identifier.ValueText}: {runtimeType}";
        }));
        var helperReturnType = methodSymbol?.ReturnType.TypeKind == TypeKind.TypeParameter
            ? "object"
            : expand.ReturnType?.Type.ToString() ?? "object";
        if (expand.Body is { } body)
        {
            builder.AppendLine($"    func {helperName}({helperParameters}) -> {helperReturnType} {source.Substring(body.Span.Start, body.Span.Length)}");
        }
        else if (expand.ExpressionBody is { } expressionBody)
        {
            builder.AppendLine($"    func {helperName}({helperParameters}) -> {helperReturnType} => {expressionBody.Expression}");
        }

        var typeParameterNames = declaration.TypeParameterList?.Parameters
            .Select(static parameter => parameter.Identifier.ValueText)
            .ToHashSet(StringComparer.Ordinal) ?? [];
        // Enumerating a syntax list can create fresh wrappers for the same node.
        foreach (var member in declaration.Members.Where(member => !(ReferenceEquals(member.Green, expand.Green) && member.Position == expand.Position)))
        {
            builder.AppendLine(EraseTypeParameters(source, member, typeParameterNames));
        }
        builder.AppendLine("}");
        return builder.ToString();
    }

    private static void AppendMethodResult(
        StringBuilder builder,
        TypeSymbol? returnType,
        TypeSyntax? returnTypeSyntax,
        string resultName,
        bool isAttached)
    {
        var returnTypeName = returnType?.ToDisplayString() ?? returnTypeSyntax?.ToString() ?? "object";
        if (returnTypeName.EndsWith(nameof(MacroExecutionResult), StringComparison.Ordinal))
            builder.AppendLine($"        return {resultName}");
        else if (returnTypeName.EndsWith(nameof(FreestandingMacroExpansionResult), StringComparison.Ordinal))
            builder.AppendLine($"        return Raven.CodeAnalysis.Macros.MacroExecutionResult.Freestanding({resultName})");
        else if (returnTypeName.EndsWith(nameof(MacroExpansionResult), StringComparison.Ordinal))
            builder.AppendLine($"        return Raven.CodeAnalysis.Macros.MacroExecutionResult.Attached({resultName})");
        else if (isAttached)
            builder.AppendLine($"        return Raven.CodeAnalysis.Macros.MacroExecutionResult.Attached(Raven.CodeAnalysis.Macros.MacroExpansionResult.FromReplacement({resultName}))");
        else
            builder.AppendLine($"        return Raven.CodeAnalysis.Macros.MacroExecutionResult.Freestanding(Raven.CodeAnalysis.Macros.FreestandingMacroExpansionResult.FromNode({resultName}))");
    }

}
