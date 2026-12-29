using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroSignatureHelpService
{
    public static MacroSignatureHelp? GetSignatureHelp(MacroSignatureServices services, int position)
    {
        var root = services.SyntaxTree.GetRoot();
        var argumentList = FindArgumentList(root, position);
        if (argumentList is null)
            return null;

        switch (argumentList.Parent)
        {
            case AttributeSyntax attribute when attribute.TryGetMacroName(out var name):
                return CreateSignature(services, argumentList, position, name, attribute.Name, attribute, MacroKind.AttachedDeclaration);
            case ParenthesizedMacroCarrierSyntax { Parent: { } carrier }
                when FreestandingMacroInvocation.TryCreate(carrier, out var invocation) && invocation.TryGetMacroName(out var name):
                return CreateSignature(services, argumentList, position, name, invocation.Name, carrier, MacroKind.Freestanding);
            default:
                return null;
        }
    }

    private static MacroSignatureHelp? CreateSignature(MacroSignatureServices services, ArgumentListSyntax argumentList,
        int position, string name, TypeSyntax nameSyntax, SyntaxNode invocation, MacroKind expectedKind)
    {
        if (services.TryGetLocalParameterBindings(invocation, name, nameSyntax, expectedKind, out var bindings))
        {
            var localParameters = bindings
                .Where(static binding => binding.InvocationArgumentOrdinal is not null)
                .OrderBy(static binding => binding.InvocationArgumentOrdinal)
                .Select(static binding => CreateParameter(binding))
                .ToImmutableArray();
            var localActiveParameter = GetActiveParameter(argumentList, localParameters, position);
            var hasLocalTokenTreeBody = bindings.Any(
                static binding => binding.Source == MacroParameterSource.TokenBody);
            return new MacroSignatureHelp(
                nameSyntax.ToString(),
                expectedKind,
                localParameters,
                localActiveParameter,
                hasLocalTokenTreeBody);
        }

        var descriptor = ResolveLoadedMacro(services, invocation, name, expectedKind);
        if (descriptor is null)
            return null;

        var parameters = descriptor.Parameters.Select(parameter => CreateParameter(
                parameter,
                descriptor.Definition as IMacroExecutor,
                nameSyntax))
            .ToImmutableArray();
        var activeParameter = GetActiveParameter(argumentList, parameters, position);
        return new MacroSignatureHelp(
            nameSyntax.ToString(),
            expectedKind,
            parameters,
            activeParameter,
            descriptor.HasTokenBody);
    }

    private static MacroDefinitionDescriptor? ResolveLoadedMacro(
        MacroSignatureServices services,
        SyntaxNode invocation,
        string name,
        MacroKind expectedKind)
    {
        if (expectedKind == MacroKind.AttachedDeclaration &&
            invocation is AttributeSyntax attribute &&
            services.TryResolveAttachedMacro(
                attribute,
                name,
                out var attached,
                out _))
        {
            return attached.Descriptor;
        }

        if (expectedKind == MacroKind.Freestanding &&
            FreestandingMacroInvocation.TryCreate(invocation, out _) &&
            services.TryResolveFreestandingMacro(
                invocation,
                name,
                out var freestanding,
                out _))
        {
            return freestanding.Descriptor;
        }

        return null;
    }

    private static MacroSignatureParameter CreateParameter(MacroParameterBinding binding)
    {
        var parameter = binding.Parameter;
        return new MacroSignatureParameter(
            parameter.Name,
            parameter.Type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            parameter.MacroRole,
            binding.Source,
            binding.InvocationArgumentOrdinal!.Value,
            !parameter.IsOptional,
            parameter.ExplicitDefaultValue);
    }

    private static MacroSignatureParameter CreateParameter(
        MacroParameterDescriptor parameter,
        IMacroExecutor? executor,
        TypeSyntax nameSyntax)
        => new(
            parameter.Name,
            GetConstructedTypeDisplay(parameter.TypeDisplayName, executor, nameSyntax),
            parameter.Role,
            GetSource(parameter.Role),
            parameter.Ordinal,
            parameter.IsRequired,
            parameter.DefaultValue,
            parameter.DefaultValueDisplay);

    private static string GetConstructedTypeDisplay(
        string typeDisplayName,
        IMacroExecutor? executor,
        TypeSyntax nameSyntax)
    {
        if (executor is null ||
            executor.TypeParameters.IsDefaultOrEmpty ||
            !nameSyntax.TryGetMacroTypeArgumentList(out var typeArgumentList) ||
            typeArgumentList.Arguments.Count != executor.TypeParameters.Length)
        {
            return typeDisplayName;
        }

        for (var index = 0; index < executor.TypeParameters.Length; index++)
        {
            var parameterName = executor.TypeParameters[index];
            var argumentDisplay = typeArgumentList.Arguments[index].Type.ToString();
            if (string.Equals(typeDisplayName, parameterName, StringComparison.Ordinal))
                return argumentDisplay;

            typeDisplayName = typeDisplayName.Replace(
                $"<{parameterName}>",
                $"<{argumentDisplay}>",
                StringComparison.Ordinal);
        }

        return typeDisplayName;
    }

    private static MacroParameterSource GetSource(MacroParameterRole role)
        => role switch
        {
            MacroParameterRole.SyntaxInput => MacroParameterSource.SyntaxInput,
            MacroParameterRole.Context => MacroParameterSource.Context,
            MacroParameterRole.TokenBody => MacroParameterSource.TokenBody,
            MacroParameterRole.AttachedTarget => MacroParameterSource.AttachedTarget,
            MacroParameterRole.DeclarationInput => MacroParameterSource.DeclarationInput,
            _ => MacroParameterSource.Value,
        };

    private static int GetActiveParameter(
        ArgumentListSyntax argumentList,
        ImmutableArray<MacroSignatureParameter> parameters,
        int position)
    {
        if (parameters.IsDefaultOrEmpty)
            return 0;

        var argument = argumentList.Arguments
            .FirstOrDefault(candidate =>
                position >= candidate.FullSpan.Start &&
                position <= candidate.FullSpan.End);
        var namedArgument = argument?.NameColon?.Name.Identifier.ValueText;
        if (!string.IsNullOrEmpty(namedArgument))
        {
            for (var index = 0; index < parameters.Length; index++)
            {
                if (string.Equals(parameters[index].Name, namedArgument, StringComparison.Ordinal))
                    return index;
            }
        }

        var commaCount = argumentList.Arguments
            .GetSeparators()
            .Count(separator => separator.Span.Start < position);
        return Math.Clamp(commaCount, 0, parameters.Length - 1);
    }

    private static ArgumentListSyntax? FindArgumentList(SyntaxNode root, int position)
    {
        var clamped = Math.Clamp(position, 0, root.FullSpan.End);
        // Immediately after the closing parenthesis the next token may own the caret.
        return FindArgumentListAt(root, clamped)
            ?? (clamped > 0 ? FindArgumentListAt(root, clamped - 1) : null);
    }

    private static ArgumentListSyntax? FindArgumentListAt(SyntaxNode root, int position)
    {
        SyntaxToken token;
        try
        {
            token = root.FindToken(position);
        }
        catch (ArgumentOutOfRangeException)
        {
            return null;
        }

        for (var node = token.Parent; node is not null; node = node.Parent)
        {
            if (node is ArgumentListSyntax list &&
                position >= list.OpenParenToken.Span.Start && position <= list.CloseParenToken.Span.End)
                return list;
        }

        return null;
    }
}
