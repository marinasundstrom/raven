using System;
using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static class MacroDeclarationValidation
{
    public static void ReportUnsupportedAsyncSyntax(MacroDeclarationSyntax declaration, DiagnosticBag diagnostics)
    {
        foreach (var modifier in declaration.Modifiers)
        {
            if (modifier.Kind == SyntaxKind.AsyncKeyword)
                diagnostics.ReportMacroCannotBeAsync(declaration.Identifier.ValueText, modifier.GetLocation());
        }

        foreach (var node in declaration.DescendantNodes())
        {
            if (node is PrefixOperatorExpressionSyntax { Kind: SyntaxKind.AwaitExpression } expression)
                diagnostics.ReportAwaitNotSupportedInMacro(expression.OperatorToken.GetLocation());
        }
    }

    public static void Validate(MacroDeclarationSyntax declaration, SourceMacroSymbol symbol, DiagnosticBag diagnostics)
    {
        var parameters = symbol.Parameters;
        var syntax = declaration.ParameterList.Parameters;
        var firstStream = -1;
        var secondStream = -1;
        var targetCount = 0;
        var secondTarget = -1;
        var hasContext = false;
        var hasTreeContext = false;

        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            switch (parameter.MacroRole)
            {
                case MacroParameterRole.TokenBody:
                    if (firstStream < 0)
                        firstStream = i;
                    else if (secondStream < 0)
                        secondStream = i;
                    if (syntax[i].DefaultValue is { } value)
                        diagnostics.ReportMacroTokenStreamParameterCannotHaveDefault(parameter.Name, value.GetLocation());
                    break;
                case MacroParameterRole.AttachedTarget:
                    targetCount++;
                    if (targetCount == 2)
                        secondTarget = i;
                    break;
                case MacroParameterRole.Context:
                    hasContext = true;
                    if (MacroParameterRoleFacts.GetContextKind(parameter.Type) == MacroContextKind.TokenTree)
                        hasTreeContext = true;
                    break;
            }
        }

        // Preserve diagnostic order without materializing filtered parameter lists.
        var attached = targetCount > 0;
        if (attached)
        {
            for (var i = 0; i < parameters.Length; i++)
            {
                if (parameters[i].MacroRole == MacroParameterRole.AttachedTarget && syntax[i].DefaultValue is { } value)
                    diagnostics.ReportMacroTargetParameterCannotHaveDefault(parameters[i].Name, value.GetLocation());
            }
        }

        var name = declaration.Identifier.ValueText;
        if (secondTarget >= 0)
            diagnostics.ReportMultipleMacroTargetParameters(name, syntax[secondTarget].OnKeyword.GetLocation());
        if (attached && firstStream >= 0)
            diagnostics.ReportMacroTokenStreamCannotBeAttached(name, ParameterLocation(syntax[firstStream]));
        if (secondStream >= 0)
            diagnostics.ReportMultipleMacroTokenStreamParameters(name, ParameterLocation(syntax[secondStream]));

        for (var i = 0; i < parameters.Length; i++)
        {
            if (parameters[i].MacroRole == MacroParameterRole.SyntaxInput && syntax[i].DefaultValue is { } value)
                diagnostics.ReportExpressionSyntaxMacroParameterCannotHaveDefault(parameters[i].Name, value.GetLocation());
        }

        var hasTreeInput = firstStream >= 0 || hasTreeContext;
        if (hasContext)
        {
            for (var i = 0; i < parameters.Length; i++)
            {
                var parameter = parameters[i];
                if (parameter.MacroRole != MacroParameterRole.Context)
                    continue;

                var mismatch = MacroParameterRoleFacts.GetContextKind(parameter.Type) switch
                {
                    MacroContextKind.Attached when !attached => "attached",
                    MacroContextKind.TokenTree when attached => "token-tree macro",
                    MacroContextKind.Freestanding when attached || hasTreeInput => "argument-style macro",
                    _ => null
                };
                if (mismatch is not null)
                    diagnostics.ReportMacroContextParameterKindMismatch(parameter.Name, parameter.Type.Name,
                        mismatch, ParameterLocation(syntax[i]));
            }
        }

        ValidateContributions(declaration, symbol.MacroKind, firstStream >= 0 || hasContext, diagnostics);
        ValidateCapabilities(declaration, hasTreeInput, diagnostics);
    }

    private static Location ParameterLocation(ParameterSyntax syntax) =>
        syntax.TypeAnnotation?.Type.GetLocation() ?? syntax.GetLocation();

    private static void ValidateContributions(MacroDeclarationSyntax declaration, MacroKind kind,
        bool allowsFragments, DiagnosticBag diagnostics)
    {
        foreach (var node in declaration.DescendantNodes())
        {
            SyntaxToken keyword;
            switch (node)
            {
                case MacroExpansionStatementSyntax statement:
                    keyword = statement.Keyword;
                    break;
                case MacroExpansionExpressionSyntax expression:
                    keyword = expression.Keyword;
                    break;
                default:
                    continue;
            }

            var instruction = keyword.ValueText;
            var valid = kind switch
            {
                MacroKind.Freestanding => instruction == "expand" || (instruction is "fragment" or "token") && allowsFragments,
                MacroKind.AttachedDeclaration => instruction is "expand" or "replace" or "introduce",
                _ => false
            };
            if (!valid)
                diagnostics.ReportInvalidMacroContribution(instruction,
                    kind == MacroKind.Freestanding ? "freestanding" : "attached", keyword.GetLocation());
        }
    }

    private static void ValidateCapabilities(MacroDeclarationSyntax declaration, bool hasTreeInput, DiagnosticBag diagnostics)
    {
        var clauses = declaration.CapabilityClauses;
        if (clauses.Count == 0)
            return;

        var seen = new HashSet<string>(StringComparer.Ordinal);
        foreach (var clause in clauses)
        {
            var keyword = clause.CapabilityKeyword;
            var capability = keyword.ValueText;
            if (!seen.Add(capability))
                diagnostics.ReportDuplicateMacroCapability(capability, keyword.GetLocation());
            if (!hasTreeInput)
                diagnostics.ReportMacroCapabilityRequiresTokenTree(capability, keyword.GetLocation());
        }
    }
}
