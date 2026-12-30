using System;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static class MacroSemanticValidator
{
    private static readonly DiagnosticDescriptor s_unknownMacro = DiagnosticDescriptor.Create(
        "RAVM010",
        "Unknown macro",
        "",
        "",
        "Macro '{0}' could not be resolved. Add a matching Raven macro reference.",
        "compiler",
        DiagnosticSeverity.Error,
        true);

    private static readonly DiagnosticDescriptor s_macroTargetNotSupported = DiagnosticDescriptor.Create(
        "RAVM011",
        "Invalid macro target",
        "",
        "",
        "Macro '{0}' is not valid on {1}.",
        "compiler",
        DiagnosticSeverity.Error,
        true);

    private static readonly DiagnosticDescriptor s_macroArgumentsNotSupported = DiagnosticDescriptor.Create(
        "RAVM012",
        "Macro arguments not supported",
        "",
        "",
        "Macro '{0}' does not accept arguments.",
        "compiler",
        DiagnosticSeverity.Error,
        true);

    private static readonly DiagnosticDescriptor s_macroInvocationFormNotSupported = DiagnosticDescriptor.Create(
        "RAVM013",
        "Macro invocation form not supported",
        "",
        "",
        "Macro '{0}' {1}.",
        "compiler",
        DiagnosticSeverity.Error,
        true);

    private static readonly DiagnosticDescriptor s_ambiguousMacro = DiagnosticDescriptor.Create(
        "RAVM014",
        "Ambiguous macro",
        "",
        "",
        "Macro name '{0}' is ambiguous between multiple macros in scope. Qualify the macro name to select one.",
        "compiler",
        DiagnosticSeverity.Error,
        true);

    public static void ValidateAttribute(
        MacroResolutionServices services,
        AttributeSyntax attribute,
        SyntaxNode targetDeclaration,
        DiagnosticBag diagnostics)
    {
        _ = TryResolveAttachedMacro(services, attribute, targetDeclaration, diagnostics, out _);
    }

    public static bool TryResolveAttachedMacro(
        MacroResolutionServices services,
        DeclarationAttachmentSyntax attribute,
        SyntaxNode targetDeclaration,
        DiagnosticBag? diagnostics,
        out LoadedAttachedMacro loaded)
    {
        if (attribute is null)
            throw new ArgumentNullException(nameof(attribute));

        if (targetDeclaration is null)
            throw new ArgumentNullException(nameof(targetDeclaration));

        if (!attribute.TryGetMacroName(out var macroName))
        {
            loaded = default;
            return false;
        }

        if (!services.TryResolveAttachedMacro(
                attribute,
                macroName,
                out loaded,
                out var isAmbiguous))
        {
            if (services.TryResolveLocalMacro(
                    attribute,
                    macroName,
                    attribute.Name.GetMacroArity(),
                    out var localKind,
                    out var localIsAmbiguous) &&
                localKind == MacroKind.AttachedDeclaration)
            {
                return false;
            }

            diagnostics?.Report(Diagnostic.Create(
                isAmbiguous || localIsAmbiguous ? s_ambiguousMacro : s_unknownMacro,
                attribute.Name.GetLocation(),
                macroName));
            return false;
        }

        var actualTarget = GetTarget(targetDeclaration);
        if (actualTarget == MacroTarget.None ||
            (loaded.Descriptor.AttachmentTargets & actualTarget) == 0)
        {
            diagnostics?.Report(Diagnostic.Create(
                s_macroTargetNotSupported,
                attribute.Name.GetLocation(),
                macroName,
                DescribeTarget(targetDeclaration)));
            return false;
        }

        if (attribute is MacroClauseSyntax)
        {
            var reason = targetDeclaration is not MethodDeclarationSyntax { Body: not null }
                ? "requires a block-bodied method for a clause attachment"
                : !loaded.Descriptor.CarrierKinds.HasFlag(MacroCarrierKinds.ExpressionHeader)
                    ? "does not accept an expression-header clause"
                    : loaded.Descriptor.BodyRequirement == MacroBodyRequirement.Required
                        ? "requires a token body, which a method clause cannot supply"
                        : null;
            if (reason is not null)
            {
                diagnostics?.Report(Diagnostic.Create(s_macroInvocationFormNotSupported,
                    attribute.Name.GetLocation(), macroName, reason));
                return false;
            }
        }

        if (attribute is AttributeSyntax { ArgumentList: { Arguments.Count: > 0 } arguments } && !loaded.Descriptor.AcceptsArguments)
        {
            diagnostics?.Report(Diagnostic.Create(
                s_macroArgumentsNotSupported,
                arguments.GetLocation(),
                macroName));
            return false;
        }

        return true;
    }

    public static bool TryResolveFreestandingMacro(
        MacroResolutionServices services,
        FreestandingMacroExpressionSyntax expression,
        DiagnosticBag? diagnostics,
        out LoadedFreestandingMacro loaded)
        => TryResolveFreestandingMacro(
            services,
            FreestandingMacroInvocation.Create(expression),
            diagnostics,
            out loaded);

    public static bool TryResolveFreestandingMacro(
        MacroResolutionServices services,
        FreestandingMacroMemberDeclarationSyntax member,
        DiagnosticBag? diagnostics,
        out LoadedFreestandingMacro loaded)
        => TryResolveFreestandingMacro(
            services,
            FreestandingMacroInvocation.Create(member),
            diagnostics,
            out loaded);

    public static bool TryResolveFreestandingMacro(
        MacroResolutionServices services,
        FreestandingMacroDeclarationSyntax declaration,
        DiagnosticBag? diagnostics,
        out LoadedFreestandingMacro loaded)
        => TryResolveFreestandingMacro(
            services,
            FreestandingMacroInvocation.Create(declaration),
            diagnostics,
            out loaded);

    internal static bool TryResolveFreestandingMacro(
        MacroResolutionServices services,
        FreestandingMacroInvocation invocation,
        DiagnosticBag? diagnostics,
        out LoadedFreestandingMacro loaded)
    {
        if (!invocation.TryGetMacroName(out var macroName))
        {
            loaded = default;
            return false;
        }

        if (!services.TryResolveFreestandingMacro(
                invocation.Syntax,
                macroName,
                out loaded,
                out var isAmbiguous))
        {
            if (services.TryResolveLocalMacro(
                    invocation.Syntax,
                    macroName,
                    invocation.Name.GetMacroArity(),
                    out var localKind,
                    out var localIsAmbiguous) &&
                localKind == MacroKind.Freestanding)
            {
                return false;
            }

            diagnostics?.Report(Diagnostic.Create(
                isAmbiguous || localIsAmbiguous ? s_ambiguousMacro : s_unknownMacro,
                invocation.Name.GetLocation(),
                macroName));
            return false;
        }

        var isDeclarationInvocation = invocation.Syntax is FreestandingMacroDeclarationSyntax;
        var carrierKind = GetCarrierKind(invocation.Carrier);
        if (!loaded.Descriptor.CarrierKinds.HasFlag(carrierKind))
        {
            diagnostics?.Report(Diagnostic.Create(
                s_macroInvocationFormNotSupported,
                invocation.Carrier.GetLocation(),
                macroName,
                $"does not accept the {DescribeCarrier(carrierKind)} carrier"));
            return false;
        }

        if (isDeclarationInvocation != loaded.Descriptor.HasDeclarationInput)
        {
            diagnostics?.Report(Diagnostic.Create(
                s_macroInvocationFormNotSupported,
                invocation.Name.GetLocation(),
                macroName,
                isDeclarationInvocation
                    ? "does not accept declaration-shaped input"
                    : "requires declaration-shaped input"));
            return false;
        }

        if (invocation.TokenTree is { } tokenTree)
        {
            if (loaded.Descriptor.BodyRequirement == MacroBodyRequirement.None)
            {
                diagnostics?.Report(Diagnostic.Create(
                    s_macroInvocationFormNotSupported,
                    tokenTree.GetLocation(),
                    macroName,
                    "does not accept a token-tree body"));
                return false;
            }

            if (HasArguments(invocation) && !loaded.Descriptor.AcceptsArguments)
            {
                diagnostics?.Report(Diagnostic.Create(
                    s_macroArgumentsNotSupported,
                    GetArgumentsLocation(invocation),
                    macroName));
                return false;
            }

            return true;
        }

        if (loaded.Descriptor.BodyRequirement == MacroBodyRequirement.Required)
        {
            diagnostics?.Report(Diagnostic.Create(
                s_macroInvocationFormNotSupported,
                invocation.Name.GetLocation(),
                macroName,
                "requires a token-tree body"));
            return false;
        }

        if (HasArguments(invocation) && !loaded.Descriptor.AcceptsArguments)
        {
            diagnostics?.Report(Diagnostic.Create(
                s_macroArgumentsNotSupported,
                GetArgumentsLocation(invocation),
                macroName));
            return false;
        }

        return true;
    }

    private static Location GetArgumentsLocation(FreestandingMacroInvocation invocation)
        => invocation.ArgumentList?.GetLocation() ?? invocation.ExpressionArgument?.GetLocation() ?? invocation.Syntax.GetLocation();

    private static bool HasArguments(FreestandingMacroInvocation invocation)
        => invocation.ExpressionArgument is not null ||
            invocation.ArgumentList is { Arguments.Count: > 0 };

    private static MacroCarrierKinds GetCarrierKind(MacroCarrierSyntax carrier)
        => carrier switch
        {
            ParenthesizedMacroCarrierSyntax => MacroCarrierKinds.Parenthesized,
            ExpressionHeaderMacroCarrierSyntax => MacroCarrierKinds.ExpressionHeader,
            TokenTreeMacroCarrierSyntax => MacroCarrierKinds.TokenTree,
            DeclarationMacroCarrierSyntax => MacroCarrierKinds.Declaration,
            _ => MacroCarrierKinds.Default,
        };

    private static string DescribeCarrier(MacroCarrierKinds carrierKind)
        => carrierKind switch
        {
            MacroCarrierKinds.Parenthesized => "parenthesized",
            MacroCarrierKinds.ExpressionHeader => "expression-header",
            MacroCarrierKinds.TokenTree => "token-tree",
            MacroCarrierKinds.Declaration => "declaration-shaped",
            _ => "unknown",
        };

    private static MacroTarget GetTarget(SyntaxNode targetDeclaration)
        => targetDeclaration switch
        {
            CaseDeclarationSyntax => MacroTarget.Type,
            BaseTypeDeclarationSyntax => MacroTarget.Type,
            MethodDeclarationSyntax or FunctionStatementSyntax => MacroTarget.Method,
            PropertyDeclarationSyntax or IndexerDeclarationSyntax => MacroTarget.Property,
            FieldDeclarationSyntax or ConstDeclarationSyntax => MacroTarget.Field,
            EventDeclarationSyntax => MacroTarget.Event,
            ParameterSyntax => MacroTarget.Parameter,
            AccessorDeclarationSyntax => MacroTarget.Accessor,
            ConstructorDeclarationSyntax or ParameterlessConstructorDeclarationSyntax => MacroTarget.Constructor,
            _ => MacroTarget.None
        };

    private static string DescribeTarget(SyntaxNode targetDeclaration)
        => targetDeclaration switch
        {
            CaseDeclarationSyntax => "union case declarations",
            BaseTypeDeclarationSyntax => "type declarations",
            MethodDeclarationSyntax or FunctionStatementSyntax => "methods",
            PropertyDeclarationSyntax or IndexerDeclarationSyntax => "properties",
            FieldDeclarationSyntax or ConstDeclarationSyntax => "fields",
            EventDeclarationSyntax => "events",
            ParameterSyntax => "parameters",
            AccessorDeclarationSyntax => "accessors",
            ConstructorDeclarationSyntax or ParameterlessConstructorDeclarationSyntax => "constructors",
            _ => "this declaration"
        };
}
