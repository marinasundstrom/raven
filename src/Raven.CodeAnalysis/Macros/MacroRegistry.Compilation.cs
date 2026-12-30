using System;
using System.Collections.Generic;
using System.Diagnostics.CodeAnalysis;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal sealed partial class MacroRegistry
{
    public bool TryResolveAttachedMacro(Compilation compilation, SyntaxNode context, string macroName,
        out LoadedAttachedMacro macro, out bool isAmbiguous)
        => TryResolveAttachedMacro(compilation.SyntaxTrees, context, macroName, out macro, out isAmbiguous);

    public bool TryResolveFreestandingMacro(Compilation compilation, SyntaxNode context, string macroName,
        out LoadedFreestandingMacro macro, out bool isAmbiguous)
        => TryResolveFreestandingMacro(compilation.SyntaxTrees, context, macroName, out macro, out isAmbiguous);

    public IEnumerable<(string Name, MacroDefinitionDescriptor Descriptor)> GetVisibleMacros(
        Compilation compilation, SyntaxNode context, MacroKind kind)
        => GetVisibleMacros(compilation.SyntaxTrees, context, kind);

    internal static bool IsNamespaceInScope(Compilation compilation, SyntaxNode context, string macroNamespace)
        => IsNamespaceInScope(compilation.SyntaxTrees, context, macroNamespace);

    public bool TryResolveMacroSymbol(
        Compilation compilation,
        SyntaxNode context,
        string macroName,
        [NotNullWhen(true)] out MacroSymbol? symbol,
        out bool isAmbiguous)
    {
        var hasAttached = TryResolveAttachedMacro(
            compilation,
            context,
            macroName,
            out var attached,
            out var attachedAmbiguous);
        var hasFreestanding = TryResolveFreestandingMacro(
            compilation,
            context,
            macroName,
            out var freestanding,
            out var freestandingAmbiguous);

        isAmbiguous = attachedAmbiguous || freestandingAmbiguous || (hasAttached && hasFreestanding);
        if (isAmbiguous || (!hasAttached && !hasFreestanding))
        {
            symbol = null;
            return false;
        }

        var canonicalName = hasAttached
            ? attached.CanonicalName
            : freestanding.CanonicalName;
        var aliases = hasAttached
            ? attached.Aliases
            : freestanding.Aliases;
        var descriptor = hasAttached
            ? attached.Descriptor
            : freestanding.Descriptor;
        var declaredName = GetSimpleName(canonicalName);
        var resolvedName = IsQualifiedName(macroName) ||
            (hasAttached && !aliases.Contains(macroName, StringComparer.Ordinal) &&
             MacroNaming.MatchesDeclaredName(declaredName, macroName, allowSuffix: true))
                ? declaredName
                : macroName;
        var macroNamespace = GetNamespace(canonicalName);
        var containingNamespace = string.IsNullOrEmpty(macroNamespace)
            ? compilation.GetSourceGlobalNamespace()
            : compilation.GetOrCreateNamespaceSymbol(macroNamespace)
                ?? compilation.GetSourceGlobalNamespace();
        var implementationTypeName = descriptor.Definition.GetType().FullName;
        var implementationType = string.IsNullOrWhiteSpace(implementationTypeName)
            ? null
            : compilation.GetTypeByMetadataName(implementationTypeName);
        var expressionResultType = descriptor.ExpressionResultType is { } runtimeResultType
            ? MacroExpressionTypeFacts.ResolveConstraint(compilation, runtimeResultType)
            : null;

        symbol = new SynthesizedMacroSymbol(
            resolvedName,
            canonicalName,
            aliases,
            descriptor,
            containingNamespace,
            implementationType,
            expressionResultType);
        return true;
    }
}
