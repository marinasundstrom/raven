using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct IteratorCancellationAnalysis(ParameterSymbol? FirstToken, ParameterSymbol? Marked, ParameterSymbol? Duplicate)
{
    internal ParameterSymbol? Missing => Marked is null ? FirstToken : null;
}

internal static class AsyncIteratorCancellationUtilities
{
    private const string CancellationTokenMetadataName = "CancellationToken";
    private const string EnumeratorCancellationAttributeMetadataName = "EnumeratorCancellationAttribute";
    private const string CancellationTokenNamespace = "System.Threading";
    private const string RuntimeCompilerServicesNamespace = "System.Runtime.CompilerServices";
    private const string AsyncEnumerableMetadataName = "IAsyncEnumerable`1";
    private const string CollectionsGenericNamespace = "System.Collections.Generic";

    internal static IteratorCancellationAnalysis Analyze(
        AttributeValidationServices compilation, MethodSymbol method, IteratorMethodKind iteratorKind)
    {
        if (iteratorKind != IteratorMethodKind.AsyncEnumerable || !method.IsAsync)
            return default;

        var parameters = method.Parameters;
        if (parameters.IsDefaultOrEmpty || GetCancellationTokenType(compilation) is not { } tokenType)
            return default;

        ParameterSymbol? first = null;
        ParameterSymbol? marked = null;
        foreach (var parameter in parameters)
        {
            if (!SymbolEqualityComparer.Default.Equals(parameter.Type, tokenType))
                continue;

            first ??= parameter;
            if (!HasEnumeratorCancellationAttribute(parameter))
                continue;

            if (marked is not null)
                return new(first, marked, parameter);

            marked = parameter;
        }

        return new(first, marked, null);
    }

    public static ParameterSymbol? GetEffectiveEnumeratorCancellationParameter(
        AttributeValidationServices compilation, MethodSymbol method, IteratorMethodKind iteratorKind)
    {
        var analysis = Analyze(compilation, method, iteratorKind);
        return analysis.Duplicate is null ? analysis.Marked : null;
    }

    internal static void ReportDiagnostics(
        AttributeValidationServices compilation, MethodSymbol method, IteratorMethodKind iteratorKind, DiagnosticBag diagnostics)
    {
        var analysis = Analyze(compilation, method, iteratorKind);
        var parameter = analysis.Duplicate ?? analysis.Missing;
        if (parameter is null)
            return;

        var memberName = method.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var location = parameter.Locations.FirstOrDefault() ?? method.Locations.FirstOrDefault() ?? Location.None;
        if (analysis.Duplicate is not null)
            diagnostics.ReportMultipleEnumeratorCancellationParameters(memberName, location);
        else
            diagnostics.ReportEnumeratorCancellationAttributeMissing(memberName, parameter.Name, location);
    }

    public static bool IsAsyncEnumerable(AttributeValidationServices compilation, TypeSymbol type)
    {
        if (type is not NamedTypeSymbol named)
            return false;

        var definition = named.ConstructedFrom as NamedTypeSymbol ?? named;
        return definition.MetadataName == AsyncEnumerableMetadataName &&
               NamespaceEquals(definition.ContainingNamespace, CollectionsGenericNamespace);
    }

    internal static NamedTypeSymbol? GetCancellationTokenType(AttributeValidationServices compilation) =>
        compilation.GetTypeByMetadataName($"{CancellationTokenNamespace}.{CancellationTokenMetadataName}");

    public static bool HasEnumeratorCancellationAttribute(ParameterSymbol parameter)
    {
        foreach (var attribute in parameter.GetAttributes())
        {
            if (attribute.AttributeClass is { MetadataName: EnumeratorCancellationAttributeMetadataName } attributeClass &&
                NamespaceEquals(attributeClass.ContainingNamespace, RuntimeCompilerServicesNamespace))
                return true;
        }

        foreach (var reference in parameter.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is not ParameterSyntax syntax)
                continue;

            foreach (var list in syntax.AttributeLists)
            {
                foreach (var attribute in list.Attributes)
                {
                    if (MatchesEnumeratorCancellationAttributeName(attribute.Name))
                        return true;
                }
            }
        }

        return false;
    }

    private static bool NamespaceEquals(NamespaceSymbol? namespaceSymbol, string qualifiedMetadataName)
    {
        if (namespaceSymbol is null)
            return false;

        NamespaceSymbol? current = namespaceSymbol;
        var builder = ImmutableArray.CreateBuilder<string>();
        while (current is not null && !current.IsGlobalNamespace)
        {
            builder.Insert(0, current.MetadataName);
            current = current.ContainingNamespace;
        }

        return string.Join(".", builder) == qualifiedMetadataName;
    }

    private static bool MatchesEnumeratorCancellationAttributeName(TypeSyntax attributeName)
    {
        var text = attributeName.ToString();
        return text == "EnumeratorCancellation" ||
               text == "EnumeratorCancellationAttribute" ||
               text.EndsWith(".EnumeratorCancellation", System.StringComparison.Ordinal) ||
               text.EndsWith(".EnumeratorCancellationAttribute", System.StringComparison.Ordinal);
    }
}
