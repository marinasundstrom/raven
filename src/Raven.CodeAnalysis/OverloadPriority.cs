using System;
using System.Linq;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class OverloadPriority
{
    internal static int Get(MethodSymbol declaredMethod)
    {
        var method = GetLeastDerivedPriorityMethod(declaredMethod);

        if (TryGetSourceDeclaredOverloadResolutionPriority(method, out var sourcePriority))
            return sourcePriority;

        foreach (var attribute in method.GetAttributes())
        {
            var attributeClass = attribute.AttributeClass;
            if (attributeClass is null)
                continue;

            var attributeNamespace = attributeClass.ContainingNamespace?.ToDisplayString();
            var attributeName = attributeClass.Name;

            if (!(string.Equals(attributeNamespace, "System.Runtime.CompilerServices", StringComparison.Ordinal) ||
                  string.Equals(attributeNamespace, "CompilerServices", StringComparison.Ordinal) ||
                  (attributeNamespace?.EndsWith(".CompilerServices", StringComparison.Ordinal) ?? false)) ||
                !string.Equals(attributeName, "OverloadResolutionPriorityAttribute", StringComparison.Ordinal))
            {
                continue;
            }

            if (attribute.ConstructorArguments.Length == 1 &&
                attribute.ConstructorArguments[0].Value is int priority)
            {
                return priority;
            }
        }

        if (method is IMethodOverloadPriority priorityProvider &&
            priorityProvider.TryGetOverloadResolutionPriority(out var metadataPriority))
        {
            return metadataPriority;
        }

        if (!ReferenceEquals(method.OriginalDefinition, method) &&
            method.OriginalDefinition is IMethodOverloadPriority definitionProvider &&
            definitionProvider.TryGetOverloadResolutionPriority(out var definitionPriority))
        {
            return definitionPriority;
        }

        return 0;
    }

    private static bool TryGetSourceDeclaredOverloadResolutionPriority(MethodSymbol method, out int priority)
    {
        priority = 0;

        var syntax = method.DeclaringSyntaxReferences.FirstOrDefault()?.GetSyntax();
        if (syntax is null)
            return false;

        var attributes = syntax switch
        {
            MethodDeclarationSyntax methodDeclaration => methodDeclaration.AttributeLists.SelectMany(static list => list.Attributes),
            OperatorDeclarationSyntax operatorDeclaration => operatorDeclaration.AttributeLists.SelectMany(static list => list.Attributes),
            ConversionOperatorDeclarationSyntax conversionDeclaration => conversionDeclaration.AttributeLists.SelectMany(static list => list.Attributes),
            _ => Enumerable.Empty<AttributeSyntax>()
        };

        foreach (var attribute in attributes)
        {
            var name = attribute.Name.ToString();
            var simpleName = name.Split('.').LastOrDefault() ?? name;

            if (!string.Equals(simpleName, "OverloadResolutionPriority", StringComparison.Ordinal) &&
                !string.Equals(simpleName, "OverloadResolutionPriorityAttribute", StringComparison.Ordinal))
            {
                continue;
            }

            if (attribute.ArgumentList?.Arguments.Count != 1)
                return false;

            var argumentText = attribute.ArgumentList.Arguments[0].Expression.ToString();
            return int.TryParse(argumentText, out priority);
        }

        return false;
    }

    private static MethodSymbol GetLeastDerivedPriorityMethod(MethodSymbol declaredMethod)
    {
        var method = declaredMethod.OriginalDefinition ?? declaredMethod;

        while (true)
        {
            switch (method)
            {
                case SourceMethodSymbol { OverriddenMethod: { } overriddenMethod }:
                    method = overriddenMethod.OriginalDefinition ?? overriddenMethod;
                    continue;

                default:
                    return method;
            }
        }
    }

}
