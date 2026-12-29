using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private SourceMethodSymbol? MergePartialMethodDeclaration(MethodDeclarationSyntax declaration, SourceMethodSymbol method,
        (TypeSymbol type, RefKind refKind)[] parameters, bool hasBody)
    {
        if (hasBody)
            method.MarkAsPartialImplementation();
        else
            method.MarkAsPartialDefinition();

        // Completing a preliminary implementation may have replaced its parameters.
        if (method.HasPartialDefinition && method.HasPartialImplementation)
        {
            LinkPartialParameters(method);
            return method;
        }

        foreach (var member in _containingType.GetMembers(method.Name))
        {
            if (member is not SourceMethodSymbol candidate || ReferenceEquals(candidate, method) ||
                !candidate.IsPartialMember || candidate.TypeParameters.Length != method.TypeParameters.Length ||
                (hasBody ? candidate.HasPartialImplementation :
                    candidate.HasPartialDefinition && !OwnsMethodDeclaration(candidate, declaration)))
                continue;

            MethodSymbol signature = method.TypeParameters.Length == 0 ? candidate : new ConstructedMethodSymbol(candidate, method.TypeArguments);
            if (!SignaturesMatch(signature, parameters) ||
                !TypesMatchForExplicitImplementation(signature.ReturnType, method.ReturnType))
                continue;

            RefSafetyContractAnalyzer.ReportMismatchedPartialParameters(
                candidate.Parameters.Select(static parameter => parameter.ScopedKind).ToImmutableArray(),
                method, declaration.ParameterList.Parameters, _diagnostics);

            // Keep the implementation and its own parameter symbols for binding the body.
            var implementation = hasBody ? method : candidate;
            var definition = hasBody ? candidate : method;
            if (_containingType is SourceNamedTypeSymbol owner)
                owner.RemoveMember(definition);

            foreach (var reference in definition.DeclaringSyntaxReferences)
            {
                if (reference.GetSyntax() is not MethodDeclarationSyntax part)
                    continue;

                if (!OwnsMethodDeclaration(implementation, part))
                    implementation.AddDeclaration(part.GetLocation(), reference);
                RequiredSemanticModel.RegisterMethodSymbol(part, implementation);
            }

            implementation.MarkAsPartialDefinition();
            LinkPartialParameters(implementation);
            return implementation;
        }

        return null;
    }

    private static void LinkPartialParameters(SourceMethodSymbol implementation)
    {
        foreach (var reference in implementation.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is not MethodDeclarationSyntax { Body: null, ExpressionBody: null } definition)
                continue;

            var parameters = implementation.Parameters;
            var syntax = definition.ParameterList.Parameters;
            for (var i = 0; i < parameters.Length && i < syntax.Count; i++)
            {
                if (parameters[i] is SourceParameterSymbol parameter && !SymbolDeclarationUtilities.HasDeclaringSpan(parameter, syntax[i]))
                    parameter.AddDeclaration(syntax[i].Identifier.GetLocation(), syntax[i].GetReference());
            }
        }
    }
}
