using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private void CheckForDuplicateSignature(string searchName, string displayName,
        (TypeSymbol type, RefKind refKind)[] parameters, Location location, SyntaxNode currentDeclaration,
        ImmutableArray<TypeSymbol> typeArguments = default, TypeSymbol? conversionReturnType = null)
    {
        var arity = typeArguments.IsDefaultOrEmpty ? 0 : typeArguments.Length;
        var partial = currentDeclaration is MethodDeclarationSyntax declaration &&
            declaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.PartialKeyword) ? declaration : null;

        foreach (var member in _containingType.GetMembers(searchName))
        {
            if (member is not MethodSymbol method || method.Arity != arity ||
                method is SourceMethodSymbol { IsSignatureSkeleton: true } ||
                method.Parameters.Length != parameters.Length || IsSameEffectiveDeclaration(method, currentDeclaration))
                continue;

            if (partial is not null && IsPartialMethodCounterpart(method, partial))
                continue;

            // Compare both signatures in the current method’s type parameter context.
            var signature = arity == 0 ? method : new ConstructedMethodSymbol(method, typeArguments);
            if (SignaturesMatch(signature, parameters) &&
                (conversionReturnType is null || SymbolEqualityComparer.Default.Equals(signature.ReturnType, conversionReturnType)))
            {
                if (currentDeclaration is MethodDeclarationSyntax current && IsLaterMethod(method, current))
                    continue;

                _diagnostics.ReportTypeAlreadyDefinesMember(_containingType.Name, displayName, location);
                return;
            }
        }
    }

    private bool IsLaterMethod(MethodSymbol method, MethodDeclarationSyntax current)
    {
        // Binding order can differ from declaration order after a semantic query.
        var references = method.DeclaringSyntaxReferences;
        if (references.Length != 1 || references[0].GetSyntax() is not MethodDeclarationSyntax other)
            return false;

        if (other.SyntaxTree == current.SyntaxTree)
            return other.Span.Start > current.Span.Start;

        foreach (var tree in Compilation.SyntaxTrees)
        {
            if (tree == other.SyntaxTree)
                return false;
            if (tree == current.SyntaxTree)
                return true;
        }

        return false;
    }

    private static bool IsPartialMethodCounterpart(MethodSymbol method, MethodDeclarationSyntax currentMethod)
    {
        var currentHasBody = currentMethod.Body is not null || currentMethod.ExpressionBody is not null;

        foreach (var reference in method.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is not MethodDeclarationSyntax candidate)
                continue;

            if (!candidate.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.PartialKeyword))
                continue;

            var candidateHasBody = candidate.Body is not null || candidate.ExpressionBody is not null;
            if (candidateHasBody != currentHasBody)
                return true;
        }

        return false;
    }
}
