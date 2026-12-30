using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ClosureFrameEmission
{
    internal static ImmutableArray<TypeParameterSymbol> LexicalParameters(TypeGenerator host, MethodSymbol owner)
    {
        var declaration = owner.DeclaringSyntaxReferences.FirstOrDefault()?.GetSyntax();
        if (declaration is not (FunctionStatementSyntax or FunctionExpressionSyntax))
            return [];

        var model = host.Compilation.GetSemanticModel(declaration.SyntaxTree);
        // Syntax walks outward, but frame parameters start with the outermost method.
        Stack<ImmutableArray<TypeParameterSymbol>>? scopes = null;
        var count = 0;
        for (var node = declaration.Parent; node is not null; node = node.Parent)
        {
            if (node is not (MethodDeclarationSyntax or FunctionStatementSyntax) ||
                model.GetDeclaredSymbol(node) is not MethodSymbol method)
                continue;

            var parameters = method.TypeParameters;
            if (parameters.IsDefaultOrEmpty)
                continue;

            (scopes ??= new()).Push(parameters);
            count += parameters.Length;
        }

        if (scopes is null)
            return [];
        if (scopes.Count == 1)
            return scopes.Peek();

        var result = ImmutableArray.CreateBuilder<TypeParameterSymbol>(count);
        foreach (var parameters in scopes)
            result.AddRange(parameters);
        return result.MoveToImmutable();
    }

    internal static LambdaClosure Create(TypeGenerator host, MethodSymbol owner, ImmutableArray<Symbol> capturedVariables, bool useOwnerFrame)
    {
        if (host.TypeBuilder is null)
            throw new InvalidOperationException("Type builder must be defined before creating a lambda closure.");

        var closureSymbol = useOwnerFrame ? owner switch
        {
            SourceLambdaSymbol { ClosureFrameType: { } lambdaClosureFrame } => lambdaClosureFrame,
            SourceMethodSymbol { ClosureFrameType: { } methodClosureFrame } => methodClosureFrame,
            _ => null
        } : null;

        if (closureSymbol is null)
        {
            var closureName = $"<>c__DisplayClass{host.NextClosureOrdinal()}";
            var baseType = host.Compilation.GetSpecialType(SpecialType.System_Object);
            closureSymbol = new SourceNamedTypeSymbol(
                closureName,
                baseType,
                TypeKind.Class,
                owner.ContainingSymbol ?? throw new InvalidOperationException("Closure frame owner must have a containing symbol."),
                containingType: host.TypeSymbol as NamedTypeSymbol,
                containingNamespace: host.TypeSymbol.ContainingNamespace,
                locations: owner.Locations.ToArray(),
                declaringSyntaxReferences: owner.DeclaringSyntaxReferences.ToArray(),
                isSealed: true,
                declaredAccessibility: Accessibility.Private);
        }

        var aliasTypeParameters = LexicalParameters(host, owner).AddRange(owner.TypeParameters);
        if (!aliasTypeParameters.IsDefaultOrEmpty &&
            closureSymbol.TypeParameters.Length != aliasTypeParameters.Length)
            closureSymbol.SetTypeParameters(ClosureFrameSymbolFactory.CloneClosureTypeParameters(aliasTypeParameters, closureSymbol));

        var closureGenerator = host.CodeGen.GetOrCreateTypeGenerator(closureSymbol);
        if (closureGenerator.TypeBuilder is null)
            closureGenerator.DefineTypeBuilder();

        var closureBuilder = closureGenerator.TypeBuilder
            ?? throw new InvalidOperationException("Failed to define closure type builder.");

        var ctor = closureBuilder.DefineDefaultConstructor(MethodAttributes.Public);

        var closure = new LambdaClosure(closureSymbol, host, closureBuilder, ctor, aliasTypeParameters);
        closure.EnsureFields(capturedVariables);
        return closure;
    }
}
