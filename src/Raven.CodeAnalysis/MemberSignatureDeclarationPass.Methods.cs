using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static partial class MemberSignatureDeclarationPass
{
    public static void DeclareMethodSignature(SemanticModel semanticModel, MethodDeclarationSyntax methodDeclaration)
    {
        var compilation = semanticModel.Compilation;
        // Explicit implementations need the full binder's resolved interface metadata name.
        if (methodDeclaration.ExplicitInterfaceSpecifier is not null ||
            compilation.TryGetMethodSymbol(methodDeclaration, out _) ||
            GetContainingDeclaredType(compilation, methodDeclaration) is not { } containingType)
            return;

        var isAsync = false;
        var isStatic = false;
        var isExtern = false;
        var isVirtual = false;
        var isOverride = false;
        var isSealed = false;
        var isAbstract = false;
        var isInternal = false;
        var isPartial = false;
        var modifiers = methodDeclaration.Modifiers;
        foreach (var modifier in modifiers)
        {
            switch (modifier.Kind)
            {
                case SyntaxKind.AsyncKeyword: isAsync = true; break;
                case SyntaxKind.StaticKeyword: isStatic = true; break;
                case SyntaxKind.ExternKeyword: isExtern = true; break;
                case SyntaxKind.VirtualKeyword: isVirtual = true; break;
                case SyntaxKind.OverrideKeyword: isOverride = true; break;
                case SyntaxKind.SealedKeyword or SyntaxKind.FinalKeyword: isSealed = true; break;
                case SyntaxKind.AbstractKeyword: isAbstract = true; break;
                case SyntaxKind.InternalKeyword: isInternal = true; break;
                case SyntaxKind.PartialKeyword: isPartial = true; break;
            }
        }

        var extension = containingType.IsExtensionDeclaration && !isStatic;
        var accessibility = extension
            ? (isInternal ? Accessibility.Internal : Accessibility.Public)
            : AccessibilityUtilities.DetermineAccessibility(modifiers, Accessibility.Public);
        var defaultReturnType = compilation.GetSpecialType(isAsync ? SpecialType.System_Threading_Tasks_Task : SpecialType.System_Unit);
        var identifier = methodDeclaration.Identifier;
        var method = new SourceMethodSymbol(identifier.Kind == SyntaxKind.SelfKeyword ? "Invoke" : identifier.ValueText,
            defaultReturnType, ImmutableArray<SourceParameterSymbol>.Empty, containingType, containingType,
            containingType.ContainingNamespace, [methodDeclaration.GetLocation()], [methodDeclaration.GetReference()],
            isStatic: isStatic || extension, methodKind: MethodKind.Ordinary, isAsync: isAsync,
            isVirtual: !extension && isVirtual, isOverride: !extension && isOverride,
            isSealed: !extension && isSealed, isAbstract: !extension && isAbstract,
            isExtern: isExtern, declaredAccessibility: accessibility);

        TypeParameterInitializer.InitializeMethodTypeParameters(method, containingType, methodDeclaration.TypeParameterList,
            methodDeclaration.ConstraintClauses, methodDeclaration.SyntaxTree!,
            receiverParameters: containingType.IsExtensionDeclaration ? containingType.TypeParameters : default);
        if (methodDeclaration.ReturnType is { } result)
            method.SetReturnType(ResolveSkeletonType(semanticModel, result.Type, defaultReturnType, containingType, method.TypeParameters));

        if (extension)
            method.MarkDeclaredInExtension();

        var receiver = extension ? (methodDeclaration.Parent as ExtensionDeclarationSyntax)?.ReceiverType : null;
        SetParameters(semanticModel, method, containingType, methodDeclaration.ParameterList, receiver);
        if (isPartial)
        {
            if (methodDeclaration.Body is not null || methodDeclaration.ExpressionBody is not null)
                method.MarkAsPartialImplementation();
            else
                method.MarkAsPartialDefinition();
        }

        method.MarkSignatureSkeleton();
        compilation.RegisterMethodSymbol(methodDeclaration, method);
    }

    private static void SetParameters(SemanticModel model, SourceMethodSymbol method, SourceNamedTypeSymbol owner,
        ParameterListSyntax? list, TypeSyntax? receiver)
    {
        var parameters = list?.Parameters ?? default;
        var count = parameters.Count + (receiver is null ? 0 : 1);
        if (count == 0)
            return;

        var builder = ImmutableArray.CreateBuilder<SourceParameterSymbol>(count);
        if (receiver is not null)
        {
            var type = ResolveSkeletonType(model, receiver, model.Compilation.ErrorTypeSymbol, owner, method.TypeParameters);
            builder.Add(new SourceParameterSymbol("self", type, method, owner, owner.ContainingNamespace,
                [receiver.GetLocation()], [receiver.GetReference()]));
        }

        foreach (var parameter in parameters)
            builder.Add(CreateSkeletonParameterSymbol(model, parameter, method, owner));
        method.SetParameters(builder.MoveToImmutable());
    }

    public static void DeclareConstructorSignature(SemanticModel semanticModel, ConstructorDeclarationSyntax constructorDeclaration)
    {
        var compilation = semanticModel.Compilation;
        if (compilation.TryGetMethodSymbol(constructorDeclaration, out _) ||
            GetContainingDeclaredType(compilation, constructorDeclaration) is not { } owner)
            return;

        var constructor = CreateConstructor(compilation, owner, constructorDeclaration);
        SetParameters(semanticModel, constructor, owner, constructorDeclaration.ParameterList, null);
        constructor.MarkSignatureSkeleton();
        compilation.RegisterMethodSymbol(constructorDeclaration, constructor);
    }

    public static void DeclareParameterlessConstructorSignature(SemanticModel semanticModel,
        ParameterlessConstructorDeclarationSyntax constructorDeclaration)
    {
        var compilation = semanticModel.Compilation;
        if (compilation.TryGetMethodSymbol(constructorDeclaration, out _) ||
            GetContainingDeclaredType(compilation, constructorDeclaration) is not { } owner)
            return;

        var constructor = CreateConstructor(compilation, owner, constructorDeclaration);
        constructor.MarkSignatureSkeleton();
        compilation.RegisterMethodSymbol(constructorDeclaration, constructor);
    }

    private static SourceMethodSymbol CreateConstructor(Compilation compilation, SourceNamedTypeSymbol owner, MemberDeclarationSyntax declaration)
    {
        var modifiers = declaration.Modifiers;
        var isStatic = modifiers.Any(static modifier => modifier.Kind == SyntaxKind.StaticKeyword);
        var accessibility = isStatic ? Accessibility.Private : AccessibilityUtilities.DetermineAccessibility(modifiers, Accessibility.Public);
        return new SourceMethodSymbol(isStatic ? ".cctor" : ".ctor", compilation.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty, owner, owner, owner.ContainingNamespace,
            [declaration.GetLocation()], [declaration.GetReference()], isStatic: isStatic,
            methodKind: isStatic ? MethodKind.StaticConstructor : MethodKind.Constructor, declaredAccessibility: accessibility);
    }

    private static SourceNamedTypeSymbol? GetContainingDeclaredType(Compilation compilation, SyntaxNode declaration)
    {
        for (var current = declaration.Parent; current is not null; current = current.Parent)
        {
            if (current is TypeDeclarationSyntax or InterfaceDeclarationSyntax or ExtensionDeclarationSyntax or UnionDeclarationSyntax &&
                compilation.TryGetDeclaredTypeSymbol(current, out var owner))
                return owner;
        }

        return null;
    }
}
