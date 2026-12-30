using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class DeclaredSymbolLookup(SemanticModel semanticModel)
{
    private SyntaxNode ResolveMacroDeclaration(SyntaxNode node)
    {
        if (semanticModel.TryGetMacroReplacementSyntax(node, out var replacement))
            node = replacement;

        return node is BaseTypeDeclarationSyntax generated &&
            semanticModel.TryGetMacroContainingTypeSyntax(generated, out var owner) ? owner : node;
    }

    public Symbol? Lookup(SyntaxNode node)
    {
        node = ResolveMacroDeclaration(node);

        if (TryLookupKnownDeclaredSymbolFast(node, out var fastSymbol))
            return CompleteKnownDeclaredSymbol(node, fastSymbol);

        if (node is ParameterSyntax parameter && LookupParameterFast(parameter) is { } knownParameter)
            return knownParameter;

        if (RequiresDeclarationBinding(node) && !semanticModel.RootBinderCreated)
        {
            semanticModel.EnsureRootBinderCreated();
            node = ResolveMacroDeclaration(node);
        }

        if (node is MethodDeclarationSyntax methodDeclarationWithReturnType &&
            methodDeclarationWithReturnType.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.AsyncKeyword) &&
            methodDeclarationWithReturnType.ReturnType?.Type is { } methodReturnTypeSyntax)
        {
            _ = semanticModel.GetTypeInfo(methodReturnTypeSyntax);
        }

        if (TryLookupKnownDeclaredSymbolFast(node, out fastSymbol))
            return CompleteKnownDeclaredSymbol(node, fastSymbol);

        if (!semanticModel.DeclarationsComplete)
            semanticModel.EnsureDeclarations();

        if (TryLookupKnownDeclaredSymbolFast(node, out fastSymbol))
            return CompleteKnownDeclaredSymbol(node, fastSymbol);

        if (node is ParameterSyntax declaredParameter && LookupParameterFast(declaredParameter) is { } resolvedParameter)
            return resolvedParameter;

        if (node is MethodDeclarationSyntax methodSyntaxFromBody)
        {
            if (methodSyntaxFromBody.Body is not null &&
                semanticModel.GetBinder(methodSyntaxFromBody.Body).ContainingSymbol is MethodSymbol methodFromBodyBinder)
            {
                semanticModel.EnsureAsyncLoweredForDeclaredMethod(methodSyntaxFromBody, methodFromBodyBinder);
                return methodFromBodyBinder;
            }

            if (methodSyntaxFromBody.ExpressionBody is not null &&
                semanticModel.GetBinder(methodSyntaxFromBody.ExpressionBody.Expression).ContainingSymbol is MethodSymbol methodFromExpressionBodyBinder)
            {
                semanticModel.EnsureAsyncLoweredForDeclaredMethod(methodSyntaxFromBody, methodFromExpressionBodyBinder);
                return methodFromExpressionBodyBinder;
            }
        }

        if (node is MethodDeclarationSyntax methodDeclarationByContainingType &&
            methodDeclarationByContainingType.Parent is TypeDeclarationSyntax containingTypeSyntax &&
            LookupMethodByContainingType(methodDeclarationByContainingType, containingTypeSyntax) is { } methodFromContainingType)
        {
            semanticModel.EnsureAsyncLoweredForDeclaredMethod(methodDeclarationByContainingType, methodFromContainingType);
            return methodFromContainingType;
        }

        if (node is CaseDeclarationSyntax caseClause &&
            semanticModel.TryGetUnionCaseSymbol(caseClause, out var caseSymbol))
        {
            return caseSymbol;
        }

        if (node is TypeDeclarationSyntax typeDeclaration &&
            semanticModel.TryGetClassSymbol(typeDeclaration, out var typeSymbol))
        {
            return typeSymbol;
        }

        if (node is UnionDeclarationSyntax unionDeclaration &&
            semanticModel.TryGetUnionSymbol(unionDeclaration, out var unionSymbol))
        {
            return unionSymbol;
        }

        if (node is MethodDeclarationSyntax methodDeclaration &&
            semanticModel.TryGetMethodSymbol(methodDeclaration, out var declaredMethod))
        {
            semanticModel.EnsureAsyncLoweredForDeclaredMethod(methodDeclaration, declaredMethod);
            return declaredMethod;
        }

        if (node is ConstructorDeclarationSyntax constructorDeclaration &&
            semanticModel.TryGetMethodSymbol(constructorDeclaration, out var declaredConstructor))
        {
            return declaredConstructor;
        }

        if (node is ParameterlessConstructorDeclarationSyntax parameterlessConstructorDeclaration &&
            semanticModel.TryGetMethodSymbol(parameterlessConstructorDeclaration, out var declaredParameterlessConstructor))
        {
            return declaredParameterlessConstructor;
        }

        if (node is PropertyDeclarationSyntax declaredPropertyDeclaration &&
            semanticModel.TryGetPropertySymbol(declaredPropertyDeclaration, out var declaredProperty))
        {
            return declaredProperty;
        }

        if (node is PropertyDeclarationSyntax propertyDeclaration &&
            propertyDeclaration.Parent is TypeDeclarationSyntax propertyContainingType &&
            semanticModel.GetDeclaredSymbol(propertyContainingType) is NamedTypeSymbol propertyOwner)
        {
            if (LookupProperty(propertyOwner, propertyDeclaration) is { } property)
                return property;
        }

        if (node is EventDeclarationSyntax eventDeclaration &&
            eventDeclaration.Parent is TypeDeclarationSyntax eventContainingType &&
            semanticModel.GetDeclaredSymbol(eventContainingType) is NamedTypeSymbol eventOwner &&
            LookupEvent(eventOwner, eventDeclaration) is { } declaredEvent)
        {
            return declaredEvent;
        }

        if (node is ParameterSyntax parameterSyntax &&
            parameterSyntax.Parent?.Parent is TypeDeclarationSyntax parameterContainingType &&
            semanticModel.GetDeclaredSymbol(parameterContainingType) is NamedTypeSymbol containingType)
        {
            var parameterSymbol = LookupConstructorParameter(containingType, parameterSyntax);
            if (parameterSymbol is not null)
                return parameterSymbol;
        }

        if (node is ParameterSyntax lambdaParameterSyntax &&
            lambdaParameterSyntax.Ancestors().OfType<FunctionExpressionSyntax>().Any())
        {
            var contextualParameterSymbol = semanticModel.GetFunctionExpressionParameterSymbolForDeclaredLookup(lambdaParameterSyntax);
            if (contextualParameterSymbol is not null)
                return contextualParameterSymbol;
        }

        if (node is VariableDeclaratorSyntax variableDeclarator &&
            semanticModel.TryGetAvailableLocalDeclarationSymbol(variableDeclarator, out var availableLocalSymbol, allowErrorType: true))
        {
            return availableLocalSymbol;
        }

        if (node is FunctionExpressionSyntax functionExpressionSyntax &&
            semanticModel.TryGetFunctionExpressionSymbol(functionExpressionSyntax, out var functionExpressionSymbol))
        {
            return functionExpressionSymbol;
        }

        if (!semanticModel.RootBinderCreated)
            semanticModel.EnsureRootBinderCreated();

        var binder = semanticModel.GetBinder(node);

        if (semanticModel.Compilation.DeclarationTable.TryGetDeclKey(node, out var key))
        {
            var declared = semanticModel.Compilation.SymbolFactory.GetOrCreate(key, binder, node);

            if (node is MethodDeclarationSyntax methodDeclarationFromKey &&
                declared is MethodSymbol methodSymbol)
            {
                semanticModel.EnsureAsyncLoweredForDeclaredMethod(methodDeclarationFromKey, methodSymbol);
            }

            return declared;
        }

        return binder.BindDeclaredSymbol(node);
    }

    private Symbol? CompleteKnownDeclaredSymbol(SyntaxNode node, Symbol? symbol)
    {
        if (node is MethodDeclarationSyntax methodDeclaration &&
            symbol is MethodSymbol methodSymbol &&
            methodDeclaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.AsyncKeyword))
        {
            semanticModel.EnsureAsyncLoweredForDeclaredMethod(methodDeclaration, methodSymbol);
        }

        return symbol;
    }

    private static ParameterSymbol? LookupConstructorParameter(NamedTypeSymbol containingType, ParameterSyntax syntax)
    {
        foreach (var member in containingType.GetMembers(".ctor"))
        {
            if (member is not MethodSymbol constructor)
                continue;

            foreach (var parameter in constructor.Parameters)
                if (SymbolDeclarationUtilities.HasDeclaringSpan(parameter, syntax))
                    return parameter;
        }

        return null;
    }

    private Symbol? LookupParameterFast(ParameterSyntax syntax)
    {
        if (semanticModel.TryResolveFunctionExpressionParameterSymbolFast(syntax, out var lambdaParameter) &&
            lambdaParameter is not null)
            return lambdaParameter;

        var owner = syntax.Parent?.Parent;
        if (owner is not (TypeDeclarationSyntax or MethodDeclarationSyntax or CaseDeclarationSyntax
            or FunctionStatementSyntax or MacroDeclarationSyntax))
            return null;

        if (!TryLookupKnownDeclaredSymbolFast(owner, out var symbol) &&
            owner is FunctionStatementSyntax or MacroDeclarationSyntax)
            symbol = semanticModel.GetDeclaredSymbol(owner);

        return LookupParameter(symbol, syntax);
    }

    internal static ParameterSymbol? LookupParameter(Symbol? owner, ParameterSyntax syntax)
    {
        if (owner is NamedTypeSymbol type && owner is not UnionCaseTypeSymbol)
            return LookupConstructorParameter(type, syntax);

        var parameters = owner switch
        {
            UnionCaseTypeSymbol unionCase => unionCase.ConstructorParameters,
            MethodSymbol method => method.Parameters,
            MacroDeclarationSymbol macro => macro.Parameters,
            _ => ImmutableArray<ParameterSymbol>.Empty
        };
        foreach (var parameter in parameters)
            if (SymbolDeclarationUtilities.HasDeclaringSpan(parameter, syntax))
                return parameter;
        return null;
    }

    private bool TryLookupKnownDeclaredSymbolFast(SyntaxNode node, out Symbol? symbol)
    {
        switch (node)
        {
            case CaseDeclarationSyntax caseClause when
                semanticModel.TryGetUnionCaseSymbol(caseClause, out var caseSymbol) &&
                IsCurrentDeclarationSymbol(caseClause, caseSymbol):
                symbol = caseSymbol;
                return true;

            case TypeDeclarationSyntax typeDeclaration when
                semanticModel.TryGetClassSymbol(typeDeclaration, out var typeSymbol) &&
                IsCurrentDeclarationSymbol(typeDeclaration, typeSymbol):
                symbol = typeSymbol;
                return true;

            case UnionDeclarationSyntax unionDeclaration when
                semanticModel.TryGetUnionSymbol(unionDeclaration, out var unionSymbol) &&
                IsCurrentDeclarationSymbol(unionDeclaration, unionSymbol):
                symbol = unionSymbol;
                return true;

            case MethodDeclarationSyntax methodDeclaration when
                semanticModel.TryGetMethodSymbol(methodDeclaration, out var methodSymbol) &&
                IsCurrentDeclarationSymbol(methodDeclaration, methodSymbol):
                symbol = methodSymbol;
                return true;

            case FunctionStatementSyntax functionStatement when
                semanticModel.TryGetMethodSymbol(functionStatement, out var functionSymbol) &&
                IsCurrentDeclarationSymbol(functionStatement, functionSymbol) &&
                functionSymbol is not SourceMethodSymbol { IsSignatureSkeleton: true }:
                symbol = functionSymbol;
                return true;

            case MacroDeclarationSyntax macroDeclaration when
                semanticModel.TryGetMacroSymbol(macroDeclaration, out var macroSymbol) &&
                IsCurrentDeclarationSymbol(macroDeclaration, macroSymbol):
                symbol = macroSymbol;
                return true;

            case PropertyDeclarationSyntax propertyDeclaration when
                semanticModel.TryGetPropertySymbol(propertyDeclaration, out var propertySymbol) &&
                IsCurrentDeclarationSymbol(propertyDeclaration, propertySymbol):
                symbol = propertySymbol;
                return true;

            case EventDeclarationSyntax eventDeclaration when
                semanticModel.TryGetEventSymbol(eventDeclaration, out var eventSymbol) &&
                IsCurrentDeclarationSymbol(eventDeclaration, eventSymbol):
                symbol = eventSymbol;
                return true;

            case EventDeclarationSyntax eventDeclaration when TryLookupEventSymbolFast(eventDeclaration, out var eventSymbol):
                symbol = eventSymbol;
                return true;

            case AccessorDeclarationSyntax accessorDeclaration when TryLookupAccessorSymbolFast(accessorDeclaration, out var accessorSymbol):
                symbol = accessorSymbol;
                return true;

            default:
                symbol = null;
                return false;
        }
    }

    private bool TryLookupEventSymbolFast(
        EventDeclarationSyntax eventDeclaration,
        out EventSymbol? eventSymbol)
    {
        eventSymbol = null;

        if (eventDeclaration.Parent is not TypeDeclarationSyntax containingTypeSyntax ||
            !TryLookupKnownDeclaredSymbolFast(containingTypeSyntax, out var containingTypeSymbol) ||
            containingTypeSymbol is not NamedTypeSymbol containingType)
        {
            return false;
        }

        eventSymbol = LookupEvent(containingType, eventDeclaration);
        return eventSymbol is not null;
    }

    internal static PropertySymbol? LookupProperty(NamedTypeSymbol owner, BasePropertyDeclarationSyntax declaration)
        => declaration switch
        {
            PropertyDeclarationSyntax property => LookupMember<PropertySymbol>(owner,
                (property.ExplicitInterfaceSpecifier?.Identifier ?? property.Identifier).ValueText, property),
            IndexerDeclarationSyntax indexer => LookupMember<PropertySymbol>(owner, "Item", indexer),
            _ => null
        };

    internal static EventSymbol? LookupEvent(NamedTypeSymbol owner, EventDeclarationSyntax declaration)
    {
        var name = declaration.ExplicitInterfaceSpecifier?.Identifier ?? declaration.Identifier;
        return LookupMember<EventSymbol>(owner, name.ValueText, declaration);
    }

    private static T? LookupMember<T>(NamedTypeSymbol owner, string name, SyntaxNode declaration) where T : class, Symbol
    {
        T? fallback = null;
        foreach (var member in owner.GetMembers(name))
        {
            if (member is not T candidate)
                continue;
            if (SymbolDeclarationUtilities.HasDeclaringSpan(candidate, declaration))
                return candidate;
            fallback ??= candidate;
        }
        // Overloaded indexers share a metadata name. Only an exact declaration is safe.
        return declaration is IndexerDeclarationSyntax ? null : fallback;
    }

    private bool TryLookupAccessorSymbolFast(
        AccessorDeclarationSyntax accessorDeclaration,
        out MethodSymbol? accessorSymbol)
    {
        accessorSymbol = accessorDeclaration.Parent?.Parent switch
        {
            PropertyDeclarationSyntax property when TryLookupKnownDeclaredSymbolFast(property, out var owner)
                => LookupAccessor(accessorDeclaration, owner),
            EventDeclarationSyntax evt when TryLookupEventSymbolFast(evt, out var eventSymbol)
                => LookupAccessor(accessorDeclaration, eventSymbol),
            _ => null
        };
        return accessorSymbol is not null;
    }

    internal static MethodSymbol? LookupAccessor(AccessorDeclarationSyntax accessor, Symbol? owner)
        => owner switch
        {
            PropertySymbol property when IsGetAccessor(accessor) => property.GetMethod,
            PropertySymbol property when IsSetAccessor(accessor) => property.SetMethod,
            EventSymbol evt when IsAddAccessor(accessor) => evt.AddMethod,
            EventSymbol evt when IsRemoveAccessor(accessor) => evt.RemoveMethod,
            _ => null
        };

    private static bool IsGetAccessor(AccessorDeclarationSyntax accessor)
        => accessor.Kind == SyntaxKind.GetAccessorDeclaration || accessor.Keyword.Kind == SyntaxKind.GetKeyword;

    private static bool RequiresDeclarationBinding(SyntaxNode node)
        => node is AccessorDeclarationSyntax ||
           node is ParameterSyntax { Parent.Parent: CaseDeclarationSyntax };

    private static bool IsSetAccessor(AccessorDeclarationSyntax accessor)
        => accessor.Kind is SyntaxKind.SetAccessorDeclaration or SyntaxKind.InitAccessorDeclaration ||
           accessor.Keyword.Kind is SyntaxKind.SetKeyword or SyntaxKind.InitKeyword;

    private static bool IsAddAccessor(AccessorDeclarationSyntax accessor)
        => accessor.Kind == SyntaxKind.AddAccessorDeclaration || accessor.Keyword.Kind == SyntaxKind.AddKeyword;

    private static bool IsRemoveAccessor(AccessorDeclarationSyntax accessor)
        => accessor.Kind == SyntaxKind.RemoveAccessorDeclaration || accessor.Keyword.Kind == SyntaxKind.RemoveKeyword;

    private MethodSymbol? LookupMethodByContainingType(
        MethodDeclarationSyntax methodDeclaration,
        TypeDeclarationSyntax containingTypeSyntax)
    {
        if (semanticModel.GetDeclaredSymbol(containingTypeSyntax) is not NamedTypeSymbol containingType)
            return null;

        return LookupMethod(containingType, methodDeclaration, methodDeclaration.Identifier.ValueText);
    }

    internal static MethodSymbol? LookupMethod(NamedTypeSymbol containingType, BaseMethodDeclarationSyntax declaration, string name)
    {
        var parameterCount = declaration.ParameterList?.Parameters.Count ?? 0;
        var arity = declaration is MethodDeclarationSyntax ordinary ? ordinary.TypeParameterList?.Parameters.Count ?? 0 : 0;
        // Every extension method carries the receiver type parameters, but only
        // instance methods have a synthetic self parameter.
        if (declaration.Parent is ExtensionDeclarationSyntax)
        {
            arity += containingType.TypeParameters.Length;
            if (declaration is MethodDeclarationSyntax && !declaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.StaticKeyword))
                parameterCount++;
        }

        MethodSymbol? skeleton = null;
        foreach (var member in containingType.GetMembers(name))
        {
            if (member is not MethodSymbol method || method.Parameters.Length != parameterCount ||
                method.Arity != arity || !SymbolDeclarationUtilities.HasDeclaringSpan(method, declaration))
                continue;

            if (method is not SourceMethodSymbol { IsSignatureSkeleton: true })
                return method;
            skeleton ??= method;
        }
        return skeleton;
    }

    private static bool IsCurrentDeclarationSymbol(SyntaxNode declaration, Symbol? symbol)
    {
        if (symbol?.UnderlyingSymbol is not SourceSymbol sourceSymbol ||
            sourceSymbol.DeclaringSyntaxReferences.IsDefaultOrEmpty)
        {
            return true;
        }

        return SymbolDeclarationUtilities.HasDeclaringSpan(sourceSymbol, declaration);
    }
}
