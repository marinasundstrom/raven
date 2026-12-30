using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private static bool ContainsErrorTypeShallow(TypeSymbol? type)
    {
        if (type is null)
            return false;

        if (type.TypeKind == TypeKind.Error || type is ErrorTypeSymbol)
            return true;

        if (type is LiteralTypeSymbol literal)
            return ContainsErrorTypeShallow(literal.UnderlyingType);

        if (type is NullableTypeSymbol nullable)
            return ContainsErrorTypeShallow(nullable.UnderlyingType);

        if (type is ArrayTypeSymbol array)
            return ContainsErrorTypeShallow(array.ElementType);

        if (type is RefTypeSymbol refType)
            return ContainsErrorTypeShallow(refType.ElementType);

        if (type is NamedTypeSymbol namedType)
        {
            var typeArguments = TypeSubstitution.GetShallowTypeArguments(namedType);
            return !typeArguments.IsDefaultOrEmpty && typeArguments.Any(ContainsErrorTypeShallow);
        }

        return false;
    }

    internal bool TryGetFunctionExpressionSymbol(
        FunctionExpressionSyntax functionExpression,
        out MethodSymbol? functionSymbol)
    {
        if (_functionExpressionSymbolCache.TryGetValue(functionExpression, out var cachedSymbol))
        {
            if (FunctionExpressionSymbolContainsError(cachedSymbol) &&
                TryGetUpgradedFunctionExpressionSymbol(functionExpression, out functionSymbol))
                return true;

            functionSymbol = cachedSymbol;
            return true;
        }

        if (_functionExpressionSymbolCreationInProgress.TryAdd(functionExpression, 0))
        {
            try
            {
                var shallow = CreateShallowFunctionExpressionSymbol(functionExpression);
                functionSymbol = _functionExpressionSymbolCache.GetOrAdd(functionExpression, shallow);
                return true;
            }
            finally
            {
                _functionExpressionSymbolCreationInProgress.TryRemove(functionExpression, out _);
            }
        }

        return TryGetUpgradedFunctionExpressionSymbol(functionExpression, out functionSymbol);
    }

    private bool TryGetUpgradedFunctionExpressionSymbol(
        FunctionExpressionSyntax functionExpression,
        out MethodSymbol? functionSymbol)
    {
        if (TryGetCachedBoundNode(functionExpression) is BoundFunctionExpression cachedFunction &&
            !IsLikelyStaleFunctionBodyNode(cachedFunction) &&
            TryUpgradeFunctionExpressionSymbolFromBoundFunction(functionExpression, cachedFunction, out functionSymbol))
            return true;

        functionSymbol = null;
        return TryGetContextualBoundFunctionExpression(functionExpression, out var contextualFunction) &&
            TryUpgradeFunctionExpressionSymbolFromBoundFunction(functionExpression, contextualFunction, out functionSymbol);
    }

    private static bool FunctionExpressionSymbolContainsError(MethodSymbol method)
    {
        if (method.ReturnType.ContainsErrorType())
            return true;

        foreach (var parameter in method.Parameters)
        {
            if (parameter.Type.ContainsErrorType())
                return true;
        }

        return false;
    }

    private static bool FunctionExpressionSymbolContainsErrorShallow(MethodSymbol method)
    {
        if (ContainsErrorTypeShallow(method.ReturnType))
            return true;

        foreach (var parameter in method.Parameters)
        {
            if (ContainsErrorTypeShallow(parameter.Type))
                return true;
        }

        return false;
    }

    private SourceLambdaSymbol CreateShallowFunctionExpressionSymbol(FunctionExpressionSyntax functionExpression)
    {
        var containingSymbol = TryGetAvailableContainingSymbol(functionExpression) ?? Compilation.GlobalNamespace;

        var containingType = containingSymbol.ContainingType as NamedTypeSymbol;
        var containingNamespace = containingSymbol.ContainingNamespace;
        var delegateInvokeMethod =
            TryGetAvailableOrCachedFunctionExpressionDelegateType(functionExpression, out var delegateType) &&
            delegateType is NamedTypeSymbol namedDelegateType
                ? namedDelegateType.GetDelegateInvokeMethod()
                : null;
        var isAsync = functionExpression switch
        {
            SimpleFunctionExpressionSyntax simple => simple.AsyncKeyword.Kind == SyntaxKind.AsyncKeyword,
            ParenthesizedFunctionExpressionSyntax parenthesized => parenthesized.AsyncKeyword.Kind == SyntaxKind.AsyncKeyword,
            _ => false
        };

        var annotatedReturnTypeSyntax = functionExpression switch
        {
            SimpleFunctionExpressionSyntax simple => simple.ReturnType?.Type,
            ParenthesizedFunctionExpressionSyntax parenthesized => parenthesized.ReturnType?.Type,
            _ => null
        };

        TypeSymbol returnType;
        if (TryResolveShallowFunctionExpressionType(annotatedReturnTypeSyntax, out var resolvedReturnType))
        {
            returnType = resolvedReturnType;
        }
        else if (delegateInvokeMethod?.ReturnType is { TypeKind: not TypeKind.Error } delegateReturnType)
        {
            returnType = delegateReturnType;
        }
        else
        {
            returnType = Compilation.GetSpecialType(isAsync
                ? SpecialType.System_Threading_Tasks_Task
                : SpecialType.System_Unit);
        }

        var lambdaSymbol = new SourceLambdaSymbol(
            parameters: [],
            returnType,
            containingSymbol,
            containingType,
            containingNamespace,
            [functionExpression.GetLocation()],
            [functionExpression.GetReference()],
            isAsync: isAsync);

        if (functionExpression is SimpleFunctionExpressionSyntax { Parameter: { } parameter })
        {
            lambdaSymbol.SetParameters([CreateShallowFunctionExpressionParameter(functionExpression, lambdaSymbol, parameter, 0, delegateInvokeMethod)]);
        }
        else if (functionExpression is ParenthesizedFunctionExpressionSyntax { ParameterList: { } list })
        {
            var parameters = list.Parameters;
            var builder = ImmutableArray.CreateBuilder<ParameterSymbol>(parameters.Count);
            for (var index = 0; index < parameters.Count; index++)
                builder.Add(CreateShallowFunctionExpressionParameter(functionExpression, lambdaSymbol, parameters[index], index, delegateInvokeMethod));
            lambdaSymbol.SetParameters(builder.MoveToImmutable());
        }

        return lambdaSymbol;
    }

    private ParameterDefaults.Evaluation EvaluateFunctionParameterDefault(
        FunctionExpressionSyntax functionExpression, EqualsValueClauseSyntax clause, TypeSymbol parameterType)
    {
        var context = clause.Value is LiteralExpressionSyntax ? null : GetBinderForIncrementalSemanticQuery(functionExpression);
        return ParameterDefaults.Evaluate(clause, parameterType, context);
    }

    private SourceParameterSymbol CreateShallowFunctionExpressionParameter(
        FunctionExpressionSyntax functionExpression,
        SourceLambdaSymbol lambdaSymbol,
        ParameterSyntax parameterSyntax,
        int parameterIndex,
        MethodSymbol? delegateInvokeMethod)
    {
        var refKind = ParameterSyntaxUtilities.GetRefKind(parameterSyntax);
        var hasExplicitDefaultValue = false;
        object? explicitDefaultValue = null;
        var isVarParams = false;
        if (!TryResolveShallowFunctionExpressionType(parameterSyntax.TypeAnnotation?.Type, out var parameterType) &&
            delegateInvokeMethod is not null && parameterIndex < delegateInvokeMethod.Parameters.Length &&
            delegateInvokeMethod.Parameters[parameterIndex] is { Type.TypeKind: not TypeKind.Error } delegateParameter)
        {
            parameterType = delegateParameter.Type;
            refKind = delegateParameter.RefKind;
            hasExplicitDefaultValue = delegateParameter.HasExplicitDefaultValue;
            explicitDefaultValue = delegateParameter.ExplicitDefaultValue;
            isVarParams = delegateParameter.IsVarParams;
        }

        if (parameterSyntax.DefaultValue is { } clause)
        {
            var evaluated = EvaluateFunctionParameterDefault(functionExpression, clause, parameterType);
            hasExplicitDefaultValue = evaluated.HasExplicitDefaultValue;
            explicitDefaultValue = evaluated.ExplicitDefaultValue;
        }

        return new SourceParameterSymbol(
            parameterSyntax.Identifier.ValueText,
            parameterType,
            lambdaSymbol,
            lambdaSymbol.ContainingType as NamedTypeSymbol,
            lambdaSymbol.ContainingNamespace,
            [parameterSyntax.GetLocation()],
            [parameterSyntax.GetReference()],
            refKind,
            hasExplicitDefaultValue,
            explicitDefaultValue,
            parameterSyntax.BindingKeyword.Kind == SyntaxKind.VarKeyword,
            isVarParams);
    }

    private bool TryResolveShallowFunctionExpressionType(
        TypeSyntax? typeSyntax,
        out TypeSymbol resolvedType)
    {
        resolvedType = Compilation.ErrorTypeSymbol;
        if (typeSyntax is null)
            return false;

        var typeInfo = GetTypeInfo(typeSyntax);
        var type = typeInfo.Type ?? typeInfo.ConvertedType;
        if (type is not null && type.TypeKind != TypeKind.Error)
        {
            resolvedType = type;
            return true;
        }

        var symbol = GetBinder(typeSyntax).BindReferencedSymbol(typeSyntax).Symbol;
        type = symbol switch
        {
            TypeSymbol typeSymbol => typeSymbol,
            AliasSymbol { UnderlyingSymbol: TypeSymbol aliasedType } => aliasedType,
            _ => null
        };

        if (type is null || type.TypeKind == TypeKind.Error)
            return false;

        resolvedType = type;
        return true;
    }
}
