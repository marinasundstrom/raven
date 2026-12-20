using System;
using System.Diagnostics.CodeAnalysis;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal bool TryResolveFunctionExpressionParameterSymbolFast(
        ParameterSyntax parameterSyntax,
        out ParameterSymbol? parameterSymbol,
        bool allowCandidateLookup = true)
    {
        var metrics = Compilation.PerformanceInstrumentation.FunctionExpressionParameters;
        metrics.RecordFastAttempt();
        parameterSymbol = null;

        var functionExpression = GetFunctionParameterOwner(parameterSyntax);
        if (functionExpression is null ||
            !TryGetFunctionParameterIndex(functionExpression, parameterSyntax, out var parameterIndex))
        {
            return false;
        }

        TypeSymbol parameterType;
        RefKind refKind;
        bool hasExplicitDefaultValue;
        object? explicitDefaultValue;
        bool isVarParams;

        if (TryGetCachedBoundNode(functionExpression) is BoundFunctionExpression cachedFunction &&
            cachedFunction.Parameters.ElementAtOrDefault(parameterIndex) is { Type: { TypeKind: not TypeKind.Error } cachedBoundParameterType } cachedBoundParameter &&
            !ContainsTypeParameter(cachedBoundParameterType) &&
            !ContainsErrorTypeShallow(cachedBoundParameterType))
        {
            parameterSymbol = cachedBoundParameter;
            metrics.RecordFastBoundCacheHit();
            return true;
        }

        if (parameterSyntax.TypeAnnotation?.Type is { } typeSyntax)
        {
            parameterType = TryGetAvailableFunctionParameterType(typeSyntax, out var annotatedType) &&
                annotatedType.TypeKind != TypeKind.Error
                    ? annotatedType
                    : Compilation.ErrorTypeSymbol;
            refKind = ParameterSyntaxUtilities.GetRefKind(parameterSyntax);
            hasExplicitDefaultValue = false;
            explicitDefaultValue = null;
            isVarParams = false;
        }
        else
        {
            if (_functionExpressionSymbolCache.TryGetValue(functionExpression, out var cachedFunctionSymbol) &&
                !FunctionExpressionSymbolContainsErrorShallow(cachedFunctionSymbol) &&
                parameterIndex < cachedFunctionSymbol.Parameters.Length &&
                cachedFunctionSymbol.Parameters[parameterIndex] is { Type: { TypeKind: not TypeKind.Error } cachedParameterType } cachedParameter &&
                !ContainsTypeParameter(cachedParameterType))
            {
                parameterSymbol = cachedParameter;
                metrics.RecordFastSymbolCacheHit();
                return true;
            }

            if (!TryGetAvailableOrCachedFunctionExpressionDelegateType(functionExpression, out var delegateType, allowCandidateLookup) ||
                delegateType is not NamedTypeSymbol namedDelegate ||
                !TryGetCallableDelegateParameter(namedDelegate, parameterIndex, out var inferredType, out refKind,
                    out hasExplicitDefaultValue, out explicitDefaultValue, out isVarParams) ||
                inferredType.TypeKind == TypeKind.Error || ContainsTypeParameter(inferredType))
                return false;

            parameterType = inferredType;
        }

        if (parameterSyntax.DefaultValue is { } clause)
        {
            var context = clause.Value is LiteralExpressionSyntax ? null : GetBinderForIncrementalSemanticQuery(functionExpression);
            var evaluated = ParameterDefaults.Evaluate(clause, parameterType, context);
            hasExplicitDefaultValue = evaluated.HasExplicitDefaultValue;
            explicitDefaultValue = evaluated.ExplicitDefaultValue;
        }

        var containingSymbol = TryGetAvailableContainingSymbol(functionExpression) ?? Compilation.GlobalNamespace;
        var containingType = containingSymbol as NamedTypeSymbol;
        var containingNamespace = containingSymbol as NamespaceSymbol ?? containingSymbol.ContainingNamespace;
        var isMutable = parameterSyntax.BindingKeyword.Kind == SyntaxKind.VarKeyword;

        parameterSymbol = new SourceParameterSymbol(
            parameterSyntax.Identifier.ValueText,
            parameterType,
            containingSymbol,
            containingType,
            containingNamespace,
            [parameterSyntax.GetLocation()],
            [parameterSyntax.GetReference()],
            refKind,
            hasExplicitDefaultValue,
            explicitDefaultValue,
            isMutable,
            isVarParams);
        metrics.RecordFastDelegateHit();
        return true;
    }

    private static bool TryGetCallableDelegateParameter(
        NamedTypeSymbol delegateType,
        int parameterIndex,
        [NotNullWhen(true)] out TypeSymbol? parameterType,
        out RefKind refKind,
        out bool hasExplicitDefaultValue,
        out object? explicitDefaultValue,
        out bool isVarParams)
    {
        parameterType = null;
        refKind = RefKind.None;
        hasExplicitDefaultValue = false;
        explicitDefaultValue = null;
        isVarParams = false;

        if (delegateType.GetDelegateInvokeMethod() is { } invokeMethod)
        {
            if (parameterIndex < 0 || parameterIndex >= invokeMethod.Parameters.Length)
                return false;

            var parameter = invokeMethod.Parameters[parameterIndex];
            parameterType = parameter.Type;
            refKind = parameter.RefKind;
            hasExplicitDefaultValue = parameter.HasExplicitDefaultValue;
            explicitDefaultValue = parameter.ExplicitDefaultValue;
            isVarParams = parameter.IsVarParams;
            return parameterType is not null;
        }

        if (delegateType.TypeKind != TypeKind.Delegate || parameterIndex < 0)
            return false;

        // A shallow Func signature stores its result last. Index the original
        // arguments rather than copying all parameters for a single lookup.
        var definition = (delegateType.OriginalDefinition as NamedTypeSymbol) ?? delegateType;
        var isFunc = definition.Name == "Func" || definition.MetadataName.StartsWith("Func`", StringComparison.Ordinal);
        if (!isFunc && definition.Name != "Action" && !definition.MetadataName.StartsWith("Action`", StringComparison.Ordinal))
            return false;

        var arguments = TypeSubstitution.GetShallowTypeArguments(delegateType);
        if (arguments.IsDefaultOrEmpty || parameterIndex >= arguments.Length - (isFunc ? 1 : 0))
            return false;

        parameterType = arguments[parameterIndex];
        return parameterType is not null;
    }

    private bool TryGetAvailableFunctionParameterType(TypeSyntax typeSyntax, [NotNullWhen(true)] out TypeSymbol? type)
    {
        if (TryGetAvailablePredefinedTypeInfo(typeSyntax, out var predefinedTypeInfo) &&
            (predefinedTypeInfo.Type ?? predefinedTypeInfo.ConvertedType) is { } predefinedType)
        {
            type = predefinedType;
            return true;
        }

        if (typeSyntax is SimpleNameSyntax importedTypeName &&
            TryLookupImportedTypeBySyntax(importedTypeName, out var importedType) &&
            TryConstructAvailableNamedType(importedTypeName, importedType, out var constructedImportedType))
        {
            type = constructedImportedType;
            return true;
        }

        if (typeSyntax is SimpleNameSyntax typeName &&
            TryLookupAvailableTypeFromBinder(typeName, out var binderType) &&
            TryConstructAvailableNamedType(typeName, binderType, out var constructedBinderType))
        {
            type = constructedBinderType;
            return true;
        }

        if (TryGetAvailableTypeInfo(typeSyntax, out var typeInfo) &&
            (typeInfo.Type ?? typeInfo.ConvertedType) is { } availableType)
        {
            type = availableType;
            return true;
        }

        if (typeSyntax is SimpleNameSyntax simpleName &&
            TryResolveAvailableNamedTypeSyntax(simpleName, out var namedType) &&
            namedType is not null)
        {
            type = namedType;
            return true;
        }

        type = null;
        return false;
    }

    private bool TryResolveAvailableNamedTypeSyntax(SimpleNameSyntax typeName, out TypeSymbol? type)
    {
        var arity = typeName is GenericNameSyntax genericName ? genericName.TypeArgumentList.Arguments.Count : 0;
        if (!TryLookupAvailableNamedType(typeName.Identifier.ValueText, arity, out var namedType) ||
            namedType is null)
        {
            type = null;
            return false;
        }

        return TryConstructAvailableNamedType(typeName, namedType, out type);
    }

    private bool TryConstructAvailableNamedType(
        SimpleNameSyntax typeName,
        TypeSymbol? candidate,
        [NotNullWhen(true)] out TypeSymbol? type)
    {
        if (candidate is not NamedTypeSymbol namedType ||
            namedType.TypeKind == TypeKind.Error)
        {
            type = null;
            return false;
        }

        if (typeName is GenericNameSyntax genericTypeName)
        {
            var arity = genericTypeName.TypeArgumentList.Arguments.Count;
            if (namedType.TypeParameters.Length != arity)
            {
                type = null;
                return false;
            }

            var typeArguments = ResolveAvailableTypeArguments(genericTypeName.TypeArgumentList);
            if (typeArguments.IsDefault || typeArguments.Length != arity)
            {
                type = null;
                return false;
            }

            type = namedType.Construct(typeArguments.ToArray());
            return true;
        }

        type = namedType;
        return true;
    }
}
