using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    /// <summary>
    /// Tries to retrieve invocation candidates from semantic state and declarations that are already available.
    /// This method does not bind cold bodies, create operations, or run diagnostics.
    /// </summary>
    internal bool TryGetAvailableInvocationCandidates(InvocationExpressionSyntax invocation, out ImmutableArray<MethodSymbol> methods)
        => TryGetAvailableInvocationCandidates(invocation, allowSourceDeclarationBinding: true, out methods);

    private bool TryGetAvailableInvocationCandidates(
        InvocationExpressionSyntax invocation,
        bool allowSourceDeclarationBinding,
        out ImmutableArray<MethodSymbol> methods)
    {
        if (TryGetAvailablePipeInvocationCandidates(invocation, out methods))
            return true;

        var builder = ImmutableArray.CreateBuilder<MethodSymbol>();
        var seenMethods = new HashSet<string>(StringComparer.Ordinal);
        var explicitGenericName = TryGetInvocationGenericName(invocation.Expression);
        TypeSymbol[]? explicitArguments = null;

        void AddIfNotPresent(MethodSymbol? method)
        {
            if (method is null)
                return;

            if (explicitGenericName is not null)
            {
                explicitArguments ??= GetExplicitCandidateArguments(explicitGenericName);
                method = NormalizeAvailableInvocationCandidate(method, explicitArguments);
                if (method is null)
                    return;
            }

            if (seenMethods.Add(method.GetShallowLookupIdentityKey()))
                builder.Add(method);
        }

        void AddSymbolInfoCandidates(SymbolInfo symbolInfo)
        {
            if (symbolInfo.Symbol is MethodSymbol method)
                AddIfNotPresent(method);

            if (symbolInfo.Symbol is NamedTypeSymbol type)
                AddAvailableConstructors(type, AddIfNotPresent);

            if (!symbolInfo.CandidateSymbols.IsDefaultOrEmpty)
            {
                foreach (var candidateMethod in symbolInfo.CandidateSymbols.OfType<MethodSymbol>())
                    AddIfNotPresent(candidateMethod);

                foreach (var candidateType in symbolInfo.CandidateSymbols.OfType<NamedTypeSymbol>())
                    AddAvailableConstructors(candidateType, AddIfNotPresent);
            }
        }

        if (TryGetCachedSymbolInfo(invocation, out var cachedInvocationInfo))
        {
            // The binder already distinguished these declarations, including local functions
            // that share an emitted signature with a namespace member.
            if (cachedInvocationInfo.CandidateReason == CandidateReason.Ambiguous &&
                !cachedInvocationInfo.CandidateSymbols.IsDefaultOrEmpty)
            {
                methods = cachedInvocationInfo.CandidateSymbols.OfType<MethodSymbol>().ToImmutableArray();
                if (methods.Length == cachedInvocationInfo.CandidateSymbols.Length)
                    return true;
            }

            AddSymbolInfoCandidates(cachedInvocationInfo);
            methods = builder.ToImmutable();
            if (methods.Length > 0)
            {
                return true;
            }
        }

        if (invocation.Expression is MemberAccessExpressionSyntax { Name: SimpleNameSyntax memberName } access)
        {
            var name = memberName.Identifier.ValueText;
            if (TryResolveAvailableTypeExpression(access.Expression, out var typeReceiver))
            {
                foreach (var method in GetAvailableMethodMembers(typeReceiver, name))
                    AddIfNotPresent(method);
            }

            if (TryGetAvailableSymbolInfo(access.Expression, out var receiverInfo) &&
                GetAvailableNamedReceiver(receiverInfo) is { } symbolReceiver)
            {
                foreach (var method in GetAvailableMethodMembers(symbolReceiver, name))
                    AddIfNotPresent(method);
            }

            if (TryGetAvailableTypeInfo(access.Expression, out var receiverInfoType) &&
                (receiverInfoType.Type ?? receiverInfoType.ConvertedType)?.GetNonNullableType() is NamedTypeSymbol receiver)
            {
                foreach (var method in GetAvailableMethodMembers(receiver, name))
                    AddIfNotPresent(method);
            }

            if (builder.Count > 0)
            {
                methods = builder.ToImmutable();
                return true;
            }
        }

        if (invocation.Expression is SimpleNameSyntax simple)
        {
            var name = simple.Identifier.ValueText;
            var hasValue = TryLookupVisibleValueSymbol(simple) is not null;
            // Imported factories and lexical functions precede constructor shorthand.
            // Probe declarations without forcing completion of the source namespace.
            using (Compilation.SuppressSourceNamespaceLookupDeclarationCompletion())
            {
                if (!hasValue && TryLookupAvailableFunctionDeclarations(simple, name, false, out var functions))
                {
                    methods = GetAvailableFunctionCandidates(simple, functions);
                    if (methods.Length > 0)
                        return true;
                }

                if (GetBinderForIncrementalSemanticQuery(invocation).LookupSymbol(name) is MethodSymbol)
                {
                    methods = ImmutableArray<MethodSymbol>.Empty;
                    return false;
                }
            }

            if (!hasValue)
            {
                if (TryResolveAvailableTypeExpression(simple, out var constructorType))
                    AddAvailableConstructors(constructorType, AddIfNotPresent);

                if (builder.Count == 0 && TryGetAvailableTargetTypeForUnionCaseInvocation(invocation, out var target) &&
                    target is not null && TryGetTargetTypedUnionCaseType(target, name, out var caseType))
                    AddIfNotPresent(ChooseUnionCaseConstructor(caseType, invocation.ArgumentList.Arguments.Count));

                if (builder.Count > 0)
                {
                    methods = builder.ToImmutable();
                    return true;
                }

                if (TryLookupAvailableFunctionDeclarations(simple, name, allowSourceDeclarationBinding, out var fallback))
                {
                    methods = GetAvailableFunctionCandidates(simple, fallback);
                    if (methods.Length > 0)
                        return true;
                }
            }
        }

        if (TryGetAvailableExtensionInvocationCandidates(invocation, out var extensionCandidates))
        {
            foreach (var extensionCandidate in extensionCandidates)
                AddIfNotPresent(extensionCandidate);

            methods = builder.ToImmutable();
            return methods.Length > 0;
        }

        if (TryGetAvailableSymbolInfo(invocation, out var invocationInfo))
            AddSymbolInfoCandidates(invocationInfo);

        if (TryGetAvailableSymbolInfo(invocation.Expression, out var expressionInfo))
            AddSymbolInfoCandidates(expressionInfo);

        if (invocation.Expression is GenericNameSyntax genericName &&
            !string.IsNullOrWhiteSpace(genericName.Identifier.ValueText))
        {
            var invocationName = genericName.Identifier.ValueText;
            var containingType = GetBinderForIncrementalSemanticQuery(invocation).ContainingSymbol switch
            {
                NamedTypeSymbol type => type,
                MethodSymbol method => method.ContainingType,
                _ => null
            };

            if (containingType is not null)
            {
                foreach (var method in containingType.GetMembers(invocationName).OfType<MethodSymbol>())
                    AddIfNotPresent(method);
            }
        }

        if (TryResolveAvailableCallableExpression(invocation.Expression, out var callableSymbol))
        {
            switch (callableSymbol)
            {
                case MethodSymbol method:
                    AddIfNotPresent(method);
                    break;
                case NamedTypeSymbol type:
                    AddAvailableConstructors(type, AddIfNotPresent);
                    break;
            }
        }

        if (builder.Count == 0 &&
            TryResolveAvailableTypeExpression(invocation.Expression, out var constructorExpressionType) &&
            constructorExpressionType?.GetNonNullableType() is NamedTypeSymbol expressionConstructorType)
        {
            AddAvailableConstructors(expressionConstructorType, AddIfNotPresent);
        }

        if (builder.Count == 0 &&
            TryGetAvailableTypeInfo(invocation.Expression, out var typeInfo) &&
            (typeInfo.Type ?? typeInfo.ConvertedType)?.GetNonNullableType() is NamedTypeSymbol expressionType)
        {
            if (expressionType.GetDelegateInvokeMethod() is { } invokeMethod)
                AddIfNotPresent(invokeMethod);

            AddInvokeCandidatesFromType(expressionType, AddIfNotPresent);
        }

        methods = builder.ToImmutable();
        return methods.Length > 0;
    }

    private ImmutableArray<MethodSymbol> GetAvailableFunctionCandidates(
        SimpleNameSyntax name, ImmutableArray<MethodSymbol> functions)
    {
        // Lookup already deduplicates by declaration identity. Distinct scopes can share an emitted signature.
        if (name is not GenericNameSyntax generic)
            return functions;

        var arguments = GetExplicitCandidateArguments(generic);
        if (arguments.Length == 0)
            return ImmutableArray<MethodSymbol>.Empty;

        var builder = ImmutableArray.CreateBuilder<MethodSymbol>();
        foreach (var method in functions)
        {
            if (method.TypeParameters.Length == arguments.Length)
                builder.Add(method.Construct(arguments));
        }

        return builder.ToImmutable();
    }

    private TypeSymbol[] GetExplicitCandidateArguments(GenericNameSyntax generic)
    {
        var types = ResolveAvailableTypeArguments(generic.TypeArgumentList);
        return !types.IsDefaultOrEmpty && types.Length == generic.TypeArgumentList.Arguments.Count
            ? types.ToArray()
            : Array.Empty<TypeSymbol>();
    }

    private static MethodSymbol? NormalizeAvailableInvocationCandidate(MethodSymbol method, TypeSymbol[] arguments)
    {
        if (method.MethodKind != MethodKind.Constructor)
            return arguments.Length > 0 && method.TypeParameters.Length == arguments.Length
                ? method.Construct(arguments) : null;

        if (method is SubstitutedMethodSymbol or ConstructedMethodSymbol ||
            method.ContainingType is ConstructedNamedTypeSymbol)
            return method;

        if (arguments.Length == 0 || method.ContainingType is not NamedTypeSymbol owner ||
            owner.TypeParameters.Length != arguments.Length ||
            owner.Construct(arguments) is not ConstructedNamedTypeSymbol constructed)
            return null;

        return new SubstitutedMethodSymbol(method.OriginalDefinition ?? method, constructed);
    }

    private static NamedTypeSymbol? GetAvailableNamedReceiver(SymbolInfo info)
    {
        if (GetNamedTypeFromAvailableSymbol(info.Symbol) is { } receiver)
            return receiver;

        if (!info.CandidateSymbols.IsDefaultOrEmpty)
        {
            foreach (var candidate in info.CandidateSymbols)
            {
                if (GetNamedTypeFromAvailableSymbol(candidate) is { } type)
                    return type;
            }
        }

        return null;
    }

    private static GenericNameSyntax? TryGetInvocationGenericName(ExpressionSyntax expression)
        => expression switch
        {
            GenericNameSyntax genericName => genericName,
            MemberAccessExpressionSyntax { Name: GenericNameSyntax genericName } => genericName,
            _ => null
        };

    private static NamedTypeSymbol? GetNamedTypeFromAvailableSymbol(Symbol? symbol)
        => symbol switch
        {
            NamedTypeSymbol type => type,
            AliasSymbol { UnderlyingSymbol: NamedTypeSymbol aliasedType } => aliasedType,
            _ => null
        };

    private void AddAvailableConstructors(NamedTypeSymbol type, Action<MethodSymbol?> addIfNotPresent)
    {
        if (type.TryGetUnion() is { } union)
        {
            foreach (var memberType in union.MemberTypes)
            {
                if (type.TryGetUnionCarrierConstructor(memberType, out var unionConstructor))
                    addIfNotPresent(unionConstructor);
            }

            foreach (var caseType in union.DeclaredCaseTypes)
            {
                if (type.TryGetUnionCarrierConstructor(caseType, out var unionConstructor))
                    addIfNotPresent(unionConstructor);
            }

            if (type.InstanceConstructors.IsDefaultOrEmpty)
                AddAvailableStandardUnionConstructors(type, addIfNotPresent);
        }

        AddAvailableImplicitDefaultConstructor(type);

        foreach (var constructor in type.InstanceConstructors)
            addIfNotPresent(constructor);
    }

    private static void AddInvokeCandidatesFromType(NamedTypeSymbol type, Action<MethodSymbol?> addIfNotPresent)
    {
        foreach (var invokeCandidate in type.GetMembers("Invoke").OfType<MethodSymbol>())
        {
            if (!invokeCandidate.IsStatic)
                addIfNotPresent(invokeCandidate);
        }
    }
}
