using System;
using System.Diagnostics.CodeAnalysis;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Symbols;

internal static partial class EntryPointSignature
{
    public static bool Matches(MethodSymbol method, EntryPointServices services)
    {
        if (method.Name != EntryPointName || !method.IsStatic || method.IsGenericMethod)
            return false;

        if (!method.TypeParameters.IsDefaultOrEmpty)
            return false;

        if (!HasValidReturnType(method.ReturnType, services))
            return false;

        return HasValidParameters(method.Parameters, services);
    }

    public static bool HasValidReturnType(TypeSymbol returnType, EntryPointServices services)
    {
        if (returnType.SpecialType is SpecialType.System_Int32 or SpecialType.System_Void or SpecialType.System_Unit)
            return true;

        if (services.UsesTargetEntryPoint)
            return HasTargetReturnType(returnType, services);

        var taskType = services.GetTypeByMetadataName("System.Threading.Tasks.Task");

        if (returnType is NamedTypeSymbol namedReturn && IsTaskType(namedReturn, taskType))
            return true;

        if (returnType is NamedTypeSymbol named && !named.IsUnboundGenericType && named.Arity == 1)
        {
            var taskOfT = services.GetTypeByMetadataName("System.Threading.Tasks.Task`1");

            if (IsTaskOfT(named, taskOfT))
            {
                var intType = services.GetSpecialType(SpecialType.System_Int32);
                if (!named.TypeArguments.IsDefaultOrEmpty && SymbolEqualityComparer.Default.Equals(named.TypeArguments[0], intType))
                    return true;

                if (!named.TypeArguments.IsDefaultOrEmpty &&
                    TryGetResultType(named.TypeArguments[0], out _, out var okType, out _) &&
                    IsSupportedResultOkType(okType))
                {
                    return true;
                }
            }
        }

        if (TryGetResultType(returnType, out _, out var directOkType, out _) &&
            IsSupportedResultOkType(directOkType))
            return true;

        return false;
    }

    private static bool HasTargetReturnType(TypeSymbol type, EntryPointServices services)
    {
        if (type is NamedTypeSymbol { Arity: 1, IsUnboundGenericType: false } task &&
            SymbolEqualityComparer.Default.Equals(task.OriginalDefinition,
                services.GetSpecialType(SpecialType.System_Threading_Tasks_Task_T)))
            type = task.TypeArguments[0];

        if (type.SpecialType is SpecialType.System_Int32 or SpecialType.System_Unit or SpecialType.System_Void)
            return true;

        return TryGetResultType(type, out _, out var okType, out _) &&
            okType?.SpecialType is SpecialType.System_Int32 or SpecialType.System_Unit or SpecialType.System_Void;
    }

    public static bool IsAsyncReturnType(TypeSymbol returnType, EntryPointServices services, out bool returnsInt)
    {
        returnsInt = false;

        var taskType = services.GetTypeByMetadataName("System.Threading.Tasks.Task");

        if (returnType is NamedTypeSymbol namedReturn && IsTaskType(namedReturn, taskType))
            return true;

        if (returnType is NamedTypeSymbol named && !named.IsUnboundGenericType && named.Arity == 1)
        {
            var taskOfT = services.GetTypeByMetadataName("System.Threading.Tasks.Task`1");

            if (IsTaskOfT(named, taskOfT))
            {
                var intType = services.GetSpecialType(SpecialType.System_Int32);
                if (!named.TypeArguments.IsDefaultOrEmpty && SymbolEqualityComparer.Default.Equals(named.TypeArguments[0], intType))
                {
                    returnsInt = true;
                    return true;
                }

                if (!named.TypeArguments.IsDefaultOrEmpty &&
                    TryGetResultType(named.TypeArguments[0], out _, out var okType, out _))
                {
                    if (IsSupportedResultOkType(okType))
                    {
                        returnsInt = okType?.SpecialType == SpecialType.System_Int32;
                        return true;
                    }
                }
            }
        }

        return false;
    }

    public static bool IsRuntimeAsyncEntryPointReturnType(TypeSymbol returnType, EntryPointServices services, out bool returnsInt)
    {
        returnsInt = false;

        var taskType = services.GetTypeByMetadataName("System.Threading.Tasks.Task");

        if (returnType is NamedTypeSymbol namedReturn && IsTaskType(namedReturn, taskType))
            return true;

        if (returnType is NamedTypeSymbol named && !named.IsUnboundGenericType && named.Arity == 1)
        {
            var taskOfT = services.GetTypeByMetadataName("System.Threading.Tasks.Task`1");

            if (IsTaskOfT(named, taskOfT))
            {
                var intType = services.GetSpecialType(SpecialType.System_Int32);
                if (!named.TypeArguments.IsDefaultOrEmpty && SymbolEqualityComparer.Default.Equals(named.TypeArguments[0], intType))
                {
                    returnsInt = true;
                    return true;
                }
            }
        }

        return false;
    }

    public static bool HasValidParameters(ImmutableArray<ParameterSymbol> parameters, EntryPointServices services)
    {
        if (parameters.Length == 0)
            return true;

        if (parameters.Length > 1)
            return false;

        var parameter = parameters[0];

        if (parameter.RefKind != RefKind.None)
            return false;

        if (parameter.Type is not ArrayTypeSymbol { IsSZArray: true } arrayType)
            return false;

        var stringType = services.GetSpecialType(SpecialType.System_String);
        return SymbolEqualityComparer.Default.Equals(arrayType.ElementType, stringType);
    }

    public static TypeSymbol ResolveReturnType(EntryPointServices services, bool returnsInt)
    {
        return returnsInt
            ? services.GetSpecialType(SpecialType.System_Int32)
            : services.GetSpecialType(SpecialType.System_Unit);
    }

    public static TypeSymbol ResolveBridgeReturnType(EntryPointServices services, TypeSymbol returnType)
    {
        if (TryGetResultPayloadTypes(returnType, out _, out _, out _))
        {
            return services.GetSpecialType(SpecialType.System_Int32);
        }

        if (returnType.SpecialType == SpecialType.System_Int32)
            return services.GetSpecialType(SpecialType.System_Int32);

        if (IsAsyncReturnType(returnType, services, out var returnsInt))
            return ResolveReturnType(services, returnsInt);

        return services.GetSpecialType(SpecialType.System_Unit);
    }

    public static TypeSymbol ResolveAsyncReturnType(EntryPointServices services, bool returnsInt)
    {
        if (returnsInt && services.GetTypeByMetadataName("System.Threading.Tasks.Task`1") is NamedTypeSymbol taskOfT)
        {
            var intType = services.GetSpecialType(SpecialType.System_Int32);
            if (intType.TypeKind != TypeKind.Error)
                return taskOfT.Construct(intType);
        }

        if (services.GetTypeByMetadataName("System.Threading.Tasks.Task") is { } taskType)
            return taskType;

        return services.GetSpecialType(SpecialType.System_Unit);
    }

    public static TypeSymbol CreateStringArrayType(EntryPointServices services) =>
        services.CreateArrayTypeSymbol(services.GetSpecialType(SpecialType.System_String));

    public static bool RequiresEntryPointBridge(TypeSymbol returnType, EntryPointServices services)
    {
        if (services.UsesTargetEntryPoint)
            return false;

        return IsAsyncReturnType(returnType, services, out _) ||
            TryGetResultPayloadTypes(returnType, out _, out _, out _);
    }

    public static bool TryGetResultPayloadTypes(
        TypeSymbol returnType,
        [NotNullWhen(true)] out TypeSymbol? okType,
        [NotNullWhen(true)] out TypeSymbol? errorType,
        out bool asyncWrapped)
    {
        okType = null;
        errorType = null;
        asyncWrapped = false;

        if (TryGetResultType(returnType, out _, out okType, out errorType))
            return true;

        if (returnType is NamedTypeSymbol named &&
            !named.IsUnboundGenericType &&
            named.Arity == 1 &&
            IsTaskOfT(named, taskOfT: null) &&
            !named.TypeArguments.IsDefaultOrEmpty &&
            TryGetResultType(named.TypeArguments[0], out _, out okType, out errorType))
        {
            asyncWrapped = true;
            return true;
        }

        return false;
    }

    private static bool IsTaskType(NamedTypeSymbol namedReturn, NamedTypeSymbol? taskType)
    {
        if (taskType is not null && SymbolEqualityComparer.Default.Equals(namedReturn, taskType))
            return true;

        return namedReturn.MetadataName == "Task"
            && IsInNamespace(namedReturn.ContainingNamespace, "System.Threading.Tasks");
    }

    private static bool IsTaskOfT(NamedTypeSymbol named, NamedTypeSymbol? taskOfT)
    {
        var definition = named.OriginalDefinition as NamedTypeSymbol ?? named;
        if (taskOfT is not null && SymbolEqualityComparer.Default.Equals(definition, taskOfT))
            return true;

        return definition.MetadataName == "Task`1"
            && IsInNamespace(definition.ContainingNamespace, "System.Threading.Tasks");
    }

    private static bool TryGetResultType(
        TypeSymbol type,
        [NotNullWhen(true)] out NamedTypeSymbol? resultType,
        [NotNullWhen(true)] out TypeSymbol? okType,
        [NotNullWhen(true)] out TypeSymbol? errorType)
    {
        resultType = null;
        okType = null;
        errorType = null;

        type = type.UnwrapLiteralType() ?? type;

        if (type is not NamedTypeSymbol named ||
            named.IsUnboundGenericType ||
            named.Arity != 2 ||
            !string.Equals(named.Name, "Result", StringComparison.Ordinal) ||
            named.TypeArguments.Length != 2)
        {
            return false;
        }

        resultType = named;
        okType = named.TypeArguments[0];
        errorType = named.TypeArguments[1];
        return true;
    }

    private static bool IsSupportedResultOkType(TypeSymbol? okType)
    {
        return okType?.SpecialType is SpecialType.System_Int32 or SpecialType.System_Unit;
    }

    private static bool IsInNamespace(NamespaceSymbol? namespaceSymbol, string qualifiedNamespace)
    {
        if (namespaceSymbol is null)
            return false;

        var remaining = qualifiedNamespace;

        while (!namespaceSymbol.IsGlobalNamespace)
        {
            var lastDot = remaining.LastIndexOf('.');
            var segment = lastDot >= 0 ? remaining[(lastDot + 1)..] : remaining;

            if (!string.Equals(namespaceSymbol.Name, segment, StringComparison.Ordinal))
                return false;

            if (lastDot < 0)
                return namespaceSymbol.ContainingNamespace?.IsGlobalNamespace == true;

            remaining = remaining[..lastDot];
            if (namespaceSymbol.ContainingNamespace is not { } containingNamespace)
                return false;

            namespaceSymbol = containingNamespace;
        }

        return false;
    }
}
