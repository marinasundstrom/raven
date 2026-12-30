namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected (MethodSymbol? Advance, MethodSymbol? Current, MethodSymbol? Dispose) ResolveEnumeratorMembers(
        TypeSymbol type, bool asynchronous)
    {
        if (type is not NamedTypeSymbol cursor)
            return default;

        var advance = FindAdvance(cursor, asynchronous);
        var current = FindCurrent(cursor);
        if (advance is not null && current is not null)
            return (advance, current, asynchronous ? FindAsyncDispose(cursor) : null);

        foreach (var contract in cursor.AllInterfaces)
        {
            advance = FindAdvance(contract, asynchronous);
            if (advance is null)
                continue;

            // IEnumerator<T> supplies a typed Current while IEnumerator supplies MoveNext.
            var getter = current ?? FindCurrent(contract);
            if (getter is not null)
                return (advance, getter, asynchronous ? FindAsyncDispose(cursor) : null);
        }
        return default;
    }

    private bool IsCallableEnumeratorMember(MethodSymbol method)
        => !method.IsStatic && !method.IsGenericMethod && method.Parameters.IsEmpty && IsSymbolAccessible(method);

    private MethodSymbol? FindAdvance(NamedTypeSymbol cursor, bool asynchronous)
    {
        foreach (var member in cursor.GetMembers(asynchronous ? "MoveNextAsync" : "MoveNext"))
        {
            if (member is not MethodSymbol method || !IsCallableEnumeratorMember(method))
                continue;
            if (asynchronous ? IsAsyncMoveNextReturnType(method.ReturnType) :
                method.ReturnType.SpecialType == SpecialType.System_Boolean)
                return method;
        }
        return null;
    }

    protected bool IsAsyncMoveNextReturnType(TypeSymbol returnType)
        => AwaitablePattern.TryFind(returnType, IsSymbolAccessible, out var awaitable, out _, out _) &&
            awaitable.GetResultMethod.ReturnType.SpecialType == SpecialType.System_Boolean;

    private MethodSymbol? FindCurrent(NamedTypeSymbol cursor)
    {
        MethodSymbol? fallback = null;
        foreach (var member in cursor.GetMembers("Current"))
        {
            if (member is not PropertySymbol { IsStatic: false, GetMethod: { } getter } property ||
                !IsCallableEnumeratorMember(getter) || !IsSymbolAccessible(property))
                continue;
            if (getter.ReturnType.SpecialType != SpecialType.System_Object)
                return getter;
            fallback ??= getter;
        }
        return fallback;
    }

    private MethodSymbol? FindAsyncDispose(NamedTypeSymbol cursor)
    {
        if (FindDeclaredAsyncDispose(cursor) is { } own)
            return own;
        foreach (var contract in cursor.AllInterfaces)
        {
            if (FindDeclaredAsyncDispose(contract) is { } inherited)
                return inherited;
        }
        return null;
    }

    private MethodSymbol? FindDeclaredAsyncDispose(NamedTypeSymbol type)
    {
        foreach (var member in type.GetMembers("DisposeAsync"))
        {
            if (member is MethodSymbol method && IsCallableEnumeratorMember(method) &&
                AwaitablePattern.TryFind(method.ReturnType, IsSymbolAccessible, out _, out _, out _))
                return method;
        }
        return null;
    }
}
