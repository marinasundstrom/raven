using System;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal static class MemberCandidates
{
    internal static ImmutableArray<T> Accessible<T>(Binder scope, ImmutableArray<T> members) where T : Symbol
    {
        if (members.IsDefaultOrEmpty)
            return members;

        for (var i = 0; i < members.Length; i++)
        {
            if (scope.IsSymbolAccessible(members[i]))
                continue;

            if (members.Length == 1)
                return ImmutableArray<T>.Empty;

            var visible = ImmutableArray.CreateBuilder<T>(members.Length - 1);
            visible.AddRange(members, i);
            for (var j = i + 1; j < members.Length; j++)
            {
                if (scope.IsSymbolAccessible(members[j]))
                    visible.Add(members[j]);
            }
            return visible.DrainToImmutable();
        }
        return members;
    }

    internal static BoundMethodGroupExpression Create(Compilation compilation, BoundExpression? receiver, ImmutableArray<MethodSymbol> methods)
    {
        var factory = !methods.IsDefaultOrEmpty && methods.Length == 1 ? DelegateFactory(compilation, methods[0]) : null;
        return new BoundMethodGroupExpression(receiver, methods, compilation.ErrorTypeSymbol, factory);
    }

    private static Func<TypeSymbol?> DelegateFactory(Compilation compilation, MethodSymbol method)
        => () => compilation.GetMethodReferenceDelegate(method);
}
