using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class InstanceReceiverBinding
{
    internal static BoundExpression? Self(Binder scope)
    {
        if (scope.ContainingSymbol is not MethodSymbol method)
            return null;

        if (method.IsStatic && method.IsExtensionMethod && !method.Parameters.IsDefaultOrEmpty)
            return new BoundParameterAccess(method.Parameters[0]);

        return Instance(scope, method)?.ContainingType is { } type ? new BoundSelfExpression(type) : null;
    }

    internal static BoundExpression? Base(Binder scope)
        => scope.ContainingSymbol is MethodSymbol
        {
            IsStatic: false,
            ContainingType: { TypeKind: not TypeKind.Interface, BaseType: { } parent }
        } ? new BoundBaseExpression(parent) : null;

    internal static BoundExpression? MethodGroup(Binder scope, ImmutableArray<MethodSymbol> methods)
    {
        foreach (var method in methods)
        {
            if (!RequiresInstance(method))
                continue;

            var error = scope.Compilation.ErrorTypeSymbol;
            return Instance(scope, scope.ContainingSymbol as MethodSymbol) is { } owner
                ? new BoundSelfExpression(owner.ContainingType ?? error)
                : new BoundErrorExpression(error, reason: BoundExpressionReason.NotFound);
        }
        return null;
    }

    internal static bool MissingReceiver(Binder scope, MethodSymbol method)
        => RequiresInstance(method) && Instance(scope, scope.ContainingSymbol as MethodSymbol) is null;

    // Local functions and lambdas do not take an implicit receiver at the call site.
    private static bool RequiresInstance(MethodSymbol method)
        => !method.IsStatic && method.ContainingSymbol is NamedTypeSymbol;

    private static FunctionStatementSyntax? LocalDeclaration(MethodSymbol method)
    {
        var declarations = method.DeclaringSyntaxReferences;
        return !declarations.IsDefaultOrEmpty &&
            declarations[0].GetSyntax() is FunctionStatementSyntax { Parent: not GlobalStatementSyntax } local
            ? local : null;
    }

    private static MethodSymbol? Instance(Binder scope, MethodSymbol? method)
    {
        if (method is null || !method.IsStatic)
            return method;
        if (method is not LambdaSymbol && LocalDeclaration(method) is null)
            return null;

        // A local function can be lowered as static without declaring a capture boundary.
        for (var binder = scope.ParentBinder; binder is not null; binder = binder.ParentBinder)
        {
            if (binder.ContainingSymbol is not MethodSymbol candidate || candidate is LambdaSymbol)
                continue;
            var local = LocalDeclaration(candidate);
            if (local is null)
                return candidate.IsStatic ? null : candidate;
            if (local.Modifiers.Any(static token => token.Kind == SyntaxKind.StaticKeyword))
                return null;
        }
        return null;
    }

    internal static BoundExpression? Member(Binder scope, string name, bool allowEventAccess)
    {
        var type = Instance(scope, scope.ContainingSymbol as MethodSymbol)?.ContainingType;
        if (type is null || type.TypeKind == TypeKind.Error)
            return null;

        // Search derived types first. Preserve field, property, then event priority at each level.
        for (var current = type; current is not null; current = current.BaseType)
        {
            FieldSymbol? field = null;
            PropertySymbol? property = null;
            EventSymbol? @event = null;
            foreach (var member in current.GetMembers(name))
            {
                if (member.IsStatic || SymbolQuery.IsExplicitInterfaceImplementation(member))
                    continue;

                switch (member)
                {
                    case FieldSymbol storage:
                        field = storage;
                        break;
                    case PropertySymbol value:
                        property ??= value;
                        break;
                    case EventSymbol handler when allowEventAccess:
                        @event ??= handler;
                        break;
                }
                if (field is not null)
                    break;
            }

            if (field is not null && scope.IsSymbolAccessible(field))
                return new BoundFieldAccess(new BoundSelfExpression(type), field);
            if (property is not null && scope.IsSymbolAccessible(property))
                return new BoundMemberAccessExpression(new BoundSelfExpression(type), property);
            if (@event is not null && scope.IsSymbolAccessible(@event))
                return new BoundMemberAccessExpression(new BoundSelfExpression(type), @event);
        }
        return null;
    }
}
