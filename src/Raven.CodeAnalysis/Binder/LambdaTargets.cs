using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal interface LambdaTargetServices : LambdaCandidateServices
{
    BoundExpression ProbeMember(ExpressionSyntax expression);
    ImmutableArray<MethodSymbol> LookupAccessible(IdentifierNameSyntax identifier);
}

internal sealed class LambdaTargets(LambdaTargetServices host)
{
    // Replayed syntax can have a different red node for the same source location.
    private readonly record struct Key(SyntaxTree? Tree, SyntaxKind Kind, TextSpan Span)
    {
        internal static Key From(FunctionExpressionSyntax syntax) => new(syntax.SyntaxTree, syntax.Kind, syntax.Span);
    }

    private readonly Dictionary<Key, ImmutableArray<NamedTypeSymbol>> _targets = new();

    internal void Set(FunctionExpressionSyntax syntax, ImmutableArray<NamedTypeSymbol> targets) =>
        Store(Key.From(syntax), targets);

    private void Store(Key key, ImmutableArray<NamedTypeSymbol> targets)
    {
        if (targets.IsDefaultOrEmpty)
            _targets.Remove(key);
        else
            _targets[key] = targets;
    }

    internal void Record(FunctionExpressionSyntax syntax, ImmutableArray<MethodSymbol> methods,
        int index, bool extension, TypeSymbol? receiver, bool pipe, Dictionary<TypeParameterSymbol, TypeSymbol>? inferred)
    {
        var key = Key.From(syntax);
        var existing = _targets.GetValueOrDefault(key, ImmutableArray<NamedTypeSymbol>.Empty);
        Store(key, LambdaCandidates.Collect(host, methods, index, extension, receiver, pipe, inferred, existing));
    }

    internal ImmutableArray<NamedTypeSymbol> Candidates(FunctionExpressionSyntax syntax)
    {
        var key = Key.From(syntax);
        if (_targets.TryGetValue(key, out var existing))
            return existing;

        if (syntax.Parent is not ArgumentSyntax { Parent: ArgumentListSyntax { Parent: InvocationExpressionSyntax invocation } list } argument)
            return [];

        var arguments = list.Arguments;
        var count = arguments.Count;
        var index = 0;
        while (index < count && arguments[index] != argument)
            index++;

        ImmutableArray<MethodSymbol> methods;
        var extension = false;
        TypeSymbol? receiver = null;
        switch (invocation.Expression)
        {
            case IdentifierNameSyntax identifier:
                methods = LambdaCandidates.Filter(host, host.LookupAccessible(identifier), index, syntax, false, count);
                break;
            case MemberAccessExpressionSyntax or MemberBindingExpressionSyntax:
                switch (host.ProbeMember(invocation.Expression))
                {
                    case BoundMethodGroupExpression group:
                        extension = group.Receiver is not null && group.Methods.All(static method => method.IsExtensionMethod);
                        if (extension)
                            receiver = group.Receiver?.Type;
                        methods = LambdaCandidates.Filter(host, group.Methods, index, syntax, extension, count);
                        break;
                    case BoundMemberAccessExpression { Receiver: var instance, Member: MethodSymbol method }:
                        extension = instance is not null && OverloadArgumentMapper.IsExtensionReceiver(instance);
                        if (extension)
                            receiver = instance?.Type;
                        methods = [method];
                        break;
                    default:
                        return [];
                }
                break;
            default:
                return [];
        }

        var targets = LambdaCandidates.Collect(host, methods, index, extension, receiver, false, null, []);
        if (!targets.IsDefaultOrEmpty)
            _targets[key] = targets;
        return targets;
    }
}
