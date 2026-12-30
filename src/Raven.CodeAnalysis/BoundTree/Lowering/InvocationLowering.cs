using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Raven.CodeAnalysis;

internal interface InvocationLoweringServices
{
    TypeSymbol UnitType { get; }
    TypeSymbol ErrorType { get; }
    Symbol Owner { get; }
    ILoweringTraceSink? Trace { get; }
    LocalSymbol Temporary(string name, TypeSymbol type);
}

internal readonly struct InvocationLowering(BoundTreeRewriter visitor, InvocationLoweringServices services)
{
    internal BoundExpression Lower(BoundInvocationExpression node)
    {
        if (node.IsConditionallyOmitted)
            return new BoundUnitExpression(services.UnitType);

        var receiver = visitor.VisitExpression(node.Receiver);
        var method = node.Method;
        var prepend = method.IsExtensionMethod && node.ExtensionReceiver is not null;
        var arguments = VisitArguments(node.Arguments, prepend);
        var shared = node.ExtensionReceiver is not null && ReferenceEquals(node.ExtensionReceiver, node.Receiver);
        BoundExpression? extension = null;
        if (node.ExtensionReceiver is { } original)
            extension = shared ? receiver : visitor.VisitExpression(original);

        if (prepend && extension is not null)
        {
            arguments[0] = extension;
            if (services.Trace is { } trace)
            {
                var types = ImmutableArray.CreateBuilder<TypeSymbol>(arguments.Length);
                foreach (var argument in arguments)
                    types.Add(argument.Type ?? services.ErrorType);

                trace.RecordExtensionInvocation(new ExtensionInvocationLoweringTrace(
                    services.Owner, method, types[0], shared, types.MoveToImmutable()));
            }
            receiver = extension = null;
        }
        else if (prepend)
        {
            arguments = arguments[1..];
        }
        else if (method.IsExtensionMethod && node.ExtensionReceiver is null && receiver is BoundTypeExpression &&
            arguments.Length > 0 && arguments.Length == method.Parameters.Length)
        {
            receiver = null;
        }

        if (receiver is not BoundBlockExpression && !NeedsHoisting(arguments))
            return new BoundInvocationExpression(method, arguments, receiver, extension, node.RequiresReceiverAddress);

        var statements = new List<BoundStatement>(arguments.Length + 2);
        if (receiver is not null && !(method.IsStatic && receiver is BoundTypeExpression))
            receiver = Hoist(receiver, "callReceiver", statements);

        for (var i = 0; i < arguments.Length; i++)
            arguments[i] = Hoist(arguments[i], $"callArg{i}", statements);

        statements.Add(new BoundExpressionStatement(
            new BoundInvocationExpression(method, arguments, receiver, null, node.RequiresReceiverAddress)));
        return new BoundBlockExpression(statements, services.UnitType);
    }

    private BoundExpression[] VisitArguments(IEnumerable<BoundExpression> source, bool prepend)
    {
        var index = prepend ? 1 : 0;
        if (source.TryGetNonEnumeratedCount(out var count))
        {
            var result = new BoundExpression[count + index];
            foreach (var argument in source)
                result[index++] = visitor.VisitExpression(argument)!;
            return result;
        }

        var values = new List<BoundExpression>();
        foreach (var argument in source)
            values.Add(visitor.VisitExpression(argument)!);
        var arguments = new BoundExpression[values.Count + index];
        values.CopyTo(arguments, index);
        return arguments;
    }

    private static bool NeedsHoisting(BoundExpression[] arguments)
    {
        foreach (var argument in arguments)
            if (argument is BoundBlockExpression || BoundNodeFacts.RequiresEmptyStack(argument))
                return true;
        return false;
    }

    private BoundExpression Hoist(BoundExpression expression, string name, List<BoundStatement> statements)
    {
        // A null literal needs no evaluation and loses its target type in an object temporary.
        if (expression is BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral })
            return expression;

        var local = services.Temporary(name, expression.Type ?? services.ErrorType);
        statements.Add(new BoundLocalDeclarationStatement(
            ImmutableArray.Create(new BoundVariableDeclarator(local, expression))));
        return new BoundLocalAccess(local);
    }
}
