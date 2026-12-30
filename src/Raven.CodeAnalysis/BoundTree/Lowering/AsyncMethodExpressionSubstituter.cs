using System;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

// Generated visitors preserve payload locals and node flags while dispatching
// each type, method and property through these substitution hooks.
internal sealed class AsyncMethodExpressionSubstituter(SynthesizedAsyncStateMachineTypeSymbol machine) : BoundTreeRewriter
{
    internal BoundExpression Substitute(BoundExpression expression) => VisitExpression(expression) ?? expression;

    public override TypeSymbol VisitType(TypeSymbol type) => machine.SubstituteStateMachineTypeParameters(type);

    public override MethodSymbol VisitMethod(MethodSymbol method) => machine.SubstituteStateMachineTypeParameters(method);

    public override PropertySymbol VisitProperty(PropertySymbol property) => machine.SubstituteStateMachineTypeParameters(property);

    public override BoundNode VisitInvocationExpression(BoundInvocationExpression node) => RewriteInvocation(this, node);

    // Check aliases before visiting. Rewriting the same receiver twice can
    // create distinct nodes or lower the same suspension point twice.
    internal static BoundInvocationExpression RewriteInvocation(BoundTreeRewriter visitor, BoundInvocationExpression node)
    {
        var method = visitor.VisitMethod(node.Method);
        var items = node.Arguments as BoundExpression[] ?? node.Arguments.ToArray();
        var receiver = node.Receiver;
        var extension = node.ExtensionReceiver;
        var source = extension ?? receiver;
        var arguments = items;
        var offset = 0;
        if (method.IsExtensionMethod && source is not null)
        {
            var full = items.Length > 0 && items.Length == method.Parameters.Length;
            var qualified = full && extension is null && receiver is BoundTypeExpression;
            var embedded = full && ReferenceEquals(items[0], source);
            if (!qualified && !embedded)
            {
                offset = 1;
                arguments = new BoundExpression[items.Length + 1];
                arguments[0] = visitor.VisitExpression(source) ?? source;
            }
            receiver = extension = null;
        }
        else
        {
            receiver = visitor.VisitExpression(receiver) ?? receiver;
            extension = ReferenceEquals(node.Receiver, extension) ? receiver : visitor.VisitExpression(extension) ?? extension;
        }

        for (var i = 0; i < items.Length; i++)
        {
            var value = visitor.VisitExpression(items[i]) ?? items[i];
            if (ReferenceEquals(arguments, items))
            {
                if (ReferenceEquals(value, items[i]))
                    continue;

                arguments = new BoundExpression[items.Length];
                Array.Copy(items, arguments, i);
            }
            arguments[i + offset] = value;
        }

        return node.Update(method, arguments, receiver, extension, node.RequiresReceiverAddress, node.IsConditionallyOmitted);
    }
}
