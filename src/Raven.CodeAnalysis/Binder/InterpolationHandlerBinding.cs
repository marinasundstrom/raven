using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface InterpolationHandlerServices : StringInterpolationServices
{
    Binder Scope { get; }
    LocalSymbol Temp(string name, TypeSymbol type, SyntaxNode syntax);
}

internal static class InterpolationHandlerBinding
{
    // Forwarding is needed only while assembling the call. Keep it off ordinary
    // block nodes and let speculative arguments fall out of scope with their keys.
    private static readonly ConditionalWeakTable<BoundBlockExpression, LocalSymbol> s_handlerReceivers = new();

    internal static BoundExpression PrepareReceiver(BoundExpression expression)
    {
        if (expression is not BoundInvocationExpression call || (call.Method.IsStatic && call.ExtensionReceiver is null))
            return expression;

        var receiver = call.ExtensionReceiver ?? call.Receiver;
        List<BoundStatement>? statements = null;
        foreach (var argument in call.Arguments)
        {
            if (argument is not BoundBlockExpression block || !s_handlerReceivers.TryGetValue(block, out var local))
                continue;
            receiver ??= new BoundSelfExpression(call.Method.ContainingType ?? local.Type);
            (statements ??= []).Add(Declare(local, receiver));
            receiver = new BoundLocalAccess(local);
        }
        if (statements is null)
            return call;
        var invocation = call.ExtensionReceiver is null
            ? new BoundInvocationExpression(call.Method, call.Arguments, receiver, requiresReceiverAddress: call.RequiresReceiverAddress)
            : new BoundInvocationExpression(call.Method, call.Arguments, call.Receiver, receiver, call.RequiresReceiverAddress);
        statements.Add(new BoundExpressionStatement(invocation));
        return new BoundBlockExpression(statements, call.Type ?? call.Method.ReturnType);
    }

    private static BoundStatement Declare(LocalSymbol local, BoundExpression? initializer) =>
        new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, initializer)]);

    internal static BoundExpression Bind(InterpolationHandlerServices host, NamedTypeSymbol type, InterpolatedStringExpressionSyntax syntax,
        ImmutableArray<ParameterSymbol> parameters, BoundExpression[] converted, int index)
    {
        var parameter = parameters[index];
        var scope = host.Scope;
        var integer = host.Compilation.GetSpecialType(SpecialType.System_Int32);
        var boolean = host.Compilation.GetSpecialType(SpecialType.System_Boolean);
        var text = host.Compilation.GetSpecialType(SpecialType.System_String);
        BoundExpression Number(int value) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, integer);
        BoundExpression Text(string value) => new BoundLiteralExpression(BoundLiteralExpressionKind.StringLiteral, value, text);
        var parts = InterpolationParts.Read(syntax).ToArray();
        var length = 0;
        var holes = 0;
        foreach (var part in parts)
        {
            length += part.Text?.Length ?? 0;
            if (part.Content is InterpolationSyntax)
                holes++;
        }
        var arguments = new List<BoundArgument>
        {
            new(Number(length), RefKind.None, null),
            new(Number(holes), RefKind.None, null)
        };
        LocalSymbol? receiverLocal = null;
        foreach (var attribute in parameter.GetAttributes())
        {
            if (attribute.AttributeClass.ToFullyQualifiedMetadataName() !=
                "System.Runtime.CompilerServices.InterpolatedStringHandlerArgumentAttribute")
                continue;

            foreach (var value in ForwardedValues(attribute))
            {
                if (value.Value is not string name)
                    return Invalid("Invalid handler argument name");
                LocalSymbol local;
                if (ReceiverType(parameter, parameters, name) is { } receiverType)
                {
                    local = receiverLocal ??= host.Temp("handlerReceiver", receiverType, syntax);
                }
                else
                {
                    var position = 0;
                    while (position < index && parameters[position].Name != name)
                        position++;
                    if (position == index || parameters[position].RefKind != RefKind.None)
                        return Invalid($"Handler argument '{name}' must identify an earlier by-value argument or a reference-type receiver");
                    local = host.Temp("handlerArgument", parameters[position].Type, syntax);
                    converted[position] = new BoundBlockExpression([
                        Declare(local, converted[position]), new BoundExpressionStatement(new BoundLocalAccess(local))
                    ], local.Type, introduceILScope: false);
                }
                arguments.Add(new(new BoundLocalAccess(local), RefKind.None, null));
            }
            break;
        }

        var constructors = type.Constructors.Where(m => !m.IsStatic && m.DeclaredAccessibility == Accessibility.Public).ToArray();
        var enabled = host.Temp("handlerEnabled", boolean, syntax);
        arguments.Add(new(new BoundAddressOfExpression(new BoundLocalAccess(enabled)), RefKind.Out, null));
        var inputs = arguments.ToArray();
        var constructor = Resolve(constructors, inputs);
        var guarded = constructor.Success;
        if (!guarded && !constructor.IsAmbiguous)
        {
            arguments.RemoveAt(arguments.Count - 1);
            inputs = arguments.ToArray();
            constructor = Resolve(constructors, inputs);
        }
        if (!constructor.Success)
            return Missing(".ctor", arguments.Count);
        var method = constructor.Method!;
        var handler = host.Temp("interpolationHandler", type, syntax);
        var statements = new List<BoundStatement>();
        if (guarded)
            statements.Add(Declare(enabled, null));
        statements.Add(Declare(handler, new BoundObjectCreationExpression(method,
            host.Arguments(method, inputs, syntax))));
        var calls = new List<BoundExpression>(parts.Length);
        var returnsBool = false;
        foreach (var part in parts)
        {
            arguments.Clear();
            string member;
            if (part.Content is InterpolationSyntax hole)
            {
                member = "AppendFormatted";
                arguments.Add(new(host.Operand(hole.Expression, null), RefKind.None, null));
                if (hole.AlignmentExpression is { } width)
                {
                    if (!host.Constant(host.Operand(width, null), width, out var constant) || constant is not int alignment)
                        return Invalid("Handler alignment must be a constant integer");
                    arguments.Add(new(Number(alignment), RefKind.None, "alignment"));
                }
                if (hole.FormatClauseToken.Text is { Length: > 0 } format)
                    arguments.Add(new(Text(format[1..]), RefKind.None, "format"));
            }
            else
            {
                member = "AppendLiteral";
                arguments.Add(new(Text(part.Text!), RefKind.None, null));
            }
            var methods = new SymbolQuery(member, type, IsStatic: false).LookupMethods(scope)
                .Where(m => !m.IsStatic && m.DeclaredAccessibility == Accessibility.Public);
            inputs = arguments.ToArray();
            var resolution = Resolve(methods, inputs);
            if (!resolution.Success)
                return Missing(member, arguments.Count);
            method = resolution.Method!;
            var isBool = method.ReturnType.SpecialType == SpecialType.System_Boolean;
            if ((!isBool && method.ReturnType.SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit)) ||
                (calls.Count != 0 && returnsBool != isBool))
                return Invalid("Handler append methods must consistently return void or Boolean");
            returnsBool = isBool;
            calls.Add(new BoundInvocationExpression(method, host.Arguments(method, inputs, syntax),
                new BoundLocalAccess(handler)));
        }
        var body = AppendBody(calls, returnsBool);
        statements.Add(guarded ? new BoundIfStatement(new BoundLocalAccess(enabled), body) : body);
        statements.Add(new BoundExpressionStatement(new BoundLocalAccess(handler)));
        var block = new BoundBlockExpression(statements, type);
        if (receiverLocal is not null)
            s_handlerReceivers.Add(block, receiverLocal);
        return block;

        OverloadResolutionResult Resolve(IEnumerable<MethodSymbol> candidates, BoundArgument[] args) =>
            OverloadResolver.ResolveOverload(candidates, args, host.Compilation, binder: scope, callSyntax: syntax);

        BoundExpression Missing(string member, int count)
        {
            host.Diagnostics.ReportNoOverloadForMethod("method", type.Name + "." + member, count, syntax.GetLocation());
            return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.ArgumentBindingFailed);
        }

        BoundExpression Invalid(string message)
        {
            host.Diagnostics.ReportInvalidExpressionTerm(message, syntax.GetLocation());
            return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.ArgumentBindingFailed);
        }
    }

    private static TypeSymbol? ReceiverType(ParameterSymbol parameter, ImmutableArray<ParameterSymbol> parameters, string name)
    {
        if (parameter.ContainingSymbol is not MethodSymbol owner)
            return null;
        if (name.Length == 0 && !owner.IsStatic && owner.MethodKind == MethodKind.Ordinary &&
            owner.ContainingType is { IsReferenceType: true } containing)
            return containing;
        if (owner.IsExtensionMethod && owner.Parameters[0] is { RefKind: RefKind.None } first &&
            name == first.Name && !parameters.Contains(first))
            return first.Type;
        return null;
    }

    private static BoundStatement AppendBody(List<BoundExpression> calls, bool returnsBool)
    {
        if (!returnsBool)
            return new BoundBlockStatement(calls.Select(static call => new BoundExpressionStatement(call)));

        BoundStatement body = new BoundExpressionStatement(calls[^1]);
        for (var i = calls.Count - 2; i >= 0; i--)
            body = new BoundIfStatement(calls[i], body);
        return body;
    }

    private static IEnumerable<TypedConstant> ForwardedValues(AttributeData attribute)
    {
        foreach (var argument in attribute.ConstructorArguments)
        {
            if (argument.Kind == TypedConstantKind.Array)
            {
                foreach (var item in argument.Values)
                    yield return item;
            }
            else
                yield return argument;
        }
    }
}
