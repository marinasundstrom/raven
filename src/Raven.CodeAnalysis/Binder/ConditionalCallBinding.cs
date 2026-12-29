using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class ConditionalCallBinding
{
    internal static BoundExpression Apply(InterpolationHandlerServices host, BoundExpression expression, SyntaxNode syntax)
    {
        if (expression is BoundConditionalAccessExpression access)
            return access.Update(access.Receiver, Apply(host, access.WhenNotNull, syntax), access.Type ?? host.ErrorType);
        if (expression is not BoundInvocationExpression call)
            return expression;

        var tree = syntax.SyntaxTree ?? host.Scope.SemanticModel?.SyntaxTree;
        if (ConditionalAttributeFacts.IsOmitted(call.Method, tree?.Options.PreprocessorSymbolNames ?? []))
        {
            return new BoundInvocationExpression(call.Method, call.Arguments, call.Receiver,
                call.ExtensionReceiver, call.RequiresReceiverAddress, isConditionallyOmitted: true);
        }
        return InterpolationHandlerBinding.PrepareReceiver(Guard(host, call, syntax));
    }

    private static BoundExpression Guard(InterpolationHandlerServices host, BoundInvocationExpression call, SyntaxNode syntax)
    {
        var parameters = call.Method.Parameters;
        if (call.Method.ExtensionMemberKind == ExtensionMemberKind.None || parameters.Length < 3 ||
            !host.Compilation.IsInterpolationCapture(parameters[^1].Type) ||
            call.Method.ReturnType.SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit))
            return call;

        var capture = parameters[^1];
        foreach (var attribute in call.Method.GetAttributes())
        {
            if (attribute.AttributeClass.ToFullyQualifiedMetadataName() != "System.Runtime.CompilerServices.InterpolationGuardAttribute" ||
                !SymbolEqualityComparer.Default.Equals(attribute.AttributeClass.ContainingAssembly, capture.Type.ContainingAssembly))
                continue;
            if (attribute.ConstructorArguments is not [{ Value: string guardName }, { Value: string parameterName }])
                return call;

            return BindGuard(host, call, syntax, guardName, parameterName);
        }
        return call;
    }

    private static BoundExpression BindGuard(InterpolationHandlerServices host, BoundInvocationExpression call,
        SyntaxNode syntax, string guardName, string parameterName)
    {
        var parameters = call.Method.Parameters;
        var index = -1;
        for (var i = 0; i < parameters.Length; i++)
        {
            if (parameters[i].RefKind != RefKind.None)
                return call;
            if (index < 0 && parameters[i].Name == parameterName)
                index = i;
        }

        // Both extension syntax and explicit static calls use parameter order.
        var arguments = (call.ExtensionReceiver is { } receiver
            ? call.Arguments.Prepend(receiver) : call.Arguments).ToArray();
        if (arguments.Length != parameters.Length)
            return call;
        if (index <= 0 || index >= parameters.Length - 1 || parameters[0].Type is not NamedTypeSymbol receiverType)
            return Invalid(host, syntax, $"Interpolation guard argument '{parameterName}' must precede the capture parameter");

        var guard = FindGuard(receiverType, guardName, parameters[index].Type);
        if (guard is null)
            return Invalid(host, syntax, $"Interpolation guard '{guardName}' requires a public Boolean predicate on '{receiverType.Name}' accepting '{parameterName}'");

        // A factory returning an existing capture must still run when disabled.
        var direct = IsDirectMessage(syntax, parameters[^1].Name);
        var eagerCount = direct ? arguments.Length - 1 : arguments.Length;
        var statements = new List<BoundStatement>(eagerCount + 1);
        for (var n = 0; n < eagerCount; n++)
        {
            var local = host.Temp("interpolationGuard", parameters[n].Type, syntax);
            statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, arguments[n])]));
            arguments[n] = new BoundLocalAccess(local);
        }

        var enabled = new BoundInvocationExpression(guard, [arguments[index]], arguments[0]);
        var write = new BoundInvocationExpression(call.Method, arguments);
        statements.Add(new BoundIfStatement(enabled, new BoundExpressionStatement(write)));
        return new BoundBlockExpression(statements, host.Compilation.GetSpecialType(SpecialType.System_Unit));
    }


    private static MethodSymbol? FindGuard(NamedTypeSymbol receiver, string name, TypeSymbol type)
    {
        foreach (var member in receiver.GetMembers(name))
        {
            if (member is MethodSymbol method && !method.IsStatic && method.Arity == 0 &&
                method.DeclaredAccessibility == Accessibility.Public && method.ReturnType.SpecialType == SpecialType.System_Boolean &&
                method.Parameters is [{ RefKind: RefKind.None } parameter] &&
                SymbolEqualityComparer.Default.Equals(parameter.Type, type))
                return method;
        }
        return null;
    }

    private static bool IsDirectMessage(SyntaxNode syntax, string name)
    {
        if (syntax is not InvocationExpressionSyntax invocation)
            return false;
        ArgumentSyntax? positional = null;
        foreach (var argument in invocation.ArgumentList.Arguments)
        {
            if (argument.NameColon is null)
                positional = argument;
            else if (argument.NameColon.Name.Identifier.ValueText == name)
                return BoundArgument.GetDirectInterpolation(argument) is not null;
        }
        return BoundArgument.GetDirectInterpolation(positional) is not null;
    }

    private static BoundExpression Invalid(InterpolationHandlerServices host, SyntaxNode syntax, string message)
    {
        host.Diagnostics.ReportInvalidConditionalUsage(message, syntax.GetLocation());
        return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.ArgumentBindingFailed);
    }
}
