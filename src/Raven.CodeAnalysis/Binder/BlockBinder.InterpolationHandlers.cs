using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    private BoundExpression BindFormattableInterpolation(InterpolatedStringExpressionSyntax syntax)
    {
        var objectType = Compilation.GetSpecialType(SpecialType.System_Object);
        var arrayType = Compilation.CreateArrayTypeSymbol(objectType);
        var factory = Compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.FormattableStringFactory");
        var create = factory?.GetMembers("Create").OfType<MethodSymbol>().FirstOrDefault(m =>
            m.IsStatic && m.DeclaredAccessibility == Accessibility.Public &&
            m.Parameters is [{ Type.SpecialType: SpecialType.System_String }, var arguments] &&
            SymbolEqualityComparer.IgnoringNullability.Equals(arguments.Type, arrayType) &&
            Compilation.IsFormattableInterpolationTarget(m.ReturnType) && m.ReturnType.TypeKind == TypeKind.Class);
        if (create is null)
        {
            _diagnostics.ReportNoOverloadForMethod("method", "FormattableStringFactory.Create", 2, syntax.GetLocation());
            return ErrorExpression(reason: BoundExpressionReason.ArgumentBindingFailed);
        }

        var format = new System.Text.StringBuilder();
        var values = new List<BoundExpression>();
        var argumentType = objectType.GetNullableType();
        foreach (var part in InterpolationParts.Read(syntax))
        {
            if (part.Content is not InterpolationSyntax hole)
            {
                format.Append(part.Text?.Replace("{", "{{").Replace("}", "}}"));
                continue;
            }

            format.Append('{').Append(values.Count.ToString(System.Globalization.CultureInfo.InvariantCulture));
            if (hole.AlignmentExpression is { } width)
            {
                if (!TryEvaluateConstant(BindExpression(width), width, out var constant) || constant is not int alignment)
                {
                    _diagnostics.ReportInvalidExpressionTerm(width.ToString(), width.GetLocation());
                    return ErrorExpression(reason: BoundExpressionReason.ArgumentBindingFailed);
                }
                format.Append(',').Append(alignment.ToString(System.Globalization.CultureInfo.InvariantCulture));
            }
            var clause = hole.FormatClauseToken.Text;
            if (!string.IsNullOrEmpty(clause) && (clause[0] != ':' || clause.Contains('{') || clause.Contains('}')))
            {
                _diagnostics.ReportInvalidExpressionTerm(clause, hole.GetLocation());
                return ErrorExpression(reason: BoundExpressionReason.ArgumentBindingFailed);
            }
            format.Append(clause).Append('}');
            var value = BindExpression(hole.Expression);
            if (value is BoundErrorExpression)
                return value;
            if (value.Type is NamedTypeSymbol { IsRefLikeType: true } || !IsAssignable(argumentType, value, out var conversion))
            {
                ReportCannotConvertExpressionToType(value, argumentType, hole.Expression.GetLocation());
                return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            }
            values.Add(ApplyConversion(value, argumentType, conversion, hole.Expression));
        }
        return new BoundInvocationExpression(create, [
            new BoundLiteralExpression(BoundLiteralExpressionKind.StringLiteral, format.ToString(), create.Parameters[0].Type),
            new BoundCollectionExpression(arrayType, values)
        ]);
    }

    // Forwarding is needed only while assembling the call. Keep it off ordinary
    // block nodes and let speculative arguments fall out of scope with their keys.
    private static readonly ConditionalWeakTable<BoundBlockExpression, LocalSymbol> s_handlerReceivers = new();

    private static BoundExpression PrepareHandlerReceiver(BoundExpression expression)
    {
        if (expression is not BoundInvocationExpression call || (call.Method.IsStatic && call.ExtensionReceiver is null))
            return expression;

        var receiver = call.ExtensionReceiver ?? call.Receiver;
        List<BoundStatement>? statements = null;
        foreach (var argument in call.Arguments)
        {
            if (argument is not BoundBlockExpression block || !s_handlerReceivers.TryGetValue(block, out var local))
                continue;
            receiver ??= new BoundSelfExpression(call.Method.ContainingType);
            (statements ??= []).Add(DeclareHandlerLocal(local, receiver));
            receiver = new BoundLocalAccess(local);
        }
        if (statements is null)
            return call;
        var invocation = call.ExtensionReceiver is null
            ? new BoundInvocationExpression(call.Method, call.Arguments, receiver, requiresReceiverAddress: call.RequiresReceiverAddress)
            : new BoundInvocationExpression(call.Method, call.Arguments, call.Receiver, receiver, call.RequiresReceiverAddress);
        statements.Add(new BoundExpressionStatement(invocation));
        return new BoundBlockExpression(statements, call.Type);
    }

    private static BoundStatement DeclareHandlerLocal(LocalSymbol local, BoundExpression? initializer) =>
        new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, initializer)]);

    private BoundExpression BindHandlerArgument(NamedTypeSymbol type, InterpolatedStringExpressionSyntax syntax,
        ParameterSymbol parameter, ImmutableArray<ParameterSymbol> parameters, BoundExpression[] converted, int index)
    {
        var integer = Compilation.GetSpecialType(SpecialType.System_Int32);
        var boolean = Compilation.GetSpecialType(SpecialType.System_Boolean);
        var text = Compilation.GetSpecialType(SpecialType.System_String);
        BoundExpression Number(int value) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, integer);
        BoundExpression Text(string value) => new BoundLiteralExpression(BoundLiteralExpressionKind.StringLiteral, value, text);
        var parts = InterpolationParts.Read(syntax).ToArray();
        var arguments = new List<BoundArgument>
        {
            new(Number(parts.Sum(p => p.Text?.Length ?? 0)), RefKind.None, null),
            new(Number(parts.Count(p => p.Content is InterpolationSyntax)), RefKind.None, null)
        };
        LocalSymbol? receiverLocal = null;
        var forwarding = parameter.GetAttributes().FirstOrDefault(a => a.AttributeClass.ToFullyQualifiedMetadataName() ==
            "System.Runtime.CompilerServices.InterpolatedStringHandlerArgumentAttribute");
        if (forwarding is not null)
        {
            foreach (var value in forwarding.ConstructorArguments.SelectMany(a =>
                a.Kind == TypedConstantKind.Array ? a.Values : ImmutableArray.Create(a)))
            {
                if (value.Value is not string name)
                    return Invalid("Invalid handler argument name");
                LocalSymbol local;
                if (name.Length == 0 && parameter.ContainingSymbol is MethodSymbol { IsStatic: false, MethodKind: MethodKind.Ordinary } owner &&
                    owner.ContainingType.IsReferenceType)
                {
                    local = receiverLocal ??= CreateTempLocal("handlerReceiver", owner.ContainingType, syntax);
                }
                else if (parameter.ContainingSymbol is MethodSymbol { IsExtensionMethod: true } extension &&
                    extension.Parameters[0] is { RefKind: RefKind.None } self && name == self.Name &&
                    !parameters.Contains(self))
                {
                    local = receiverLocal ??= CreateTempLocal("handlerReceiver", self.Type, syntax);
                }
                else
                {
                    var position = parameters.IndexOf(parameters.FirstOrDefault(p => p.Name == name)!);
                    if (position < 0 || position >= index || parameters[position].RefKind != RefKind.None)
                        return Invalid($"Handler argument '{name}' must identify an earlier by-value argument or a reference-type receiver");
                    local = CreateTempLocal("handlerArgument", parameters[position].Type, syntax);
                    converted[position] = new BoundBlockExpression([
                        DeclareHandlerLocal(local, converted[position]), new BoundExpressionStatement(new BoundLocalAccess(local))
                    ], local.Type, introduceILScope: false);
                }
                arguments.Add(new(new BoundLocalAccess(local), RefKind.None, null));
            }
        }

        var constructors = type.Constructors.Where(m => !m.IsStatic && m.DeclaredAccessibility == Accessibility.Public).ToArray();
        var enabled = CreateTempLocal("handlerEnabled", boolean, syntax);
        arguments.Add(new(new BoundAddressOfExpression(new BoundLocalAccess(enabled)), RefKind.Out, null));
        var constructor = Resolve(constructors, arguments);
        var guarded = constructor.Success;
        if (!guarded && !constructor.IsAmbiguous)
        {
            arguments.RemoveAt(arguments.Count - 1);
            constructor = Resolve(constructors, arguments);
        }
        if (!constructor.Success)
            return Missing(".ctor", arguments.Count);
        var method = constructor.Method!;
        var handler = CreateTempLocal("interpolationHandler", type, syntax);
        var statements = new List<BoundStatement>();
        if (guarded)
            statements.Add(DeclareHandlerLocal(enabled, null));
        statements.Add(DeclareHandlerLocal(handler, new BoundObjectCreationExpression(method,
            ConvertArguments(method.Parameters, arguments, syntax))));
        var calls = new List<BoundExpression>();
        bool? returnsBool = null;
        foreach (var part in parts)
        {
            arguments.Clear();
            string member;
            if (part.Content is InterpolationSyntax hole)
            {
                member = "AppendFormatted";
                arguments.Add(new(BindExpression(hole.Expression), RefKind.None, null));
                if (hole.AlignmentExpression is { } width)
                {
                    if (!TryEvaluateConstant(BindExpression(width), width, out var constant) || constant is not int alignment)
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
            var methods = new SymbolQuery(member, type, IsStatic: false).LookupMethods(this)
                .Where(m => !m.IsStatic && m.DeclaredAccessibility == Accessibility.Public);
            var resolution = Resolve(methods, arguments);
            if (!resolution.Success)
                return Missing(member, arguments.Count);
            method = resolution.Method!;
            var isBool = method.ReturnType.SpecialType == SpecialType.System_Boolean;
            if ((!isBool && method.ReturnType.SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit)) ||
                (returnsBool.HasValue && returnsBool.Value != isBool))
                return Invalid("Handler append methods must consistently return void or Boolean");
            returnsBool = isBool;
            calls.Add(new BoundInvocationExpression(method, ConvertArguments(method.Parameters, arguments, syntax),
                new BoundLocalAccess(handler)));
        }
        BoundStatement body = new BoundBlockStatement(calls.Select(call => new BoundExpressionStatement(call)).ToArray());
        if (returnsBool == true && calls.Count > 0)
        {
            body = new BoundExpressionStatement(calls[^1]);
            for (var i = calls.Count - 2; i >= 0; i--)
                body = new BoundIfStatement(calls[i], body);
        }
        statements.Add(guarded ? new BoundIfStatement(new BoundLocalAccess(enabled), body) : body);
        statements.Add(new BoundExpressionStatement(new BoundLocalAccess(handler)));
        var block = new BoundBlockExpression(statements, type);
        if (receiverLocal is not null)
            s_handlerReceivers.Add(block, receiverLocal);
        return block;

        OverloadResolutionResult Resolve(IEnumerable<MethodSymbol> candidates, List<BoundArgument> args) =>
            OverloadResolver.ResolveOverload(candidates, args.ToArray(), Compilation, binder: this, callSyntax: syntax);

        BoundExpression Missing(string member, int count)
        {
            _diagnostics.ReportNoOverloadForMethod("method", type.Name + "." + member, count, syntax.GetLocation());
            return ErrorExpression(reason: BoundExpressionReason.ArgumentBindingFailed);
        }

        BoundExpression Invalid(string message)
        {
            _diagnostics.ReportInvalidExpressionTerm(message, syntax.GetLocation());
            return ErrorExpression(reason: BoundExpressionReason.ArgumentBindingFailed);
        }
    }
}
