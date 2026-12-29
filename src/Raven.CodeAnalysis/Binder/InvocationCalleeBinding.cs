using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface InvocationCalleeServices : InvocationDispatchServices, InvocationOperandServices, ConstructorAccessibility
{
    BoundExpression Allocate(InvocationExpressionSyntax syntax, ArrayTypeSyntax array);
    BoundExpression Member(MemberAccessExpressionSyntax access);
    TypeSymbol? CallTarget(InvocationExpressionSyntax syntax);
    TypeSymbol ConstructorTarget(TypeSymbol type);
    BoundExpression ImplicitMember(MemberBindingExpressionSyntax binding, TypeSymbol? target);
    BoundExpression Identifier(IdentifierNameSyntax id);
    BoundUnionCaseExpression? ContextualCase(TypeSymbol target, IdentifierNameSyntax id);
    BoundExpression InvokeCase(BoundUnionCaseExpression callee, InvocationExpressionSyntax syntax);
    IEnumerable<NamedTypeSymbol> NamedTypes(string name);
    bool AcceptsAnnotation(TypeSymbol target, TypeSyntax annotation);
    BoundExpression Dispatch(BoundExpression? receiver, string name, InvocationExpressionSyntax syntax);
    BoundExpression Group(BoundMethodGroupExpression methodGroup, InvocationExpressionSyntax syntax);
    bool AmbiguousGenericCase(InvocationExpressionSyntax syntax, string name, int arity);
    BoundExpression GenericType(GenericNameSyntax syntax, ImmutableArray<TypeSymbol> arguments);

    BoundExpression TypeExpression(TypeSyntax syntax);
    BoundExpression Methods(ImmutableArray<MethodSymbol> methods, InvocationExpressionSyntax syntax);
}

internal static class InvocationCalleeBinding
{
    internal static BoundExpression Bind(InvocationCalleeServices host, InvocationExpressionSyntax syntax)
        => syntax.Expression switch
        {
            ArrayTypeSyntax array => host.Allocate(syntax, array),
            MemberAccessExpressionSyntax access => Member(host, host.Member(access), syntax),
            MemberBindingExpressionSyntax binding => Implicit(host, binding, syntax),
            IdentifierNameSyntax id => Identifier(host, id, syntax),
            GenericNameSyntax generic => Generic(host, generic, syntax),
            _ => Value(host, host.BindValue(syntax.Expression, null), syntax)
        };

    private static BoundExpression Implicit(InvocationCalleeServices host, MemberBindingExpressionSyntax binding, InvocationExpressionSyntax syntax)
    {
        var target = host.CallTarget(syntax);
        if (binding.Name.IsMissing || binding.Name.Identifier.IsMissing || string.IsNullOrEmpty(binding.Name.Identifier.ValueText))
        {
            if (target is not null && target.TypeKind != TypeKind.Error && host.ConstructorTarget(target) is NamedTypeSymbol type)
                return host.Construct(type, syntax);

            host.Scope.Diagnostics.ReportMemberAccessRequiresTargetType("init", binding.GetLocation());
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.MissingType);
        }

        return Member(host, host.ImplicitMember(binding, target), syntax);
    }

    private static BoundExpression Member(InvocationCalleeServices host, BoundExpression member, InvocationExpressionSyntax syntax)
        => member switch
        {
            BoundMethodGroupExpression group => host.Group(group, syntax),
            BoundMemberAccessExpression { Member: EventSymbol symbol } access => EventCall(host, symbol, access, syntax),
            BoundMemberAccessExpression { Member: MethodSymbol method } access => Method(host, method, access, syntax),
            BoundUnionCaseExpression unionCase => host.InvokeCase(unionCase, syntax),
            _ => Value(host, member, syntax)
        };

    private static BoundExpression Value(InvocationCalleeServices host, BoundExpression value, InvocationExpressionSyntax syntax)
        => value switch
        {
            BoundErrorExpression error => error,
            BoundTypeExpression { Type: NamedTypeSymbol type } => host.Construct(type, syntax),
            _ => host.Dispatch(value, "Invoke", syntax)
        };

    private static BoundExpression Method(InvocationCalleeServices host, MethodSymbol method, BoundMemberAccessExpression access, InvocationExpressionSyntax syntax)
    {
        var receiver = access.Receiver;
        var arguments = InvocationOperandBinding.BindList(host, host.Scope.Diagnostics, syntax.ArgumentList.Arguments, method, receiver, out var failed);
        if (failed)
            return new BoundErrorExpression(method.ReturnType, method, BoundExpressionReason.ArgumentBindingFailed, ImmutableArray.Create<Symbol>(method));

        if (!OverloadArgumentMapper.Accepts(method, receiver, arguments))
            return host.Dispatch(receiver, method.Name, syntax);

        var converted = host.ConvertCall(method, arguments, syntax);
        host.ReportUse(method, syntax.Expression.GetLocation());
        return new BoundInvocationExpression(method, converted, receiver);
    }

    private static BoundExpression EventCall(InvocationCalleeServices host, EventSymbol symbol, BoundMemberAccessExpression access, InvocationExpressionSyntax syntax)
    {
        var receiver = EventReceiver(host, symbol, access, syntax.Expression);
        return receiver is BoundErrorExpression ? receiver : host.Dispatch(receiver, "Invoke", syntax);
    }

    internal static BoundExpression EventReceiver(InvocationCalleeServices host, EventSymbol symbol, BoundMemberAccessExpression access, SyntaxNode syntax)
    {
        return ReadEvent(host, symbol, access.Receiver, syntax.GetLocation(), invocation: true);
    }

    internal static BoundExpression ReadEvent(InvocationCalleeServices host, EventSymbol symbol,
        BoundExpression? receiver, Location location, bool invocation = false)
    {
        var owner = host.Scope.ContainingSymbol switch
        {
            MethodSymbol method => method.ContainingType,
            NamedTypeSymbol type => type,
            _ => null
        };

        if (owner is null || !SymbolEqualityComparer.Default.Equals(owner, symbol.ContainingType) ||
            (!invocation && symbol is not SourceEventSymbol { BackingField: SourceFieldSymbol }))
            host.Scope.Diagnostics.ReportEventCanOnlyBeUsedWithPlusOrMinus(symbol.Name, location);
        else if (symbol is SourceEventSymbol { BackingField: SourceFieldSymbol storage })
            return new BoundFieldAccess(receiver, storage);
        else
            host.Scope.Diagnostics.ReportEventCannotBeInvoked(symbol.Name, location);

        return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.NotFound);
    }

    private static BoundExpression Identifier(InvocationCalleeServices host, IdentifierNameSyntax id, InvocationExpressionSyntax syntax)
    {
        var target = host.CallTarget(syntax);
        if (target is not null && host.ContextualCase(target, id) is BoundUnionCaseExpression contextual)
            return host.InvokeCase(contextual, syntax);

        var name = id.Identifier.ValueText;
        var value = host.Identifier(id);
        switch (value)
        {
            case BoundErrorExpression:
                if (host.AmbiguousCase(syntax, name))
                    return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Ambiguous);
                break;
            case BoundMethodGroupExpression group:
                return host.Group(group, syntax);
            case BoundMemberAccessExpression { Member: EventSymbol symbol } access:
                return EventCall(host, symbol, access, syntax);
            case BoundUnionCaseExpression unionCase:
                if (host.AmbiguousCase(syntax, name))
                    return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Ambiguous);
                if (target is not null)
                    return host.InvokeCase(unionCase, syntax);
                return MissingCase(host, id);
            case BoundTypeExpression { Type: TypeParameterSymbol parameter }:
                return TypeParameterConstruction.Bind(host.Scope, parameter, syntax);
            case BoundTypeExpression { Type: NamedTypeSymbol type }:
                if (ConstructorAlternative.Bind(host, type, name, syntax) is BoundExpression alternative)
                    return alternative;
                if (type.TryGetUnionCase() is null)
                    return host.Construct(type, syntax);
                if (host.AmbiguousCase(syntax, name))
                    return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Ambiguous);
                return MissingCase(host, id);
            default:
                var inner = value;
                while (inner is BoundConversionExpression { Expression: BoundExpression operand })
                    inner = operand;
                if (inner is BoundLocalAccess or BoundParameterAccess or BoundFieldAccess or BoundPropertyAccess)
                    return host.Dispatch(value, "Invoke", syntax);
                break;
        }

        return host.Dispatch(null, name, syntax);
    }

    private static BoundExpression MissingCase(InvocationCalleeServices host, IdentifierNameSyntax id)
    {
        host.Scope.Diagnostics.ReportTheNameDoesNotExistInTheCurrentContext(id.Identifier.ValueText, id.Identifier.GetLocation());
        return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.MissingType);
    }

    private static BoundExpression Generic(InvocationCalleeServices host, GenericNameSyntax generic, InvocationExpressionSyntax syntax)
    {
        var types = MethodCandidates.TypeArguments(host, generic);
        if (types.IsDefault)
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.TypeMismatch);

        var name = generic.Identifier.ValueText;
        if (host.AmbiguousGenericCase(syntax, name, types.Length))
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Ambiguous);

        var methods = host.Scope.LookupSymbols(name).OfType<MethodSymbol>().ToImmutableArray();
        if (methods.IsDefaultOrEmpty)
        {
            if (host.GenericType(generic, types) is BoundTypeExpression { Type: NamedTypeSymbol type })
                return host.Construct(type, syntax);
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.NotFound);
        }

        var location = syntax.GetLocation();
        var instantiated = MethodCandidates.Instantiate(host.Scope, methods, types, generic, inferLeading: true, out var constraintFailure);
        if (!instantiated.IsDefaultOrEmpty)
            return host.Methods(instantiated, syntax);

        if (!constraintFailure)
            host.Scope.Diagnostics.ReportNoOverloadForMethod("method", name, syntax.ArgumentList.Arguments.Count, location);
        return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.OverloadResolutionFailed);
    }
}
