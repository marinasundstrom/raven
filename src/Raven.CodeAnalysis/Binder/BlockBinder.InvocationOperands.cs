using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : InvocationOperandServices
{
    BoundExpression InvocationOperandServices.BindStorage(IdentifierNameSyntax identifier, TypeSymbol? target)
    {
        using var scope = PushTargetType(target, identifier);
        return BindIdentifierName(identifier, applyFlowNarrowing: false);
    }

    BoundExpression InvocationOperandServices.BindValue(ExpressionSyntax expression, TypeSymbol? target)
        => target is null ? BindExpression(expression) : BindExpressionWithTargetType(expression, target);

    bool InvocationOperandServices.HasOperandErrors(BoundExpression expression) => HasExpressionErrors(expression);

    LocalSymbol? InvocationOperandServices.CurrentLocal(string name)
        => _locals.TryGetValue(name, out var existing) && existing.Depth == _scopeDepth ? existing.Symbol : null;

    Symbol? InvocationOperandServices.Lookup(string name) => LookupSymbol(name);

    LocalSymbol InvocationOperandServices.Declare(IdentifierNameSyntax identifier, string name, bool mutable,
        TypeSymbol type, LocalSymbol? previous)
    {
        var local = CreateLocalSymbol(identifier, name, mutable, type, recordDeclaration: previous is null);
        if (previous is not null)
            _declarationState.ReplaceDeclaredLocal(previous, local, identifier);
        return local;
    }

    void InvocationOperandServices.Remember(IdentifierNameSyntax identifier, BoundLocalAccess access)
        => CacheBoundNode(identifier, access);

    private BoundArgument[] BindInvocationArguments(SeparatedSyntaxList<ArgumentSyntax> arguments, out bool hasErrors)
        => InvocationOperandBinding.BindList(this, _diagnostics, arguments, null, null, out hasErrors);

    private BoundArgument[] BindInvocationArguments(SeparatedSyntaxList<ArgumentSyntax> arguments,
        MethodSymbol method, BoundExpression? receiver, out bool hasErrors)
        => InvocationOperandBinding.BindList(this, _diagnostics, arguments, method, receiver, out hasErrors);
}
