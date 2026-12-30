using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface InvocationOperandServices : AddressServices
{
    BoundExpression BindStorage(IdentifierNameSyntax identifier, TypeSymbol? target);
    BoundExpression BindValue(ExpressionSyntax expression, TypeSymbol? target);
    bool HasOperandErrors(BoundExpression expression);
    LocalSymbol? CurrentLocal(string name);
    Symbol? Lookup(string name);
    LocalSymbol Declare(IdentifierNameSyntax identifier, string name, bool mutable, TypeSymbol type, LocalSymbol? previous);
    void Remember(IdentifierNameSyntax identifier, BoundLocalAccess access);
}

internal static class InvocationOperandBinding
{
    internal static RefKind PassingMode(ArgumentSyntax syntax) => syntax.RefKindKeyword.Kind switch
    {
        SyntaxKind.RefKeyword => RefKind.Ref,
        SyntaxKind.OutKeyword => RefKind.Out,
        SyntaxKind.InKeyword => RefKind.In,
        _ => RefKind.None
    };

    internal static BoundArgument[] BindList(InvocationOperandServices host, DiagnosticBag diagnostics,
        SeparatedSyntaxList<ArgumentSyntax> arguments, MethodSymbol? method, BoundExpression? receiver, out bool hasErrors)
    {
        hasErrors = false;
        if (arguments.Count == 0)
            return [];

        var result = new BoundArgument[arguments.Count];
        var extension = method is { IsExtensionMethod: true } && OverloadArgumentMapper.IsExtensionReceiver(receiver);
        for (var i = 0; i < arguments.Count; i++)
        {
            var argument = BindSelected(host, diagnostics, arguments[i], method, i, extension);
            if (host.HasOperandErrors(argument.Expression))
                hasErrors = true;
            result[i] = argument;
        }
        return result;
    }

    internal static BoundArgument BindSelected(InvocationOperandServices host, DiagnosticBag diagnostics,
        ArgumentSyntax syntax, MethodSymbol? method, int index, bool extension)
    {
        var name = syntax.NameColon?.Name.Identifier.ValueText;
        var spread = syntax.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken;
        if (string.IsNullOrEmpty(name))
            name = null;

        // Recovery without a callable binds the natural value only.
        if (method is null)
            return new BoundArgument(host.BindValue(syntax.Expression, null), RefKind.None, name, syntax, spread);

        var position = name is null ? index : InvocationTargetHints.Index(method, syntax, index, null, null);
        var target = LambdaCandidates.Parameter(method, position, extension && name is null)?.Type;
        var kind = PassingMode(syntax);
        return new BoundArgument(Bind(host, diagnostics, syntax, target, kind), kind, name, syntax, spread);
    }

    internal static BoundExpression Bind(InvocationOperandServices host, DiagnosticBag diagnostics,
        ArgumentSyntax syntax, TypeSymbol? target, RefKind kind)
    {
        var expression = syntax.Expression;
        if (kind == RefKind.Out && expression is DiscardExpressionSyntax)
            return new BoundAddressOfExpression(null, host.ErrorType, isOutDiscard: true);

        if (syntax.BindingKeyword.Kind != SyntaxKind.None)
            return DeclareOut(host, diagnostics, syntax, target, kind);

        if (!kind.IsByRef)
            return host.BindValue(expression, target);

        var element = target is RefTypeSymbol reference ? reference.ElementType : target;
        var operand = expression is IdentifierNameSyntax identifier
            ? host.BindStorage(identifier, element)
            : host.BindValue(expression, element);
        return AddressBinding.BindArgument(host, diagnostics, operand, kind, expression);
    }

    internal static BoundExpression DeclareOut(InvocationOperandServices host, DiagnosticBag diagnostics,
        ArgumentSyntax syntax, TypeSymbol? target, RefKind kind)
    {
        if (kind != RefKind.Out || syntax.Expression is not IdentifierNameSyntax identifier)
            return host.InvalidAddress(BoundExpressionReason.ArgumentBindingFailed);

        var name = identifier.Identifier.ValueText;
        var type = target is RefTypeSymbol reference ? reference.ElementType : target ?? host.ErrorType;
        var mutable = syntax.BindingKeyword.Kind == SyntaxKind.VarKeyword;
        var local = host.CurrentLocal(name);
        if (local is null || !SameDeclaration(local, identifier))
        {
            if (host.Lookup(name) is LocalSymbol or ParameterSymbol or FieldSymbol)
                diagnostics.ReportVariableShadowsPreviousDeclaration(name, identifier.Identifier.GetLocation());
            local = host.Declare(identifier, name, mutable, type, null);
        }
        else if (local.Type.TypeKind == TypeKind.Error && type.TypeKind != TypeKind.Error)
        {
            local = host.Declare(identifier, name, mutable, type, local);
        }

        // The declaring call initializes even an immutable binding.
        var access = new BoundLocalAccess(local);
        host.Remember(identifier, access);
        return new BoundAddressOfExpression(access, isUntypedOutDeclaration: local.Type.TypeKind == TypeKind.Error);
    }

    private static bool SameDeclaration(LocalSymbol local, IdentifierNameSyntax identifier)
    {
        foreach (var reference in local.DeclaringSyntaxReferences)
        {
            if (reference.SyntaxTree == identifier.SyntaxTree && reference.Span == identifier.Span)
                return true;
        }
        return false;
    }
}
