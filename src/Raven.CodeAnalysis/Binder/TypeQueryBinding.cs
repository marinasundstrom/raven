using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface TypeQueryServices
{
    Binder Scope { get; }
    TypeSymbol Resolve(TypeSyntax syntax);
    BoundExpression BindName(ExpressionSyntax syntax);
    void RememberMacro(ExpressionSyntax syntax, MacroSymbol macro);
    BoundExpression Member(BoundExpression receiver, SyntaxToken name, bool final);
}

internal static class TypeQueryBinding
{
    private static readonly DiagnosticDescriptor s_macroUsedLikeAType = DiagnosticDescriptor.Create(
        "RAVM015",
        "Macro used as a type",
        "",
        "",
        "'{0}' is a macro, not a type.",
        "compiler",
        DiagnosticSeverity.Error,
        true);

    internal static BoundExpression TypeOf(TypeQueryServices host, TypeOfExpressionSyntax syntax)
    {
        var scope = host.Scope;
        var compilation = scope.Compilation;
        TypeSymbol operand;
        using (scope.Diagnostics.CreateNonReportingScope())
            operand = host.Resolve(syntax.Type);

        if (operand.ContainsErrorType())
        {
            if (Macro(compilation, syntax.Type) is { } macro)
            {
                scope.Diagnostics.Report(Diagnostic.Create(s_macroUsedLikeAType, syntax.Type.GetLocation(), macro.Name));
                return compilation.BoundNodeFactory.ErrorExpression(compilation.ErrorTypeSymbol, macro,
                    reason: BoundExpressionReason.TypeMismatch);
            }

            // Replay failed type lookup only when its diagnostic should be visible.
            operand = host.Resolve(syntax.Type);
            if (operand.ContainsErrorType())
                return compilation.BoundNodeFactory.ErrorExpression(operand, reason: BoundExpressionReason.NotFound);
        }

        var result = compilation.Options.RuntimeTypeOfContract is null
            ? compilation.GetSpecialType(SpecialType.System_Type)
            : compilation.ResolveRuntimeTypeOfContract()?.Type;
        return result is null
            ? compilation.BoundNodeFactory.ErrorExpression(compilation.ErrorTypeSymbol, reason: BoundExpressionReason.NotFound)
            : new BoundTypeOfExpression(operand, result);
    }

    internal static BoundExpression SizeOf(TypeQueryServices host, SizeOfExpressionSyntax syntax)
    {
        var operand = host.Resolve(syntax.Type);
        var compilation = host.Scope.Compilation;
        return operand.ContainsErrorType()
            ? compilation.BoundNodeFactory.ErrorExpression(operand, reason: BoundExpressionReason.NotFound)
            : new BoundTypeOfExpression(operand, compilation.GetSpecialType(SpecialType.System_Int32));
    }

    internal static BoundExpression NameOf(TypeQueryServices host, NameOfExpressionSyntax syntax)
    {
        var scope = host.Scope;
        var operand = syntax.Operand;
        var symbol = ResolveName(host, operand);
        if (symbol is not null)
            return new BoundNameOfExpression(symbol, scope.Compilation.GetSpecialType(SpecialType.System_String));

        SyntaxNode first = operand;
        while (true)
        {
            switch (first)
            {
                case MemberAccessExpressionSyntax access: first = access.Expression; break;
                case QualifiedNameSyntax name: first = name.Left; break;
                case ParenthesizedExpressionSyntax group: first = group.Expression; break;
                default:
                    var text = first is SimpleNameSyntax simple ? simple.Identifier.ValueText : first.ToString();
                    scope.Diagnostics.ReportTheNameDoesNotExistInTheCurrentContext(text, first.GetLocation());
                    return scope.Compilation.BoundNodeFactory.ErrorExpression(reason: BoundExpressionReason.NotFound);
            }
        }
    }

    private static MacroSymbol? Macro(Compilation compilation, ExpressionSyntax operand) =>
        compilation.GetMacroRegistry().TryResolveMacroSymbol(compilation, operand, operand.ToString(), out var macro, out _)
            ? macro : null;

    private static Symbol? ResolveName(TypeQueryServices host, ExpressionSyntax operand)
    {
        var scope = host.Scope;
        using var probe = scope.Diagnostics.CreateNonReportingScope();
        // Dotted names can start with locals or parameters. Try the lexical receiver first.
        if (operand is QualifiedNameSyntax qualified)
        {
            if (AsMemberAccess(qualified) is { } access && ResolveExpression(host, access) is { } member)
                return member;
            if (scope.TryBindTypeSyntaxAsMemberAccessExpression(qualified, out var bound) &&
                bound is not BoundErrorExpression && SymbolOf(bound) is { } symbol)
                return symbol;
        }

        if (ResolveExpression(host, operand) is { } value)
            return value;
        if (Macro(scope.Compilation, operand) is { } macro)
        {
            host.RememberMacro(operand, macro);
            return macro;
        }

        return operand is TypeSyntax type && operand is not QualifiedNameSyntax &&
            scope.TryBindTypeSyntaxAsMemberAccessExpression(type, out var resolved)
            ? SymbolOf(resolved) : null;
    }

    private static MemberAccessExpressionSyntax? AsMemberAccess(QualifiedNameSyntax name)
    {
        ExpressionSyntax? left = name.Left is QualifiedNameSyntax nested ? AsMemberAccess(nested) : name.Left;
        return left is not null && name.Right is SimpleNameSyntax right
            ? SyntaxFactory.MemberAccessExpression(SyntaxKind.SimpleMemberAccessExpression, left, name.DotToken, right)
            : null;
    }

    private static Symbol? SymbolOf(BoundExpression expression) => expression switch
    {
        BoundMethodGroupExpression group => group.SelectedMethod ?? group.Methods[0],
        BoundTypeExpression type => type.Type,
        BoundNamespaceExpression ns => ns.Namespace,
        _ => expression.GetSymbolInfo().Symbol
    };

    private static Symbol? ResolveExpression(TypeQueryServices host, ExpressionSyntax syntax)
    {
        if (SymbolOf(host.BindName(syntax)) is { } symbol)
            return symbol;
        if (syntax is not MemberAccessExpressionSyntax access)
            return null;

        // Naming a type-qualified instance member does not read it.
        if (host.BindName(access.Expression) is BoundTypeExpression receiver)
        {
            var query = new SymbolQuery(access.Name.Identifier.ValueText, receiver.Type);
            foreach (var member in query.Lookup(host.Scope))
            {
                if (host.Scope.IsSymbolAccessible(member))
                    return member;
            }
        }

        return ResolveSystemMember(host, access);
    }

    private static Symbol? ResolveSystemMember(TypeQueryServices host, MemberAccessExpressionSyntax access)
    {
        var parts = new List<SyntaxToken>();
        ExpressionSyntax current = access;
        while (current is MemberAccessExpressionSyntax member)
        {
            parts.Add(member.Name.Identifier);
            current = member.Expression;
        }
        if (current is not SimpleNameSyntax root)
            return null;
        parts.Add(root.Identifier);
        parts.Reverse();

        // Try the longest type prefix first. A method group can only end the chain.
        for (var prefix = parts.Count - 1; prefix > 0; prefix--)
        {
            var typeName = "System." + string.Join(".", parts.Take(prefix));
            var type = host.Scope.Compilation.GetTypeByMetadataName(typeName);
            if (type is null || type.TypeKind == TypeKind.Error)
                continue;

            BoundExpression receiver = new BoundTypeExpression(type);
            for (var i = prefix; i < parts.Count; i++)
            {
                var final = i == parts.Count - 1;
                var bound = host.Member(receiver, parts[i], final);
                if (bound is BoundErrorExpression || (!final && bound is BoundMethodGroupExpression))
                    break;
                var symbol = SymbolOf(bound);
                if (symbol is null)
                    break;
                if (final)
                    return symbol;
                receiver = bound;
            }
        }
        return null;
    }
}
