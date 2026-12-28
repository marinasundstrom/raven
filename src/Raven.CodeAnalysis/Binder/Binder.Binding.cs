using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;

namespace Raven.CodeAnalysis;

internal abstract partial class Binder
{
    protected NamedTypeSymbol? LookupCanonicalNamespaceType(NamespaceSymbol owner, string name, int arity)
        => ExpressionNameBinding.NamespaceType(Compilation, owner, name, arity);

    public bool TryBindMemberAccessExpressionAsType(MemberAccessExpressionSyntax syntax, out TypeSymbol type)
    {
        type = ExpressionNameBinding.AsType(this, syntax) ?? Compilation.ErrorTypeSymbol;
        return type.TypeKind != TypeKind.Error;
    }

    public bool TryBindTypeSyntaxAsMemberAccessExpression(TypeSyntax syntax, [NotNullWhen(true)] out BoundExpression? expression)
    {
        expression = ExpressionNameBinding.AsExpression(this, syntax);
        return expression is not null;
    }

    internal BoundExpression BindAccessibleMethodGroup(BoundExpression? receiver, ImmutableArray<MethodSymbol> methods, Location location)
    {
        var accessibleMethods = GetAccessibleMethods(methods, location);

        if (accessibleMethods.IsDefaultOrEmpty)
            return ErrorExpression(reason: BoundExpressionReason.Inaccessible);

        return CreateMethodGroup(receiver, accessibleMethods);
    }

    protected BoundMethodGroupExpression CreateMethodGroup(BoundExpression? receiver, ImmutableArray<MethodSymbol> methods)
        => MemberCandidates.Create(Compilation, receiver, methods);

    protected ImmutableArray<MethodSymbol> GetAccessibleMethods(
        ImmutableArray<MethodSymbol> methods,
        Location location,
        bool reportIfInaccessible = true)
    {
        var visible = MemberCandidates.Accessible(this, methods);
        if (reportIfInaccessible && !methods.IsDefaultOrEmpty && visible.IsEmpty)
            EnsureMemberAccessible(methods[0], location, "method");
        return visible;
    }

    protected virtual bool EnsureMemberAccessible(Symbol symbol, Location location, string symbolKind)
        => symbol is null || symbol.DeclaredAccessibility == Accessibility.NotApplicable || IsSymbolAccessible(symbol);

    protected void ReportMemberUseDiagnostics(Symbol symbol, Location location)
        => MemberUseDiagnostics.Report(_diagnostics, symbol, location);
}
