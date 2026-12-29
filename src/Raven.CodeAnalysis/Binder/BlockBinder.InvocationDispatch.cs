using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : InvocationDispatchServices
{
    private BoundExpression DispatchInvocation(BoundExpression? receiver, string name, InvocationExpressionSyntax syntax)
    {
        if (receiver is not null && HasExpressionErrors(receiver))
            return AsErrorExpression(receiver);
        ReportNullableValueMemberAccess(receiver, syntax.Expression);
        return InvocationDispatch.Bind(this, receiver, name, syntax);
    }

    bool InvocationDispatchServices.CheckDelegate(MethodSymbol method, Location location)
        => EnsureMemberAccessible(method, location, GetSymbolKindForDiagnostic(method));

    ImmutableArray<MethodSymbol> InvocationDispatchServices.AccessibleMethods(ImmutableArray<MethodSymbol> methods, Location location)
        => GetAccessibleMethods(methods, location);

    ImmutableArray<MethodSymbol> InvocationDispatchServices.NamespaceMethods(NamespaceSymbol owner, string name)
    {
        var compilation = Compilation;
        return MethodCandidates.Distinct(compilation.GetNamespaceMembers(owner, name, compilation.Options.AllowNamespaceMemberImports)
            .OfType<MethodSymbol>().ToImmutableArray());
    }

    bool InvocationDispatchServices.AmbiguousCase(InvocationExpressionSyntax syntax, string name)
        => ReportAmbiguousUnionCase(syntax, name);

    BoundExpression InvocationDispatchServices.ConstructOn(NamedTypeSymbol type, InvocationExpressionSyntax syntax, BoundExpression? receiver)
        => BindConstructorInvocation(type, syntax, syntax.Expression, receiver);

    BoundExpression[] InvocationDispatchServices.ConvertCall(MethodSymbol method, BoundArgument[] arguments, InvocationExpressionSyntax syntax)
        => ConvertArguments(method.Parameters, arguments, syntax);
}
