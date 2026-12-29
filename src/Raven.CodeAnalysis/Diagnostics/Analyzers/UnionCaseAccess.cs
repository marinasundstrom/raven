using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

internal static class UnionCaseAccess
{
    internal static MemberAccessExpressionSyntax? GetMember(ExpressionSyntax expression) =>
        expression switch
        {
            InvocationExpressionSyntax invocation => invocation.Expression as MemberAccessExpressionSyntax,
            MemberAccessExpressionSyntax member => member,
            _ => null
        };

    internal static bool IsCase(UnionSymbol union, MemberAccessExpressionSyntax member)
    {
        var name = member.Name.Identifier.ValueText;
        foreach (var variant in union.Variants)
        {
            if (variant.Name == name)
                return true;
        }

        return false;
    }

    internal static string Rewrite(ExpressionSyntax expression, MemberAccessExpressionSyntax member) =>
        expression is InvocationExpressionSyntax call ? "." + member.Name + call.ArgumentList : "." + member.Name;
}
