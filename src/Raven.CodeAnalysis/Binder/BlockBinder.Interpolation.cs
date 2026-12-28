using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : StringInterpolationServices
{
    TypeSymbol? StringInterpolationServices.Target(InterpolatedStringExpressionSyntax syntax)
        => GetTargetType(syntax);

    BoundExpression StringInterpolationServices.Formattable(InterpolatedStringExpressionSyntax syntax)
        => BindFormattableInterpolation(syntax);

    BoundExpression StringInterpolationServices.Tagged(InterpolatedStringExpressionSyntax syntax, NamedTypeSymbol target)
        => BindTaggedTemplate(syntax, target);

    MethodSymbol? StringInterpolationServices.StringMethod(BoundExpression left, BoundExpression right, string name)
        => ResolveBinaryStringMethod(left, right, name);

    TypeSymbol StringInterpolationServices.Provider(NamedTypeSymbol receiver, string name)
        => EnsureSourceMemberSignatureDeclaredForExactLookup(receiver, name);

    BoundExpression[] StringInterpolationServices.Arguments(MethodSymbol method, BoundArgument[] arguments, SyntaxNode syntax)
        => ConvertArguments(method.Parameters, arguments, syntax);
}
