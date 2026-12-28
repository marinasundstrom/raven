using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : InterpolationHandlerServices
{
    Binder InterpolationHandlerServices.Scope => this;

    LocalSymbol InterpolationHandlerServices.Temp(string name, TypeSymbol type, SyntaxNode syntax)
        => CreateTempLocal(name, type, syntax);

    TypeSymbol? StringInterpolationServices.Target(InterpolatedStringExpressionSyntax syntax)
        => GetTargetType(syntax);

    BoundExpression StringInterpolationServices.CaptureValue(ExpressionSyntax syntax, TypeSymbol type)
    {
        var value = BindExpression(syntax);
        if (value is BoundErrorExpression)
            return value;
        if (value.Type is NamedTypeSymbol { IsRefLikeType: true } || !IsAssignable(type, value, out var conversion))
        {
            ReportCannotConvertExpressionToType(value, type, syntax.GetLocation());
            return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
        }
        return ApplyConversion(value, type, conversion, syntax);
    }

    MethodSymbol? StringInterpolationServices.StringMethod(BoundExpression left, BoundExpression right, string name)
        => ResolveBinaryStringMethod(left, right, name);

    TypeSymbol StringInterpolationServices.Provider(NamedTypeSymbol receiver, string name)
        => EnsureSourceMemberSignatureDeclaredForExactLookup(receiver, name);

    BoundExpression[] StringInterpolationServices.Arguments(MethodSymbol method, BoundArgument[] arguments, SyntaxNode syntax)
        => ConvertArguments(method.Parameters, arguments, syntax);
}
