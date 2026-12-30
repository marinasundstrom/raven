using System.Linq;

using Raven.CodeAnalysis.Symbols;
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

    private MethodSymbol? ResolveBinaryStringMethod(BoundExpression left, BoundExpression right, string name = "Concat")
    {
        var stringType = Compilation.GetSpecialType(SpecialType.System_String);
        var provider = EnsureSourceMemberSignatureDeclaredForExactLookup(stringType, name);
        var candidates = provider.GetMembers(name).OfType<MethodSymbol>();

        // A formatted hole always supplies one value, even if it is an object array.
        if (name == "Format")
            candidates = candidates.Where(m => m.IsStatic && m.Parameters.Length == 2 &&
                m.Parameters[0].Type.SpecialType == SpecialType.System_String &&
                m.Parameters[1].Type.GetNonNullableType().SpecialType == SpecialType.System_Object);

        var methods = candidates.ToArray();
        var resolution = OverloadResolver.ResolveOverload(
            methods,
            new[]
            {
                new BoundArgument(left, RefKind.None, null),
                new BoundArgument(right, RefKind.None, null)
            },
            Compilation,
            binder: this,
            canBindLambda: EnsureLambdaCompatible);

        if (resolution.Success && resolution.Method is not null)
            return resolution.Method;

        if (left.Type is null || right.Type is null)
            return null;

        MethodSymbol? fallback = null;
        var bestScore = int.MaxValue;

        foreach (var candidate in methods)
        {
            if (candidate.Parameters.Length != 2)
                continue;

            var leftConversion = Compilation.ClassifyConversion(left.Type, candidate.Parameters[0].Type);
            var rightConversion = Compilation.ClassifyConversion(right.Type, candidate.Parameters[1].Type);

            if (!leftConversion.IsImplicit || !rightConversion.IsImplicit)
                continue;

            var score = GetConversionScore(leftConversion) + GetConversionScore(rightConversion);

            if (score >= bestScore)
                continue;

            fallback = candidate;
            bestScore = score;
        }

        return fallback;
    }

    private static int GetConversionScore(Conversion conversion) => conversion switch
    {
        { Exists: false } => int.MaxValue,
        { IsIdentity: true } => 0,
        { IsReference: true } => 1,
        { IsBoxing: true } => 2,
        { IsNumeric: true } => 3,
        { IsUserDefined: true } => 4,
        { IsUnboxing: true } => 5,
        _ => 10
    };
}
