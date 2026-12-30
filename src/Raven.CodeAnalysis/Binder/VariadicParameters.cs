using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class VariadicParameters
{
    internal static bool IsMarked(ParameterSyntax parameter)
        => parameter.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken ||
           parameter.ParamsKeyword.Kind == SyntaxKind.ParamsKeyword;

    internal static TypeSymbol Normalize(Compilation compilation, ParameterSyntax parameterSyntax,
        TypeSymbol parameterType, string parameterName, DiagnosticBag? diagnostics, out bool isVarParams)
    {
        var hasDots = parameterSyntax.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken;
        var hasKeyword = parameterSyntax.ParamsKeyword.Kind == SyntaxKind.ParamsKeyword;
        if (hasDots && hasKeyword)
        {
            diagnostics?.ReportVarParamsMarkersAreMutuallyExclusive(parameterName, parameterSyntax.GetLocation());
            isVarParams = false;
            return parameterType;
        }

        isVarParams = hasDots || hasKeyword;
        if (!isVarParams || parameterType.TypeKind == TypeKind.Error)
            return parameterType;

        // A nullable struct is an element, even if its underlying type is a collection.
        if (!(parameterType.IsValueType && parameterType.IsNullable) &&
            ParameterCollectionTypes.TryGetElementType(parameterType, out _))
            return parameterType;

        if (hasKeyword)
        {
            diagnostics?.ReportParamsKeywordRequiresCollectionType(parameterName, parameterSyntax.GetLocation());
            isVarParams = false;
            return parameterType;
        }

        var list = compilation.GetSpecialType(SpecialType.System_Collections_Generic_IList_T);
        return list.TypeKind == TypeKind.Error
            ? compilation.CreateArrayTypeSymbol(parameterType)
            : list.Construct(parameterType);
    }
}
