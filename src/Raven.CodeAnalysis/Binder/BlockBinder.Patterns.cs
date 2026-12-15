using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : PatternBindingServices
{
    TypeSymbol PatternBindingServices.BooleanType => Compilation.GetSpecialType(SpecialType.System_Boolean);

    void PatternBindingServices.CachePattern(PatternSyntax syntax, BoundPattern pattern)
        => CacheBoundNode(syntax, pattern);

    public override BoundPattern BindPattern(PatternSyntax syntax, TypeSymbol? inputType = null)
        => PatternBinding.Bind(this, _diagnostics, syntax, inputType);

    private BoundExpression BindIsPatternExpression(IsPatternExpressionSyntax syntax)
        => PatternBinding.BindIs(this, _diagnostics, syntax);

    private BoundPattern BindPositionalPatternElement(PatternSyntax syntax, TypeSymbol? expectedType)
        => BindPattern(syntax, expectedType ?? Compilation.GetSpecialType(SpecialType.System_Object));

    private bool CanPatternMatchInputType(TypeSymbol inputType, TypeSymbol targetType)
        => PatternBinding.CanMatch(this, UnwrapAlias(inputType), UnwrapAlias(targetType));

    private BoundSingleVariableDesignator? BindSingleVariableDesignation(SingleVariableDesignationSyntax single)
        => VariablePatternBinding.BindStandalone(this, _diagnostics, single) as BoundSingleVariableDesignator;

    private MethodSymbol? FindDeconstructMethod(TypeSymbol inputType, int parameterCount)
        => DeconstructLookup.Find(this, inputType, parameterCount).Method;

    private static int GetDeconstructParameterOffset(MethodSymbol method)
        => method.IsExtensionMethod ? 1 : 0;
}
