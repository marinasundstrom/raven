using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface PatternBindingServices : PatternNameServices, VariablePatternServices, PropertyPatternServices,
    SequencePatternServices, DictionaryPatternServices, PatternOperatorServices
{
    TypeSymbol BooleanType { get; }
    void CachePattern(PatternSyntax syntax, BoundPattern pattern);
}

internal static class PatternBinding
{
    internal static BoundIsPatternExpression BindIs(PatternBindingServices services, DiagnosticBag diagnostics,
        IsPatternExpressionSyntax syntax)
    {
        var expression = services.BindOperand(syntax.Expression);
        var pattern = Bind(services, diagnostics, syntax.Pattern, expression.Type);
        return new BoundIsPatternExpression(expression, pattern, services.BooleanType);
    }

    internal static BoundPattern Bind(PatternBindingServices services, DiagnosticBag diagnostics,
        PatternSyntax syntax, TypeSymbol? input)
    {
        var bound = syntax switch
        {
            ConstantPatternSyntax constant => PatternNameBinding.BindConstant(services, diagnostics, constant, input),
            VariablePatternSyntax variable => VariablePatternBinding.Bind(services, diagnostics, variable, input),
            DeclarationPatternSyntax declaration => PatternNameBinding.BindDeclaration(services, diagnostics, declaration, input),
            PositionalPatternSyntax tuple => PositionalPatternBinding.Bind(services, diagnostics, tuple, input, null),
            SequencePatternSyntax sequence => SequencePatternBinding.Bind(services, diagnostics, sequence, input ?? services.Declarations.ObjectType, null),
            DictionaryPatternSyntax dictionary => DictionaryPatternBinding.Bind(services, diagnostics, dictionary, input ?? services.Declarations.ObjectType, null),
            MemberPatternSyntax member => ConstantPatternBinding.BindMember(services, diagnostics, member, input),
            NominalDeconstructionPatternSyntax nominal => NominalPatternDispatch.Bind(services, diagnostics, nominal, input),
            PropertyPatternSyntax property => PropertyPatternBinding.Bind(services, diagnostics, property, input),
            _ => PatternOperatorBinding.Bind(services, diagnostics, syntax, input)
        };

        services.CachePattern(syntax, bound);
        return bound;
    }

    internal static bool CanMatch(ConstantPatternServices services, TypeSymbol input, TypeSymbol target)
    {
        input = StripNullableReference(input);
        target = StripNullableReference(target);
        return input.TypeKind == TypeKind.Error || target.TypeKind == TypeKind.Error ||
            TypeCoverageHelper.CanTypeParameterMatchPattern(input, target) ||
            services.HasConversion(input, target) || services.HasConversion(target, input);
    }

    private static TypeSymbol StripNullableReference(TypeSymbol type)
        => type is NullableTypeSymbol { IsValueType: false } nullable ? nullable.UnderlyingType : type;
}
