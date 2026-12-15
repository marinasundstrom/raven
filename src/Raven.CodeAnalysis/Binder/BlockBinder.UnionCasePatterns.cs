using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : UnionCasePatternServices
{
    TypeSymbol UnionCasePatternServices.ErrorType => Compilation.ErrorTypeSymbol;

    TypeSymbol UnionCasePatternServices.UnitType => Compilation.GetSpecialType(SpecialType.System_Unit);

    BoundPattern UnionCasePatternServices.BindArgument(PatternSyntax syntax, TypeSymbol? expected)
        => BindPattern(syntax, expected);

    BoundDesignator? UnionCasePatternServices.BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type)
        => BindWholePatternDesignation(syntax, type);
}
