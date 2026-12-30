namespace Raven.CodeAnalysis;

internal interface MethodConstraintServices
{
    bool SatisfiesTypeConstraint(TypeSymbol argument, TypeSymbol constraint);
}
