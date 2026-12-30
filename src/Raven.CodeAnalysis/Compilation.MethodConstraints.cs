namespace Raven.CodeAnalysis;

public partial class Compilation : MethodConstraintServices
{
    bool MethodConstraintServices.SatisfiesTypeConstraint(TypeSymbol argument, TypeSymbol constraint)
        => RuntimeSelfTypes.SatisfiesConstraint(this, argument, constraint);
}
