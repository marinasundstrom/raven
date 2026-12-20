namespace Raven.CodeAnalysis;

public partial class Compilation : PortableLoopContext
{
    BinaryOperatorServices PortableLoopContext.Operators => this;
    bool PortableLoopContext.HasIterationContract => Options.RuntimeIterationContract is not null;
}
