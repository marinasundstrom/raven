namespace Raven.CodeAnalysis;

public partial class Compilation : AsyncReturnTypeServices
{
    RuntimeIterationContract? AsyncReturnTypeServices.RuntimeIterationContract => Options.RuntimeIterationContract;
}
