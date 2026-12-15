namespace Raven.CodeAnalysis;

public partial class Compilation : AwaitlessAsyncServices
{
    RuntimeIterationContract? AsyncReturnTypeServices.RuntimeIterationContract => Options.RuntimeIterationContract;
}
