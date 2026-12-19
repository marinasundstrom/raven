namespace Raven.CodeAnalysis;

public partial class Compilation : AwaitlessAsyncServices, RuntimeAsyncServices
{
    RuntimeIterationContract? AsyncReturnTypeServices.RuntimeIterationContract => Options.RuntimeIterationContract;
}
