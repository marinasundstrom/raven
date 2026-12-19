namespace Raven.CodeAnalysis;

public partial class Compilation : AwaitlessAsyncServices, RuntimeAsyncServices, AsyncProtectedRegionServices
{
    RuntimeIterationContract? AsyncReturnTypeServices.RuntimeIterationContract => Options.RuntimeIterationContract;
}
