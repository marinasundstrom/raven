using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class PESpecialTypeContractTests
{
    [Theory]
    [InlineData("System.Object", SpecialType.System_Object)]
    [InlineData("System.Int32", SpecialType.System_Int32)]
    [InlineData("System.String", SpecialType.System_String)]
    [InlineData("System.Void", SpecialType.System_Void)]
    [InlineData("System.Array", SpecialType.System_Array)]
    [InlineData("System.Nullable`1", SpecialType.System_Nullable_T)]
    [InlineData("System.ValueTuple`8", SpecialType.System_ValueTuple_TRest)]
    [InlineData("System.Threading.Tasks.Task`1", SpecialType.System_Threading_Tasks_Task_T)]
    [InlineData("System.Concurrency.Tasks.Task`1", SpecialType.System_Threading_Tasks_Task_T)]
    [InlineData("System.Collections.Generic.IEnumerable`1", SpecialType.System_Collections_Generic_IEnumerable_T)]
    [InlineData("System.Runtime.CompilerServices.IsVolatile", SpecialType.System_Runtime_CompilerServices_IsVolatile)]
    [InlineData("System.Runtime.CompilerServices.AsyncTaskMethodBuilder`1", SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T)]
    [InlineData("system.Int32", SpecialType.None)]
    [InlineData("System.Tuple`2", SpecialType.None)]
    [InlineData("Unknown", SpecialType.None)]
    [InlineData(null, SpecialType.None)]
    public void MetadataNamesUseOrdinalClassification(string? name, SpecialType expected)
        => Assert.Equal(expected, PESpecialTypeFacts.Classify(name, false));

    [Fact]
    public void ProviderSelectedAsyncIdentityTakesPrecedence()
    {
        Assert.Equal(SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine,
            PESpecialTypeFacts.Classify("Custom.AsyncStateMachine", true));
        Assert.Equal(SpecialType.None, PESpecialTypeFacts.Classify("Custom.AsyncStateMachine", false));
    }
}
