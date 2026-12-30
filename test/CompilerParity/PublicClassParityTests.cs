extern alias Seed;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Text;

using Bootstrap = Seed::Raven.CodeAnalysis;

namespace Raven.CompilerParity.Tests;

[Trait("Target", "DotNet")]
public sealed class PublicClassParityTests
{
    [Theory]
    [InlineData(typeof(Bootstrap.CompletionService), typeof(CompletionService))]
    [InlineData(typeof(Bootstrap.SyntaxReference), typeof(SyntaxReference))]
    [InlineData(typeof(Bootstrap.Text.SourceText), typeof(SourceText))]
    [InlineData(typeof(Bootstrap.Text.TextLine), typeof(TextLine))]
    [InlineData(typeof(Bootstrap.Text.TextLineCollection), typeof(TextLineCollection))]
    public void DotNet_PublicClassesPreserveInheritanceContract(Type seed, Type port)
    {
        Assert.NotSame(seed.Assembly, port.Assembly);
        Assert.Equal(seed.FullName, port.FullName);
        Assert.Equal(seed.IsSealed, port.IsSealed);
        Assert.Equal(seed.IsAbstract, port.IsAbstract);
    }
}
