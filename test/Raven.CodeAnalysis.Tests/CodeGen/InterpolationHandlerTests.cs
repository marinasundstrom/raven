using System.IO;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class InterpolationHandlerTests
{
    [Theory]
    [InlineData(true, "2/2:[0112/2")]
    [InlineData(false, "2/2:/0")]
    public void ReceiverControlsHoleEvaluation(bool enabled, string expected) =>
        Assert.Equal(expected, Run("return logger.Write(\"[${logger.Next():D2}1${logger.Next()}\")", enabled));

    [Fact]
    public void FalseAppendSkipsRemainingHoles() =>
        Assert.Equal("4/1:stop/0", Run("return logger.Write(\"stop${logger.Next()}\")", true));

    [Theory]
    [InlineData(true, "4/2:2stop/2")]
    [InlineData(false, "4/2:/1")]
    public void MidstreamStopPreservesEarlierEffectsAndEvaluatesReceiverOnce(bool enabled, string expected) =>
        Assert.Equal(expected, Run("return logger.GetReceiver().Write(\"${logger.Next()}stop${logger.Next()}\")", enabled));

    [Theory]
    [InlineData(true, "1/1:x1")]
    [InlineData(false, "1/1:")]
    public void ForwardsEarlierArgument(bool enabled, string expected) =>
        Assert.Equal(expected, Run("return HandlerFixture.Choose(enabled, \"x${logger.Next()}\")", enabled));

    [Fact]
    public void StoredStringsChooseStringOverload() =>
        Assert.Equal("string:x1", Run("let text = \"x${logger.Next()}\"\n return logger.Write(text)", false));

    [Fact]
    public void FrameworkStringBuilderConsumesRefHandler() =>
        Assert.Equal("n= 01", Run("let builder = System.Text.StringBuilder()\n return builder.Append(\"n=${logger.Next(),3:D2}\").ToString()", true));

    [Theory]
    [InlineData(false, "1/1:/1")]
    [InlineData(true, "1/1:x2/2")]
    public void RefHandlerReusesTheEvaluatedReceiver(bool enabled, string expected) =>
        Assert.Equal(expected, Run("return logger.GetReceiver().ByRef(\"x${logger.Next()}\")", enabled));

    [Theory]
    [InlineData(false, "1/1:/1")]
    [InlineData(true, "1/1:x2/2")]
    public void ForwardingEvaluatesTheOriginalArgumentOnce(bool enabled, string expected) =>
        Assert.Equal(expected, Run("let value = HandlerFixture.Choose(logger.GetEnabled(), \"x${logger.Next()}\")\n return \"${value}/${logger.Reads}\"", enabled));

    [Theory]
    [InlineData(false, "1/1:/1")]
    [InlineData(true, "1/1:x2/2")]
    public void ParenthesizedInterpolationPreservesForwardingAndShortCircuiting(bool enabled, string expected) =>
        Assert.Equal(expected, Run("""
            let value = HandlerFixture.Choose(logger.GetEnabled(), (("x${logger.Next()}")))
            return "${value}/${logger.Reads}"
            """, enabled));

    [Theory]
    [InlineData(true, "1/1:x2/2")]
    [InlineData(false, "1/1:/1")]
    public void ExtensionForwardsReceiver(bool enabled, string expected) =>
        Assert.Equal(expected, Run("return logger.GetReceiver().WriteExtension(\"x${logger.Next()}\")", enabled));

    private static object? Run(string body, bool enabled)
    {
        var tree = SyntaxTree.ParseText($$"""
            import Raven.ExtensionMethodsFixture.*
            public class Example {
                public static func Run(enabled: bool) -> string {
                    let logger = HandlerFixture(enabled)
                    {{body}}
                }
            }
            """);
        var compilation = Compilation.Create("HandlerCall", [tree], TestMetadataReferences.DefaultWithExtensionMethods,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        return loaded.Assembly.GetType("Example")!.GetMethod("Run")!.Invoke(null, [enabled]);
    }
}
