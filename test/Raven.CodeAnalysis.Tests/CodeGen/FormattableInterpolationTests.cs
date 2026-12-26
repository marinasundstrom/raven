using System;
using System.Globalization;
using System.IO;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class FormattableInterpolationTests
{
    [Fact]
    public void ReturnCapturesTypedArgumentsInOrderAndDefersCulture()
    {
        var result = Assert.IsAssignableFrom<FormattableString>(Run("""
            public static func Run() -> System.FormattableString {
                let source = HandlerFixture(true)
                return "cost {${12.5:F2}} ${source.Next(),3} ${source.Next()}"
            }
            """));
        Assert.Equal("cost {{{0:F2}}} {1,3} {2}", result.Format);
        Assert.Equal(3, result.ArgumentCount);
        Assert.Equal(1, Assert.IsType<int>(result.GetArgument(1)));
        Assert.Equal(2, Assert.IsType<int>(result.GetArgument(2)));
        Assert.Equal("cost {12.50}   1 2", result.ToString(CultureInfo.InvariantCulture));
        Assert.Equal("cost {12,50}   1 2", result.ToString(CultureInfo.GetCultureInfo("fr-FR")));
    }

    [Fact]
    public void ExplicitInterfaceTargetRetainsOneArrayArgument()
    {
        var result = Assert.IsAssignableFrom<FormattableString>(Run("""
            public static func Run() -> System.IFormattable {
                let items: object[] = ["one", "two"]
                let message: System.IFormattable = "${items}"
                return message
            }
            """));
        Assert.Equal("{0}", result.Format);
        Assert.Equal(new object[] { "one", "two" }, Assert.IsType<object[]>(Assert.Single(result.GetArguments())));
    }

    [Theory]
    [InlineData("System.FormattableString", "string", "string")]
    [InlineData("string?", "System.FormattableString", "string?")]
    [InlineData("System.IFormattable?", "System.FormattableString?", "System.FormattableString?")]
    [InlineData("string", "System.FormattableString", "string")]
    [InlineData("System.FormattableString", "System.IFormattable", "System.FormattableString")]
    [InlineData("System.IFormattable", "System.FormattableString", "System.FormattableString")]
    [InlineData("System.Runtime.CompilerServices.DefaultInterpolatedStringHandler", "System.FormattableString", "System.Runtime.CompilerServices.DefaultInterpolatedStringHandler")]
    [InlineData("System.FormattableString", "System.Runtime.CompilerServices.DefaultInterpolatedStringHandler", "System.Runtime.CompilerServices.DefaultInterpolatedStringHandler")]
    public void DirectInterpolationSelectsOverload(string first, string second, string expected) =>
        Assert.Equal(expected, Run($$"""
            public static func Pick(value: {{first}}) -> string => "{{first}}"
            public static func Pick(value: {{second}}) -> string => "{{second}}"
            public static func Run() -> string => Pick("n=${7}")
            """));

    [Fact]
    public void FrameworkMethodReceivesConvertedArgument() =>
        Assert.Equal("007", Run("""
            public static func Run() -> string => System.FormattableString.Invariant("${7:D3}")
            """));

    [Fact]
    public void TypedLocalCanRenderWithExplicitCulture() =>
        Assert.Equal("cost 12,50", Run("""
            public static func Run() -> string {
                let amount = 12.5
                let message: System.FormattableString = "cost ${amount:F2}"
                return message.ToString(System.Globalization.CultureInfo.GetCultureInfo("fr-FR"))
            }
            """));

    [Fact]
    public void NullableDestinationRetainsNullArgument()
    {
        var result = Assert.IsAssignableFrom<FormattableString>(Run("""
            public static func Run() -> System.FormattableString? {
                let absent: string? = null
                return "value=${absent}${null}"
            }
            """));
        Assert.Equal(2, result.ArgumentCount);
        Assert.All(result.GetArguments(), Assert.Null);
        Assert.Equal("value=", result.ToString(CultureInfo.InvariantCulture));
    }

    [Fact]
    public void StoredStringsHaveNoImplicitCaptureConversion()
    {
        var compilation = Compile("""
            public static func Run() -> System.FormattableString {
                let text = "n=${7}"
                return text
            }
            """);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    private static Compilation Compile(string members) => Compilation.Create("FormattableInterpolation",
        [SyntaxTree.ParseText("import Raven.ExtensionMethodsFixture.*\npublic class Example {\n" + members + "\n}")],
        TestMetadataReferences.DefaultWithExtensionMethods, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

    private static object? Run(string members)
    {
        var compilation = Compile(members);
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        return loaded.Assembly.GetType("Example")!.GetMethod("Run")!.Invoke(null, null);
    }
}
