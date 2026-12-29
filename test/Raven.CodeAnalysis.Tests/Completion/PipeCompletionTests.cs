using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class PipeCompletionTests
{
    [Theory]
    [InlineData("1 |> ~", "", "")]
    [InlineData("1 |> Wr~ong", "Wr", "Wrong")]
    [InlineData("1 |> Wr~ong(2)", "Wr", "Wrong")]
    [InlineData("1 |> @if~fy", "if", "@iffy")]
    [InlineData("1 |> First() |> Sec~ond", "Sec", "Second")]
    public void DirectStageFiltersByCaretAndReplacesOnlyTheName(string marked, string prefix, string replacement)
    {
        var site = Parse(marked)!.Value;
        Assert.Equal(prefix, site.Prefix);
        Assert.Equal(replacement, site.Pipe.SyntaxTree!.GetText().ToString(site.ReplacementSpan));
        Assert.Equal(marked.IndexOf('~') - prefix.Length - (replacement.StartsWith('@') ? 1 : 0), site.ReplacementSpan.Start);
    }

    [Theory]
    [InlineData("x~ |> Call")]
    [InlineData("1 |> Call(a~rg)")]
    [InlineData("1 |> Helpers.Wr~ap")]
    [InlineData("1 + Wr~ap")]
    public void OtherIdentifiersKeepTheirOwnCompletionContext(string marked)
        => Assert.Null(Parse(marked));

    [Theory]
    [InlineData("System.Int32", RefKind.None, true)]
    [InlineData("System.Int64", RefKind.None, true)]
    [InlineData("System.String", RefKind.None, false)]
    [InlineData("System.Int32", RefKind.Ref, false)]
    [InlineData("System.Int32", RefKind.Out, false)]
    public void FunctionsUseTheFirstParameterOnce(string target, RefKind kind, bool expected)
    {
        var compilation = CreateCompilation();
        var input = compilation.GetTypeByMetadataName("System.Int32")!;
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", compilation.GetTypeByMetadataName(target)!);
        Set(parameter, "get_RefKind", kind);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Wrap");
        Set(method, "get_IsExtensionMethod", false);
        Set(method, "get_IsConstructor", false);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        ((IdentityProxy)(object)method).ReadOnce.Add("get_Parameters");

        Assert.Equal(expected, Parse("1 |> W~")!.Value.Accepts(compilation, input, method));
    }

    [Fact]
    public void APropertyStageMustBeWritableAndCannotHaveAnArgumentList()
    {
        var compilation = CreateCompilation();
        var input = compilation.GetTypeByMetadataName("System.Int32")!;
        var property = Make<PropertySymbol>(SymbolKind.Property, "Value");
        Set(property, "get_Type", input);
        Set(property, "get_IsIndexer", false);
        Set(property, "get_IsMutable", true);
        Set(property, "get_SetMethod", null);
        Set(property, "GetAttributes", ImmutableArray<AttributeData>.Empty);
        var stage = Parse("1 |> V~")!.Value;
        Assert.True(stage.Accepts(compilation, input, property));
        Assert.False(Parse("1 |> V~()")!.Value.Accepts(compilation, input, property));
        Set(property, "get_IsMutable", false);
        Assert.False(stage.Accepts(compilation, input, property));
    }

    [Fact]
    public void NullReceiverUsesTheSetterInputContract()
    {
        var compilation = CreateCompilation();
        var property = Make<PropertySymbol>(SymbolKind.Property, "Value");
        Set(property, "get_Type", compilation.GetTypeByMetadataName("System.String")!);
        Set(property, "get_IsIndexer", false);
        Set(property, "get_IsMutable", true);
        Set(property, "get_SetMethod", null);
        var stage = Parse("null |> V~")!.Value;

        var allow = compilation.GetTypeByMetadataName("System.Diagnostics.CodeAnalysis.AllowNullAttribute")!;
        var attribute = new AttributeData(allow, Make<MethodSymbol>(SymbolKind.Method, ".ctor"), [], [], null);
        Set(property, "GetAttributes", ImmutableArray.Create(attribute));
        Assert.True(stage.Accepts(compilation, compilation.NullTypeSymbol, property));
        Set(property, "GetAttributes", ImmutableArray<AttributeData>.Empty);
        Assert.False(stage.Accepts(compilation, compilation.NullTypeSymbol, property));
    }

    private static Compilation CreateCompilation() => Compilation.Create("test", [SyntaxTree.ParseText("")],
        [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
        new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

    private static PipeCompletion? Parse(string marked)
    {
        var tree = SyntaxTree.ParseText(marked.Replace("~", ""));
        var site = CompletionSite.Create(tree, marked.IndexOf('~'));
        return PipeCompletion.Create(site.Token, site.Position);
    }
}
