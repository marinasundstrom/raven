using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Inference = Raven.CodeAnalysis.TopLevelResultInference;
using Services = Raven.CodeAnalysis.TopLevelResultServices;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class TopLevelResultInferenceTests
{
    [Theory]
    [InlineData("return .Ok", "Unit", "Object")]
    [InlineData("return .Ok()", "Unit", "Object")]
    [InlineData("return .Failure()", "Unit", "Unit")]
    [InlineData("return .Error(problem)", "Unit", "problem")]
    [InlineData(".Ok(value)", "value", "Object")]
    [InlineData("if true { return .Ok(value) }\nreturn .Failure(problem)", "value", "problem")]
    [InlineData(".Ok(value)\nreturn .Ok(value)", "value", "Object")]
    [InlineData("return .Ok(missing)", "Unit", "Object")]
    [InlineData("return .Ok(optional)", "value", "Object")]
    public void InfersBothArgumentsAndDefaultsAbsentPayloads(string source, string ok, string error)
    {
        var host = new Host();
        Assert.Same(host.Result, Infer(host, source));
        Assert.Equal([ok, error], host.Arguments.Select(type => type.Name));
        Assert.False(host.Diagnostics.IsReportingDisabled);
        Assert.Equal(0, host.MetadataLookups);
    }

    [Theory]
    [InlineData("func Nested() { return .Ok(value) }")]
    [InlineData("let f = func() { return .Failure(problem) }")]
    [InlineData("return Result.Ok(value)")]
    [InlineData("return .Other(value)")]
    [InlineData("return .ok(value)")]
    [InlineData("return 1")]
    public void IgnoresNestedFunctionsAndUnrelatedExpressions(string source)
    {
        var host = new Host();
        Assert.Null(Infer(host, source));
        Assert.False(host.Diagnostics.IsReportingDisabled);
        Assert.Equal(0, host.Bindings);
        Assert.Equal(0, host.Lookups);
    }

    [Theory]
    [InlineData(2, true)]
    [InlineData(1, false)]
    [InlineData(null, false)]
    public void WrongLocalArityFallsBackToBinaryMetadataDefinition(int? arity, bool success)
    {
        var host = new Host { Local = Named("Source", "Result") };
        Set(host.Local, "get_Arity", 1);
        if (arity is null)
            host.Metadata = null;
        else
            Set(host.Metadata!, "get_Arity", arity);
        Assert.Same(success ? host.Result : null, Infer(host, "return .Ok"));
        Assert.Equal(1, host.MetadataLookups);
    }

    private static TypeSymbol? Infer(Host host, string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.DoesNotContain(tree.GetDiagnostics(), item => item.Severity == DiagnosticSeverity.Error);
        return Inference.Infer(host, tree.GetRoot().Members.OfType<GlobalStatementSyntax>().ToArray());
    }

    private sealed class Host : Services
    {
        private readonly NamedTypeSymbol _value = Named("Core", "value");
        public DiagnosticBag Diagnostics { get; } = new();
        public NamedTypeSymbol Result { get; } = Named("Core", "Constructed");
        public NamedTypeSymbol Local { get; init; }
        public NamedTypeSymbol? Metadata { get; set; }
        public TypeSymbol[] Arguments { get; private set; } = [];
        public int Lookups { get; private set; }
        public int MetadataLookups { get; private set; }
        public int Bindings { get; private set; }

        public Host()
        {
            Local = Metadata = Named("Core", "Result");
            Set(Local, "get_Arity", 2);
            Set(Local, "Construct", (Func<object?[]?, object?>)(args =>
            {
                Arguments = (TypeSymbol[])args![0]!;
                return Result;
            }));
        }

        public TypeSymbol GetSpecialType(SpecialType type) => type switch
        {
            SpecialType.System_Unit => Named("Core", "Unit"),
            SpecialType.System_Object => Named("Core", "Object"),
            _ => throw new ArgumentOutOfRangeException(nameof(type))
        };

        public TypeSymbol? LookupType(string name)
        {
            Assert.False(Diagnostics.IsReportingDisabled);
            Assert.Equal("Result", name);
            Lookups++;
            return Local;
        }

        public NamedTypeSymbol? GetTypeByMetadataName(string name)
        {
            Assert.Equal("System.Result`2", name);
            MetadataLookups++;
            return Metadata;
        }

        public TypeSymbol? BindPayload(ExpressionSyntax expression)
        {
            Assert.True(Diagnostics.IsReportingDisabled);
            Bindings++;
            var name = Assert.IsType<IdentifierNameSyntax>(expression).Identifier.ValueText;
            if (name == "missing")
                return null;

            var type = name == "value" ? _value : Named("Core", name);
            Set(type, "get_IsNullable", name == "optional");
            Set(type, "get_UnderlyingSymbol", _value);
            return type;
        }
    }
}
