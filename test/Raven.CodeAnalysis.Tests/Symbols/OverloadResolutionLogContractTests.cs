using System.Collections.Immutable;
using System.IO;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadResolutionLogContractTests
{
    [Fact]
    public void EmptyEntryWritesAndFlushesOneCompleteRecord()
    {
        var writer = new TrackingWriter();
        using var log = new OverloadResolutionLog(writer, false);
        log.Log(new(null, null, default, default, null, default));
        Assert.Equal("# Overload resolution" + Environment.NewLine + Environment.NewLine, writer.ToString());
        Assert.Equal(1, writer.FlushCount);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DisposalFollowsWriterOwnership(bool ownsWriter)
    {
        var writer = new TrackingWriter();
        new OverloadResolutionLog(writer, ownsWriter).Dispose();
        Assert.Equal(ownsWriter, writer.Disposed);
    }

    [Fact]
    public void NullWriterIsRejected()
        => Assert.Throws<ArgumentNullException>(() => new OverloadResolutionLog(null!, false));

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NullableArgumentsAndComparisonDetailsHaveStableText(bool ambiguous)
    {
        var writer = new TrackingWriter();
        using var log = new OverloadResolutionLog(writer, false);
        var method = Method("Run");
        var comparison = new OverloadArgumentComparisonLog(null, RefKind.Ref, null, null,
            OverloadArgumentComparisonResult.ConversionFailed, "incompatible");
        var candidate = new OverloadCandidateLog(method, null, OverloadCandidateStatus.ArgumentMismatch,
            7, true, true, ambiguous, [comparison]);
        log.Log(new(null, null, [new("value", RefKind.Out, null, null)], [candidate], method, [method]));
        var text = writer.ToString();
        Assert.Contains("  - value: out <null>", text);
        Assert.Contains($" [extension] [{(ambiguous ? "Ambiguous" : "Best")}/ArgumentMismatch, Score=7]", text);
        Assert.Contains("<unnamed>: ref <null> <- <null> [ConversionFailed: incompatible]", text);
        Assert.Contains("Selected: ", text);
        Assert.Contains("Ambiguous set:", text);
    }

    [Fact]
    public void ConstructedCandidatesAndSelectionIncludeTypeArguments()
    {
        var original = Method("Original");
        var constructed = Method("Constructed");
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, "Int32", TypeKind.Struct);
        Set(type, "get_SpecialType", SpecialType.System_Int32);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsValueType", true);
        Set(type, "get_Arity", 0);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsUnionCase", false);
        Set(type, "ToFullyQualifiedMetadataName", "System.Int32");
        Set(constructed, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(type));
        Set(constructed, "get_TypeParameters", ImmutableArray.Create(Parameter("T", 0)));
        var writer = new TrackingWriter();
        using var log = new OverloadResolutionLog(writer, false);
        log.Log(new(null, type, [new(null, RefKind.None, type, null)],
            [new(original, constructed, OverloadCandidateStatus.Applicable, null, false, true, false, default)],
            constructed, default));
        var text = writer.ToString();
        Assert.Contains("Receiver: int", text);
        Assert.Contains("  - int", text);
        Assert.Contains("Constructed<int>() [TypeArgs: int] [Best/Applicable]", text);
        Assert.Contains("Selected: Constructed<int>() [TypeArgs: int]", text);
        Assert.DoesNotContain("Original", text);
        Assert.DoesNotContain("Score=", text);
    }

    [Fact]
    public void CallLocationUsesOneBasedCoordinates()
    {
        var tree = SyntaxTree.ParseText("\nFoo()", path: "input.rvn");
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var writer = new TrackingWriter();
        using var log = new OverloadResolutionLog(writer, false);
        log.Log(new(call, null, default, default, null, default));
        Assert.Contains("Call: InvocationExpression @ input.rvn(2,1)", writer.ToString());
    }

    [Fact]
    public void RecordsRetainEqualityAndWithCopySemantics()
    {
        var argument = new OverloadArgumentLog("x", RefKind.None, null, null);
        Assert.Equal(argument, new OverloadArgumentLog("x", RefKind.None, null, null));
        Assert.Equal(argument.GetHashCode(), new OverloadArgumentLog("x", RefKind.None, null, null).GetHashCode());
        Assert.NotEqual(argument, argument with { Name = "y" });
        var entry = new OverloadResolutionLogEntry(null, null, default, default, null, default);
        Assert.Equal(entry, entry with { });
        Assert.NotSame(entry, entry with { });
        var (name, kind, type, syntax) = argument;
        Assert.Equal("x", name);
        Assert.Equal(RefKind.None, kind);
        Assert.Null(type);
        Assert.Null(syntax);
    }

    [Fact]
    public void ConcurrentCallsPreserveWholeRecords()
    {
        var writer = new TrackingWriter();
        using var log = new OverloadResolutionLog(writer, false);
        Parallel.For(0, 20, i => log.Log(new(null, null, [new(i.ToString(), RefKind.None, null, null)], default, null, default)));
        var records = writer.ToString().Split("# Overload resolution", StringSplitOptions.RemoveEmptyEntries);
        Assert.Equal(20, records.Length);
        for (var i = 0; i < 20; i++)
            Assert.Single(records.Where(record => record.Contains($"  - {i}: <null>" + Environment.NewLine)));
        Assert.Equal(20, writer.FlushCount);
    }

    private static MethodSymbol Method(string name)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_MethodKind", MethodKind.Ordinary);
        Set(method, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(method, "get_IsStatic", true);
        Set(method, "get_IsConstructor", false);
        Set(method, "get_IsLambda", false);
        Set(method, "get_ExplicitInterfaceImplementations", ImmutableArray<MethodSymbol>.Empty);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        return method;
    }

    private sealed class TrackingWriter : StringWriter
    {
        internal int FlushCount { get; private set; }
        internal bool Disposed { get; private set; }
        public override void Flush() => FlushCount++;
        protected override void Dispose(bool disposing)
        {
            Disposed = true;
            base.Dispose(disposing);
        }
    }
}
