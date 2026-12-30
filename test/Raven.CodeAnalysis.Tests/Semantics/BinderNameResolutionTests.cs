using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Host = Raven.CodeAnalysis.NameResolutionHost;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class BinderNameResolutionTests
{
    [Theory]
    [InlineData("LookupSymbol")]
    [InlineData("LookupNamespace")]
    [InlineData("LookupType")]
    [InlineData(null)]
    public void IdentifierStopsAtFirstMatch(string? match)
    {
        var host = Make<Host>(SymbolKind.Assembly, "Binder");
        Symbol? expected = null;
        foreach (var method in new[] { "LookupSymbol", "LookupNamespace", "LookupType" })
        {
            if (method == match)
                expected = method == "LookupNamespace"
                    ? Make<NamespaceSymbol>(SymbolKind.Namespace, "Item")
                    : Named("Library", "Item");
            Set(host, method, new Func<object?[]?, object?>(args =>
            {
                Assert.Equal("Item", Assert.Single(args!));
                return method == match ? expected : null;
            }));
            ((IdentityProxy)host).ReadOnce.Add(method);
            if (method == match)
                break;
        }

        Assert.Same(expected, ResolveName(host, Parse("Item")));
    }

    [Theory]
    [InlineData("Box<int>")]
    [InlineData("Library.Box")]
    public void SuccessfulProbeWinsWithoutNamespaceLookup(string name)
    {
        var syntax = Parse(name);
        var type = Named("Library", "Box");
        var host = CreateHost(out var diagnostics);
        Set(host, "BindTypeSyntax", new Func<object?[]?, object?>(args =>
        {
            Assert.True(diagnostics.IsReportingDisabled);
            Assert.Same(syntax, args![0]);
            Assert.Null(args[1]);
            diagnostics.Report(CreateTypeResolutionFailureDiagnostic(Failure(), syntax));
            return new ResolveTypeResult { ResolvedType = type };
        }));

        Assert.Same(type, ResolveName(host, syntax));
        Assert.False(diagnostics.IsReportingDisabled);
        Assert.True(diagnostics.IsEmpty);
    }

    [Fact]
    public void FailedProbeRestoresReportingBeforeNamespaceFallback()
    {
        var host = CreateHost(out var diagnostics);
        var root = Make<NamespaceSymbol>(SymbolKind.Namespace, "Root");
        var nested = Make<NamespaceSymbol>(SymbolKind.Namespace, "Nested");
        var leaf = Make<NamespaceSymbol>(SymbolKind.Namespace, "Leaf");
        Set(host, "BindTypeSyntax", Failure());
        Set(host, "LookupNamespace", new Func<object?[]?, object?>(args =>
        {
            Assert.False(diagnostics.IsReportingDisabled);
            Assert.Equal("Root", Assert.Single(args!));
            return root;
        }));
        Set(root, "LookupNamespace", nested);
        Set(nested, "LookupNamespace", leaf);

        Assert.Same(leaf, ResolveName(host, Parse("Root.Nested.Leaf")));
        Assert.True(diagnostics.IsEmpty);
    }

    [Theory]
    [InlineData("Root.Box<int>")]
    [InlineData("Box<int>")]
    public void GenericSegmentsCannotBeNamespaces(string source)
    {
        var host = CreateHost(out _);
        Set(host, "BindTypeSyntax", Failure());
        Assert.Null(ResolveName(host, Parse(source)));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NamedTypeQueryPreservesOptionsAndReportingPolicy(bool report)
    {
        var host = CreateHost(out var diagnostics);
        var options = new TypeResolutionOptions { ImportedScopesOverride = [] };
        var syntax = Parse("Missing");
        Set(host, "BindTypeSyntax", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal(!report, diagnostics.IsReportingDisabled);
            Assert.Same(syntax, args![0]);
            Assert.Same(options, args[1]);
            return Failure();
        }));

        Assert.Null(BindNamedType(host, syntax, options, report));
        Assert.False(diagnostics.IsReportingDisabled);
        if (report)
            Assert.Equal("RAV0103", Assert.Single(diagnostics.AsEnumerable()).Id);
        else
            Assert.True(diagnostics.IsEmpty);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NamedTypeQueryReturnsTheBoundInstance(bool report)
    {
        var host = CreateHost(out var diagnostics);
        var type = Named("Library", "Item");
        Set(host, "BindTypeSyntax", new ResolveTypeResult { ResolvedType = type });

        Assert.Same(type, BindNamedType(host, Parse("Item"), null, report));
        Assert.False(diagnostics.IsReportingDisabled);
        Assert.True(diagnostics.IsEmpty);
    }

    [Fact]
    public void ThrowingProbeRestoresTheEnclosingScope()
    {
        var host = CreateHost(out var diagnostics);
        Set(host, "BindTypeSyntax", new Func<object?[]?, object?>(_ => throw new OperationCanceledException()));
        using (diagnostics.CreateNonReportingScope())
        {
            Assert.Throws<OperationCanceledException>(() => ResolveName(host, Parse("A.B")));
            Assert.True(diagnostics.IsReportingDisabled);
        }
        Assert.False(diagnostics.IsReportingDisabled);
    }

    private static Host CreateHost(out DiagnosticBag diagnostics)
    {
        var host = Make<Host>(SymbolKind.Assembly, "Binder");
        diagnostics = new DiagnosticBag();
        Set(host, "get_Diagnostics", diagnostics);
        return host;
    }

    private static ResolveTypeResult Failure() =>
        new() { Failed = true, ResolvedType = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error) };

    private static NameSyntax Parse(string text) =>
        SyntaxTree.ParseText($"let item: {text} = null").GetRoot().DescendantNodes().OfType<NameSyntax>().First();
}
