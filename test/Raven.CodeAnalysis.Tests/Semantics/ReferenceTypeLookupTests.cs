using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ReferenceTypeLookupTests
{
    [Theory]
    [InlineData("A.B.C.Type", "A.B", "A.B.C", "A.B.C")]
    [InlineData("A.B.C.Type", "A.B", "A.B.C.Other", "A.B")]
    [InlineData("A.B.C.Type", "A.Other", "A.B.Other", "A.B.Other")]
    [InlineData("A.B.C.Type", "A.Beta", "A.Alpha", "A.Alpha")]
    [InlineData("A.B.C.Type", "A.B.C.Type", "A.B.C.Other", "A.B.C.Type")]
    [InlineData("Unqualified", "Z", "A", "A")]
    public void SearchStopsAtTheFirstRankedMatch(string name, string first, string second, string expected)
    {
        var calls = new List<string>();
        var winner = Named(expected, name);
        var compilation = Create([first, second], (assembly, type) =>
        {
            Assert.Equal(name, type);
            calls.Add(assembly);
            return winner;
        });

        Assert.Same(winner, compilation.LookupReferenceType(name));
        Assert.Same(winner, compilation.LookupReferenceType(name));
        Assert.Equal([expected], calls);
    }

    [Fact]
    public void PreferredAssemblyIsCaseInsensitiveAndDoesNotPolluteOrdinaryHitsOrMisses()
    {
        var calls = new List<string>();
        var first = Named("Alpha", "N.Type");
        var second = Named("Beta", "N.Type");
        var compilation = Create(["Beta", "Alpha"], (assembly, type) =>
        {
            calls.Add(assembly);
            return type == "N.Type" ? (assembly == "Alpha" ? first : second) : null;
        });

        Assert.Same(second, compilation.LookupReferenceType("N.Type", "bETA"));
        Assert.Null(compilation.LookupReferenceType("N.Type", "Missing"));
        Assert.Same(first, compilation.LookupReferenceType("N.Type"));
        for (var i = 0; i < 2; i++)
        {
            Assert.Null(compilation.LookupReferenceType("N.Missing", "Alpha"));
            Assert.Null(compilation.LookupReferenceType("N.Missing"));
        }
        Assert.Equal(["Beta", "Alpha", "Alpha", "Alpha", "Beta"], calls);
    }

    [Fact]
    public void ScopedLookupPrefersQualifiedNameAndFallsBackToGlobal()
    {
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "Inner");
        Set(ns, "get_IsGlobalNamespace", false);
        Set(ns, "ToMetadataName", "Outer.Inner");
        var calls = new List<string>();
        var scoped = Named("Library", "Outer.Inner.Type");
        var fallback = Named("Library", "Other");
        var compilation = Create(["Library"], (_, name) =>
        {
            calls.Add(name);
            return name switch
            {
                "Outer.Inner.Type" => scoped,
                "Other" => fallback,
                _ => null
            };
        });

        Assert.Same(scoped, compilation.LookupReferenceType(ns, "Type"));
        Assert.Same(fallback, compilation.LookupReferenceType(ns, "Other"));
        Assert.Equal(["Outer.Inner.Type", "Outer.Inner.Other", "Other"], calls);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ImportTimeResultsAreProvisional(bool earlyHit)
    {
        var early = Named("First", "N.Type");
        var final = Named("N", "N.Type");
        var compilation = Create(["First", "N"], (assembly, _) => assembly == "N" ? final : earlyHit ? early : null,
            owner =>
            {
                Assert.Same(earlyHit ? early : null, owner.LookupReferenceType("N.Type"));
                Assert.Null(owner.LookupReferenceType("N.Type", "N"));
            });

        Assert.Same(final, compilation.LookupReferenceType("N.Type"));
        Assert.Same(final, compilation.LookupReferenceType("N.Type", "N"));
    }

    private static Compilation Create(string[] names, Func<string, string, NamedTypeSymbol?> lookup,
        Action<Compilation>? beforeSecond = null)
    {
        var services = new CompilationSetupTests.Services();
        var references = names.Select(name => MetadataReference.CreateFromFile(name + ".dll")).ToArray();
        var compilation = Compilation.Create("Test").AddReferences(references);
        services.Import = reference =>
        {
            var index = Array.IndexOf(references, reference);
            if (index == 1)
                beforeSecond?.Invoke(compilation);

            var name = names[index];
            var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, name);
            Set(assembly, "get_GlobalNamespace", services.Metadata.GlobalNamespace);
            Set(assembly, "GetTypeByMetadataName", new Func<object?[]?, object?>(args => lookup(name, (string)args![0]!)));
            return assembly;
        };
        compilation.EnsureSetup(services);
        return compilation;
    }
}
