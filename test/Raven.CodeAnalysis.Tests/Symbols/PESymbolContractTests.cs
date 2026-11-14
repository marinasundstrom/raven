using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PESymbolContractTests : IDisposable
{
    private readonly string _directory = Path.Combine(Path.GetTempPath(), "RavenPEBase_" + Guid.NewGuid().ToString("N"));
    private string AssemblyPath => Path.Combine(_directory, "Library.dll");

    public PESymbolContractTests()
    {
        Directory.CreateDirectory(_directory);
        File.WriteAllBytes(AssemblyPath, [1]);
    }

    public void Dispose() => Directory.Delete(_directory, recursive: true);

    [Fact]
    public void NamespaceOwnersExposeImporterContractsAndCompletionRemainsExplicit()
    {
        var assembly = AssemblyOwner();
        var module = MetadataSymbolFixture.Make<ReflectionModuleSymbol>(SymbolKind.Module, "Module");
        var ns = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
        MetadataSymbolFixture.Set(ns, "get_ContainingAssembly", assembly);
        MetadataSymbolFixture.Set(ns, "get_ContainingModule", module);
        var symbol = new Stub(ns: ns);
        Assert.Same(assembly, symbol.AssemblyServices);
        Assert.Same(module, symbol.ModuleServices);
        Assert.False(symbol.IsCompleted);
        symbol.Complete();
        Assert.False(symbol.IsCompleted);
        symbol.IsCompleted = true;
        Assert.True(symbol.IsCompleted);
        Assert.Equal(Accessibility.Public, symbol.AccessibilityOf(typeof(string).GetField(nameof(string.Empty))!));
    }

    [Fact]
    public void MissingImporterOwnersRetainDescriptiveFailures()
    {
        var symbol = new Stub();
        Assert.Contains("PE assembly", Assert.Throws<InvalidOperationException>(() => symbol.AssemblyServices).Message);
        Assert.Contains("PE module", Assert.Throws<InvalidOperationException>(() => symbol.ModuleServices).Message);
    }

    [Fact]
    public void LogicalDocumentationIsCachedWithoutInvokingPhysicalFallback()
    {
        Xml("T:Logical", "Logical entry");
        var symbol = new Stub(AssemblyOwner(), fallback: () => throw new InvalidOperationException("Unexpected fallback"));
        var first = symbol.GetDocumentationComment();
        Assert.Contains("Logical entry", first!.Content);
        Xml("T:Logical", "Replacement entry");
        Assert.Same(first, symbol.GetDocumentationComment());
        Assert.Equal(1, symbol.MemberIdReads);
    }

    [Fact]
    public void PhysicalFallbackRunsOnceOnlyAfterLogicalMiss()
    {
        Xml("T:Physical", "Physical entry");
        var calls = 0;
        var symbol = new Stub(AssemblyOwner(), fallback: () => { calls++; return "T:Physical"; });
        var first = symbol.GetDocumentationComment();
        Assert.Contains("Physical entry", first!.Content);
        Assert.Same(first, symbol.GetDocumentationComment());
        Assert.Equal(1, calls);
        Assert.Equal(1, symbol.MemberIdReads);
    }

    [Fact]
    public void MissingDocumentationIsCachedWithoutResolvingFallback()
    {
        var symbol = new Stub(AssemblyOwner(), fallback: () => throw new InvalidOperationException("Unexpected fallback"));
        Assert.Null(symbol.GetDocumentationComment());
        Xml("T:Logical", "Appeared later");
        Assert.Null(symbol.GetDocumentationComment());
        Assert.Equal(1, symbol.MemberIdReads);
    }

    [Theory]
    [InlineData("")]
    [InlineData(" ")]
    public void MissingExplicitPathFallsBackToAssemblyLocation(string path)
    {
        Xml("T:Logical", "Location entry");
        var assembly = AssemblyOwner();
        MetadataSymbolFixture.Set(assembly, "get_AssemblyPath", path);
        MetadataSymbolFixture.Set(assembly, "GetAssemblyInfo", new LocatedAssembly(AssemblyPath));
        Assert.Contains("Location entry", new Stub(assembly).GetDocumentationComment()!.Content);
    }

    [Fact]
    public void UnavailableAssemblyLocationProducesNoDocumentation()
    {
        var assembly = AssemblyOwner();
        MetadataSymbolFixture.Set(assembly, "get_AssemblyPath", null);
        MetadataSymbolFixture.Set(assembly, "GetAssemblyInfo", new UnavailableAssembly());
        var symbol = new Stub(assembly);
        Assert.Null(symbol.GetDocumentationComment());
        Assert.Null(symbol.GetDocumentationComment());
        Assert.Equal(1, symbol.MemberIdReads);
    }

    [Fact]
    public void EmptyMemberIdentityDoesNotRequestAssemblyServices()
    {
        Assert.Null(new Stub(id: "").GetDocumentationComment());
    }

    private ReflectionAssemblySymbol AssemblyOwner()
    {
        var assembly = MetadataSymbolFixture.Make<ReflectionAssemblySymbol>(SymbolKind.Assembly, "Library");
        MetadataSymbolFixture.Set(assembly, "get_AssemblyPath", AssemblyPath);
        // The explicit path must prevent any GetAssemblyInfo call; the strict proxy rejects it.
        return assembly;
    }

    private void Xml(string id, string text)
        => File.WriteAllText(Path.ChangeExtension(AssemblyPath, ".xml"),
            $"<doc><members><member name='{id}'><summary>{text}</summary></member></members></doc>");

    private sealed class LocatedAssembly(string location) : Assembly
    {
        public override string Location => location;
    }

    private sealed class UnavailableAssembly : Assembly
    {
        public override string Location => throw new NotSupportedException();
    }

    private sealed class Stub(AssemblySymbol? assembly = null, string id = "T:Logical", Func<string?>? fallback = null,
        NamespaceSymbol? ns = null) : PESymbol(null, null, ns, [], addAsMember: false)
    {
        public override SymbolKind Kind => SymbolKind.Type;
        public override string Name => "Member";
        public override AssemblySymbol? ContainingAssembly => assembly ?? base.ContainingAssembly;
        public ReflectionAssemblySymbol AssemblyServices => PEContainingAssembly;
        public ReflectionModuleSymbol ModuleServices => PEContainingModule;
        public Accessibility AccessibilityOf(MemberInfo member) => MapAccessibility(member);
        public int MemberIdReads { get; private set; }
        internal override string DocumentationMemberId { get { MemberIdReads++; return id; } }
        internal override Func<string?>? DocumentationFallbackMemberId => fallback;
        public override void Accept(SymbolVisitor visitor) => visitor.DefaultVisit(this);
        public override TResult Accept<TResult>(SymbolVisitor<TResult> visitor) => visitor.DefaultVisit(this);
    }
}
