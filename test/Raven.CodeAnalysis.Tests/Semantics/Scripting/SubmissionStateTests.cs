using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using GlobalScope = Raven.CodeAnalysis.GlobalBinder;
using Scope = Raven.CodeAnalysis.SubmissionBinder;
using Services = Raven.CodeAnalysis.Scripting.SubmissionServices;
using State = Raven.CodeAnalysis.Scripting.SubmissionCompilationState;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class SubmissionStateTests
{
    [Fact]
    public void ShadowingAllocatesANewSlotAndRetainsOverloads()
    {
        var first = Local("value", "First");
        var replacement = Local("value", "Second");
        var other = Local("other", "Second");
        var read = Make<MethodSymbol>(SymbolKind.Method, "Read");
        var overload = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(read, "get_ContainingAssembly", null);
        Set(overload, "get_ContainingAssembly", null);
        var original = new State(new Host(first, read));
        var host = new Host(replacement, replacement, other, overload) { Previous = original };
        var current = new State(host);
        var next = new State(new Host { Previous = current });

        Assert.Equal(3, next.VariableCount);
        Assert.True(original.TryGetVariable(first, out var saved));
        Assert.Equal(0, saved.Slot);
        Assert.True(current.TryGetVariable(replacement, out var shadow));
        Assert.Equal(1, shadow.Slot);
        Assert.True(current.TryGetVariable(other, out var added));
        Assert.Equal(2, added.Slot);
        Assert.False(current.TryGetVariable(first, out _));
        var declarations = next.GetPreviousDeclarations();
        Assert.True(current.GetVisibleDeclarations().Equals(declarations));
        var root = new GlobalScope(Compilation.Create("Next"), GlobalBinderTests.CreateRuntime(false));
        var binder = new Scope(root, declarations);
        Assert.Same(shadow, Assert.Single(binder.LookupSubmissionSymbols("value")));
        Assert.Empty(binder.LookupSubmissionSymbols("Value"));
        Assert.Collection(binder.LookupSubmissionSymbols("Read"),
            item => Assert.Same(read, item), item => Assert.Same(overload, item));
        Assert.Equal(4, binder.GetSubmissionSymbols().Length);
        Assert.Equal(1, host.Queries);
    }

    [Fact]
    public void ConcurrentReadersObserveTheSameSlotAndDeclarations()
    {
        var local = Local("x", "Shared");
        var host = new Host(local);
        var state = new State(host);
        Parallel.For(0, 32, _ =>
        {
            Assert.True(state.TryGetVariable(local, out var variable));
            Assert.Same(variable, Assert.Single(state.GetVisibleDeclarations()));
            Assert.Equal(1, state.VariableCount);
        });
        Assert.Equal(1, host.Queries);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void EmittedReferenceFromAnEarlierSubmissionResolvesMatchingOverload(bool resolved)
    {
        var original = Method(RefKind.None);
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "First");
        Set(original, "get_ContainingAssembly", assembly);
        Set(original, "get_ContainingType", Named("First", "Program"));
        var first = new State(new Host(original) { Assembly = assembly });
        var reference = MetadataReference.CreateFromFile("first.dll");
        var second = new State(new Host { Previous = first, PreviousReference = reference });
        var target = Method(RefKind.None);
        var imported = Named("Imported", "Program");
        Set(imported, "GetMembers", ImmutableArray.Create<Symbol>(Method(RefKind.Ref), target));
        var metadata = Make<AssemblySymbol>(SymbolKind.Assembly, "Imported");
        Set(metadata, "GetTypeByMetadataName", imported);
        var host = new Host { Previous = second, Reference = reference, Imported = resolved ? metadata : null };
        var current = new State(host);

        Assert.Same(resolved ? target : original, Assert.Single(current.GetPreviousDeclarations()));
        Assert.Same(original, Assert.Single(first.GetVisibleDeclarations()));
        Assert.True(current.IsPreviousAssembly(assembly));
        Assert.False(current.IsPreviousAssembly(null));
        Assert.Equal(0, host.Queries);
    }

    private static SourceLocalSymbol Local(string name, string owner)
    {
        var type = Named("Lib", "Value");
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", 0);
        return new SourceLocalSymbol(name, type, true, Make<Symbol>(SymbolKind.Method, owner), null, null, [], []);
    }

    private static MethodSymbol Method(RefKind kind)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Read");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", Named("Lib", "Value"));
        Set(parameter, "get_RefKind", kind);
        Set(method, "get_Arity", 0);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        return method;
    }

    private sealed class Host(params Symbol[] declarations) : Services
    {
        private int _queries;
        public int Queries => _queries;
        public State? Previous { get; init; }
        public MetadataReference? PreviousReference { get; init; }
        public AssemblySymbol Assembly { get; init; } = Make<AssemblySymbol>(SymbolKind.Assembly, "Submission");
        public MetadataReference? Reference { get; init; }
        public AssemblySymbol? Imported { get; init; }

        public AssemblySymbol? ResolveReference(MetadataReference reference)
        {
            Assert.Same(Reference, reference);
            return Imported;
        }

        public IEnumerable<Symbol> GetDeclarations()
        {
            Interlocked.Increment(ref _queries);
            return declarations;
        }
    }
}
