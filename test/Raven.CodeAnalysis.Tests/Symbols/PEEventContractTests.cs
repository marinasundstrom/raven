using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEEventContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void TypeResolutionCachesResolvedOrErrorType(bool missing)
    {
        var provider = new Provider();
        provider.ResolvedType = missing ? null : MetadataSymbolFixture.Named("Events", "Example.Handler");
        var symbol = Create(typeof(Events).GetEvent(nameof(Events.Changed))!, provider);
        Assert.Same(provider.ResolvedType ?? provider.ErrorTypeSymbol, symbol.Type);
        Assert.Same(symbol.Type, symbol.Type);
        Assert.Equal(1, provider.TypeReads);
    }

    [Theory]
    [InlineData(nameof(Events.Changed), false)]
    [InlineData(nameof(Events.StaticChanged), true)]
    public void OrdinaryEventPreservesIdentityAndFlags(string name, bool isStatic)
    {
        var info = typeof(Events).GetEvent(name)!;
        var provider = new Provider();
        var symbol = Create(info, provider);
        Assert.Same(info, symbol.GetEventInfo());
        Assert.Equal(name, symbol.Name);
        Assert.Equal(name, symbol.MetadataName);
        Assert.Equal(SymbolKind.Event, symbol.Kind);
        Assert.Equal(Accessibility.Public, symbol.DeclaredAccessibility);
        Assert.Equal(isStatic, symbol.IsStatic);
        Assert.Empty(symbol.ExplicitInterfaceImplementations);
        Assert.Equal(0, provider.EventReads);
        Assert.EndsWith("." + name, symbol.DocumentationMemberId);
    }

    [Theory]
    [InlineData(typeof(int))]
    [InlineData(typeof(string))]
    public void ExplicitGenericEventMatchesConstructedInterfaceAndCachesResult(Type argument)
    {
        var handler = typeof(Action<>).MakeGenericType(argument);
        var info = typeof(ExplicitEvents).GetEvents(BindingFlags.NonPublic | BindingFlags.Instance)
            .Single(e => e.EventHandlerType == handler);
        var provider = new Provider { ResolvedEvent = MetadataSymbolFixture.Make<EventSymbol>(SymbolKind.Event, "Changed") };
        var symbol = Create(info, provider);
        Assert.Equal("Changed", symbol.Name);
        Assert.Equal(Accessibility.Private, symbol.DeclaredAccessibility);
        Assert.Same(provider.ResolvedEvent, Assert.Single(symbol.ExplicitInterfaceImplementations));
        Assert.Same(provider.ResolvedEvent, Assert.Single(symbol.ExplicitInterfaceImplementations));
        Assert.Equal(1, provider.EventReads);
        Assert.Equal(typeof(IEvents<>).MakeGenericType(argument), provider.LastEvent!.DeclaringType);
        Assert.Equal(handler, provider.LastEvent.EventHandlerType);
    }

    [Fact]
    public void UnresolvedExplicitEventIsOmittedAndCached()
    {
        var info = typeof(ExplicitEvents).GetEvents(BindingFlags.NonPublic | BindingFlags.Instance).First();
        var provider = new Provider();
        var symbol = Create(info, provider);
        Assert.Empty(symbol.ExplicitInterfaceImplementations);
        provider.ResolvedEvent = MetadataSymbolFixture.Make<EventSymbol>(SymbolKind.Event, "Changed");
        Assert.Empty(symbol.ExplicitInterfaceImplementations);
        Assert.Equal(1, provider.EventReads);
    }

    [Fact]
    public void AccessorReferencesCanBePopulatedAndCleared()
    {
        var symbol = Create(typeof(Events).GetEvent(nameof(Events.Changed))!, new Provider());
        Assert.Null(symbol.AddMethod);
        Assert.Null(symbol.RemoveMethod);
        var add = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "add_Changed");
        var remove = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "remove_Changed");
        symbol.AddMethod = add;
        symbol.RemoveMethod = remove;
        Assert.Same(add, symbol.AddMethod);
        Assert.Same(remove, symbol.RemoveMethod);
        symbol.AddMethod = null;
        symbol.RemoveMethod = null;
        Assert.Null(symbol.AddMethod);
        Assert.Null(symbol.RemoveMethod);
    }

    [Fact]
    public void GeneratedVisitorsDispatchToEvent()
    {
        var symbol = Create(typeof(Events).GetEvent(nameof(Events.Changed))!, new Provider());
        var visitor = new Visitor();
        symbol.Accept(visitor);
        Assert.Same(symbol, visitor.Seen);
        Assert.Same(symbol, symbol.Accept(new ReturningVisitor()));
    }

    private static PEEventSymbol Create(EventInfo info, Provider provider)
        => new(provider, info, MetadataSymbolFixture.Named("Events", "Example.Events"), []);

    private sealed class Provider : ReflectionEventTypeProvider
    {
        public TypeSymbol ErrorTypeSymbol { get; } = MetadataSymbolFixture.Named("Events", "Example.Error");
        public TypeSymbol? ResolvedType { get; set; }
        public EventSymbol? ResolvedEvent { get; set; }
        public EventInfo? LastEvent { get; private set; }
        public int TypeReads { get; private set; }
        public int EventReads { get; private set; }

        public TypeSymbol? ResolveType(EventInfo info)
        {
            TypeReads++;
            return ResolvedType;
        }

        public EventSymbol? ResolveEventSymbol(EventInfo info)
        {
            EventReads++;
            LastEvent = info;
            return ResolvedEvent;
        }
    }

    private sealed class Visitor : SymbolVisitor
    {
        public EventSymbol? Seen { get; private set; }
        public override void VisitEvent(EventSymbol symbol) => Seen = symbol;
    }

    private sealed class ReturningVisitor : SymbolVisitor<EventSymbol>
    {
        public override EventSymbol VisitEvent(EventSymbol symbol) => symbol;
    }

    public sealed class Events
    {
        public event Action? Changed { add { } remove { } }
        public static event Action? StaticChanged { add { } remove { } }
    }

    public interface IEvents<T>
    {
        event Action<T>? Changed;
    }

    public sealed class ExplicitEvents : IEvents<int>, IEvents<string>
    {
        event Action<int>? IEvents<int>.Changed { add { } remove { } }
        event Action<string>? IEvents<string>.Changed { add { } remove { } }
    }
}
