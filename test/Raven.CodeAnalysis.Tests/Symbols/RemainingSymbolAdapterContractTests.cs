using System.Collections.Immutable;

using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class RemainingSymbolAdapterContractTests
{
    [Fact]
    public void SubmissionResultHasLocalIdentityWithoutNamespaceRegistration()
    {
        var ns = Namespace(out var members);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Submit");
        Set(method, "get_ContainingNamespace", ns);
        var type = Make<TypeSymbol>(SymbolKind.Type, "Int32");
        var symbol = new SubmissionResultSymbol(type, method);
        Assert.Same(type, symbol.Type);
        Assert.Same(method, symbol.ContainingSymbol);
        Assert.Same(ns, symbol.ContainingNamespace);
        Assert.Equal("<submission-result>", symbol.Name);
        Assert.Equal(SymbolKind.Local, symbol.Kind);
        Assert.False(symbol.IsMutable);
        Assert.False(symbol.IsConst);
        Assert.Null(symbol.ConstantValue);
        Assert.Equal(ScopedKind.None, symbol.ScopedKind);
        Assert.Empty(members);
        Assert.Same(symbol, symbol.Accept(new LocalIdentityVisitor()));
    }

    [Fact]
    public void SubmissionVariableForwardsStateAndPreservesSourceIdentity()
    {
        var ns = Namespace(out var members);
        var original = Make<LocalSymbol>(SymbolKind.Local, "answer");
        var type = Make<TypeSymbol>(SymbolKind.Type, "Int32");
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Script");
        var module = Make<ModuleSymbol>(SymbolKind.Module, "Script");
        var syntax = SyntaxTree.ParseText("let answer = 42").GetRoot();
        var reference = syntax.GetReference();
        var location = syntax.GetLocation();
        Set(original, "get_ContainingNamespace", ns);
        Set(original, "get_Locations", ImmutableArray.Create(location));
        Set(original, "get_DeclaringSyntaxReferences", ImmutableArray.Create(reference));
        Set(original, "get_Type", type);
        Set(original, "get_ScopedKind", ScopedKind.None);
        Set(original, "get_IsMutable", false);
        Set(original, "get_IsConst", true);
        Set(original, "get_ConstantValue", 42);
        Set(original, "get_ContainingAssembly", assembly);
        Set(original, "get_ContainingModule", module);
        var symbol = new SubmissionVariableSymbol(original, 3);
        Assert.Equal(3, symbol.Slot);
        Assert.Same(original, symbol.OriginalVariable);
        Assert.Same(original, symbol.UnderlyingSymbol);
        Assert.Same(type, symbol.Type);
        Assert.Same(assembly, symbol.ContainingAssembly);
        Assert.Same(module, symbol.ContainingModule);
        Assert.Same(reference, Assert.Single(symbol.DeclaringSyntaxReferences));
        Assert.Same(location, Assert.Single(symbol.Locations));
        Assert.True(symbol.IsConst);
        Assert.False(symbol.IsMutable);
        Assert.Equal(42, symbol.ConstantValue);
        Set(original, "get_IsMutable", true);
        Assert.True(symbol.IsMutable);
        Assert.Empty(members);
        Assert.Same(symbol, symbol.Accept(new LocalIdentityVisitor()));
    }

    [Fact]
    public void MacroPreservesDescriptorAndPrefersDefinitionDocumentation()
    {
        var ns = Namespace(out var members);
        var descriptor = MacroFacts.GetDescriptor(new ExampleMacro("Definition documentation"));
        var implementation = Make<NamedTypeSymbol>(SymbolKind.Type, "Implementation");
        Set(implementation, "GetDocumentationComment", new Func<object?[]?, object?>(_ => throw new InvalidOperationException("Should not read fallback")));
        var result = Make<TypeSymbol>(SymbolKind.Type, "Result");
        var macro = new SynthesizedMacroSymbol("Alias", "Canonical", ["Alias", "Other"], descriptor, ns, implementation, result);
        Assert.Same(descriptor, macro.Descriptor);
        Assert.Equal("Alias", macro.MetadataName);
        Assert.Equal("Canonical", macro.CanonicalName);
        Assert.Equal(new[] { "Alias", "Other" }, macro.Aliases);
        Assert.Same(result, macro.ExpressionResultType);
        Assert.True(macro.IsStatic);
        Assert.True(macro.CanBeReferencedByName);
        Assert.Equal(MacroKind.Freestanding, macro.MacroKind);
        Assert.Equal(descriptor.ApplicationKind, macro.ApplicationKind);
        Assert.Equal(descriptor.InvocationTargets, macro.InvocationTargets);
        Assert.Equal(descriptor.AttachmentTargets, macro.Targets);
        Assert.Equal("Definition documentation", macro.GetDocumentationComment()!.RawText);
        Assert.Empty(members);
        Assert.Same(macro, macro.Accept(new DefaultIdentityVisitor()));
    }

    [Theory]
    [InlineData(null)]
    [InlineData("")]
    [InlineData("  ")]
    public void MacroDocumentationFallsBackAndAllowsMissingImplementation(string? documentation)
    {
        var descriptor = MacroFacts.GetDescriptor(new ExampleMacro(documentation));
        var implementation = Make<NamedTypeSymbol>(SymbolKind.Type, "Implementation");
        var fallback = DocumentationComment.Create(DocumentationFormat.Markdown, "Fallback");
        Set(implementation, "GetDocumentationComment", fallback);
        var ns = Namespace(out _);
        var macro = new SynthesizedMacroSymbol("Example", "Example", [], descriptor, ns, implementation, null);
        Assert.Same(fallback, macro.GetDocumentationComment());
        Assert.Null(new SynthesizedMacroSymbol("Absent", "Absent", [], descriptor, ns, null, null).GetDocumentationComment());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void StructuralFunctionPropertyOwnsAReadOnlyGetter(bool namedOwner)
    {
        TypeSymbol owner = namedOwner ? Make<NamedTypeSymbol>(SymbolKind.Type, "Owner") : Make<TypeSymbol>(SymbolKind.Type, "Owner");
        var result = Make<TypeSymbol>(SymbolKind.Type, "FunctionInfo");
        var current = Make<MethodSymbol>(SymbolKind.Method, "Current");
        var resolver = Make<MethodSymbol>(SymbolKind.Method, "Resolve");
        var binding = new RuntimeTypeOfBinding(result, current, resolver);
        var property = new StructuralFunctionPropertySymbol(owner, binding);
        Assert.Same(binding, property.Binding);
        Assert.Equal(binding, new RuntimeTypeOfBinding(result, current, resolver));
        Assert.NotEqual(binding, new RuntimeTypeOfBinding(owner, current, resolver));
        Assert.Equal("Function", property.Name);
        Assert.True(property.IsImplicitlyDeclared);
        Assert.Same(owner, property.ContainingSymbol);
        Assert.Same(result, property.Type);
        Assert.Null(property.SetMethod);
        var getter = Assert.IsAssignableFrom<MethodSymbol>(property.GetMethod);
        Assert.Equal("get_Function", getter.Name);
        Assert.Equal(MethodKind.PropertyGet, getter.MethodKind);
        Assert.Same(property, getter.AssociatedSymbol);
        Assert.Same(result, getter.ReturnType);
        Assert.False(getter.IsStatic);
        Assert.Empty(getter.Parameters);
    }

    internal interface MemberNamespace : NamespaceSymbol, SymbolMemberContainer { }

    private static MemberNamespace Namespace(out List<Symbol> members)
    {
        var result = Make<MemberNamespace>(SymbolKind.Namespace, "Adapters");
        var collected = new List<Symbol>();
        Set(result, "AddMember", new Func<object?[]?, object?>(args => { collected.Add((Symbol)args![0]!); return null; }));
        members = collected;
        return result;
    }

    public sealed class ExampleMacro(string? documentation) : IMacroDefinition
    {
        public string? Documentation => documentation;
        public ExpressionSyntax Expand() => SyntaxFactory.ParseExpression("42");
    }

    private sealed class LocalIdentityVisitor : SymbolVisitor<Symbol>
    {
        public override Symbol VisitLocal(LocalSymbol symbol) => symbol;
    }

    private sealed class DefaultIdentityVisitor : SymbolVisitor<Symbol>
    {
        public override Symbol DefaultVisit(Symbol symbol) => symbol;
    }
}
