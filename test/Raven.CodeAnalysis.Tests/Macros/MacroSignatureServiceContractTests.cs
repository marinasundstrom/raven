using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroSignatureServiceContractTests
{
    [Theory]
    [InlineData("M!(1, $$2)", 1)]
    [InlineData("M!($$1, 2)", 0)]
    [InlineData("M!(second: $$2, first: 1)", 1)]
    [InlineData("M!(unknown: $$2, first: 1)", 0)]
    [InlineData("M!(1, 2, $$3)", 1)]
    [InlineData("M!(1, 2)$$", 1)]
    public void LoadedParametersSelectActiveArgumentAndPreserveMetadata(string marked, int expected)
    {
        var (services, position) = Create("let value = " + marked);
        var signature = MacroSignatureHelpService.GetSignatureHelp(services, position);
        Assert.NotNull(signature);
        Assert.Equal("M", signature.Name);
        Assert.Equal(MacroKind.Freestanding, signature.Kind);
        Assert.Equal(expected, signature.ActiveParameter);
        Assert.True(signature.HasTokenTreeBody);
        Assert.Equal(new[] { "first", "second" }, signature.Parameters.Select(parameter => parameter.Name));
        Assert.Equal("string", signature.Parameters[0].TypeDisplayName);
        Assert.True(signature.Parameters[0].IsRequired);
        Assert.False(signature.Parameters[1].IsRequired);
        Assert.Equal(42, signature.Parameters[1].DefaultValue);
        Assert.Equal("42", signature.Parameters[1].DefaultValueDisplay);
        Assert.Equal(1, services.FreeCalls);
        Assert.Equal(0, services.AttachedCalls);
    }

    [Theory]
    [InlineData(MacroParameterRole.Value, MacroParameterSource.Value)]
    [InlineData(MacroParameterRole.None, MacroParameterSource.Value)]
    [InlineData(MacroParameterRole.SyntaxInput, MacroParameterSource.SyntaxInput)]
    [InlineData(MacroParameterRole.Context, MacroParameterSource.Context)]
    [InlineData(MacroParameterRole.TokenBody, MacroParameterSource.TokenBody)]
    [InlineData(MacroParameterRole.AttachedTarget, MacroParameterSource.AttachedTarget)]
    [InlineData(MacroParameterRole.DeclarationInput, MacroParameterSource.DeclarationInput)]
    public void LoadedRoleMappingPreservesSource(MacroParameterRole role, MacroParameterSource source)
    {
        var (services, position) = Create("let value = M!($$1)");
        services.Parameters = [new("first", typeof(string), role, 0, true, null)];
        var parameter = Assert.Single(MacroSignatureHelpService.GetSignatureHelp(services, position)!.Parameters);
        Assert.Equal(role, parameter.Role);
        Assert.Equal(source, parameter.Source);
    }

    [Theory]
    [InlineData("M<int>", "T", "int")]
    [InlineData("M<int>", "List<T>", "List<int>")]
    [InlineData("M<int>", "Other", "Other")]
    [InlineData("M<int, string>", "T", "T")]
    [InlineData("M", "T", "T")]
    public void GenericDisplayUsesInvocationTypeArguments(string name, string display, string expected)
    {
        var (services, position) = Create("let value = " + name + "!($$1)");
        services.Executor.GenericParameters = ["T"];
        services.Parameters = [new("first", typeof(object), MacroParameterRole.Value, 0, true, null, display)];
        var signature = MacroSignatureHelpService.GetSignatureHelp(services, position)!;
        Assert.Equal(name, signature.Name);
        Assert.Equal(expected, Assert.Single(signature.Parameters).TypeDisplayName);
        Assert.Equal(name.Contains('<') ? name.Contains(',') ? 2 : 1 : 0, services.LastArity);
    }

    [Fact]
    public void AttachedCarrierUsesAttachedResolution()
    {
        var (services, position) = Create("class Host { #[M(first: $$1)] var Value: int = 0 }");
        var signature = MacroSignatureHelpService.GetSignatureHelp(services, position)!;
        Assert.Equal(MacroKind.AttachedDeclaration, signature.Kind);
        Assert.Equal(1, services.AttachedCalls);
        Assert.Equal(0, services.FreeCalls);
        Assert.Equal(MacroKind.AttachedDeclaration, services.LastKind);
        Assert.IsType<AttributeSyntax>(services.LastInvocation);
    }

    [Theory]
    [InlineData("let value = $$1")]
    [InlineData("let value = F($$1)")]
    [InlineData("$$")]
    public void NonMacroPositionsHaveNoSignature(string source)
    {
        var (services, position) = Create(source);
        Assert.Null(MacroSignatureHelpService.GetSignatureHelp(services, position));
        Assert.Equal(0, services.FreeCalls + services.AttachedCalls + services.LocalCalls);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void UnresolvedAndEmptySignaturesAreDistinct(bool found)
    {
        var (services, position) = Create("let value = M!($$)");
        services.Found = found;
        services.Parameters = [];
        var signature = MacroSignatureHelpService.GetSignatureHelp(services, position);
        if (found)
        {
            Assert.NotNull(signature);
            Assert.Empty(signature.Parameters);
            Assert.Equal(0, signature.ActiveParameter);
        }
        else Assert.Null(signature);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void LocalBindingsTakePrecedenceAndAreFilteredAndOrdered(bool empty)
    {
        var (services, position) = Create("let value = M<int>!(second: $$2, first: 1)");
        services.Local = true;
        services.Bindings = empty ? [] :
        [Binding("second", 1, MacroParameterSource.Value, optional: true),
         Binding("context", null, MacroParameterSource.Context),
         Binding("body", null, MacroParameterSource.TokenBody),
         Binding("first", 0, MacroParameterSource.SyntaxInput)];
        var signature = MacroSignatureHelpService.GetSignatureHelp(services, position)!;
        Assert.Equal(0, services.FreeCalls + services.AttachedCalls);
        Assert.Equal("M<int>", signature.Name);
        Assert.Equal(!empty, signature.HasTokenTreeBody);
        Assert.Equal(empty ? 0 : 1, signature.ActiveParameter);
        Assert.Equal(empty ? [] : new[] { "first", "second" }, signature.Parameters.Select(parameter => parameter.Name));
        if (!empty)
        {
            Assert.Equal(MacroParameterSource.SyntaxInput, signature.Parameters[0].Source);
            Assert.Equal("int", signature.Parameters[0].TypeDisplayName);
            Assert.False(signature.Parameters[1].IsRequired);
            Assert.Equal(7, signature.Parameters[1].DefaultValue);
        }
    }

    private static MacroParameterBinding Binding(string name, int? ordinal, MacroParameterSource source, bool optional = false)
    {
        var type = Named("System.Runtime", "System.Int32");
        Set(type, "get_SpecialType", SpecialType.System_Int32);
        Set(type, "get_Arity", 0);
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
        Set(parameter, "get_Type", type);
        Set(parameter, "get_MacroRole", MacroParameterRole.Value);
        Set(parameter, "get_IsOptional", optional);
        Set(parameter, "get_ExplicitDefaultValue", optional ? 7 : null);
        return new(parameter, source, 0, ordinal);
    }

    private static (Services Services, int Position) Create(string marked)
    {
        var position = marked.IndexOf("$$", StringComparison.Ordinal);
        return (new Services(marked.Replace("$$", "", StringComparison.Ordinal)), position);
    }

    private sealed class Executor : IMacroExecutor
    {
        public ImmutableArray<string> GenericParameters = [];
        public ImmutableArray<string> TypeParameters => GenericParameters;
        public MacroApplicationKind ApplicationKind => MacroApplicationKind.Freestanding;
        public MacroExecutionResult Expand(MacroExecutionContext context) => throw new InvalidOperationException("Signature queries do not execute macros");
    }

    private sealed class Services(string source) : MacroSignatureServices
    {
        public SyntaxTree SyntaxTree { get; } = SyntaxTree.ParseText(source);
        public Executor Executor { get; } = new();
        public ImmutableArray<MacroParameterDescriptor> Parameters =
        [new("first", typeof(string), MacroParameterRole.Value, 0, true, null),
         new("second", typeof(int), MacroParameterRole.Value, 1, false, 42, defaultValueDisplay: "42")];
        public ImmutableArray<MacroParameterBinding> Bindings = [];
        public bool Found = true, Local;
        public int LocalCalls, AttachedCalls, FreeCalls, LastArity;
        public MacroKind LastKind;
        public SyntaxNode? LastInvocation;
        private MacroDefinitionDescriptor Descriptor => new(Executor, MacroApplicationKind.Freestanding, MacroInvocationTargets.Expression,
            null, MacroCarrierKinds.Parenthesized, MacroBodyRequirement.Required, MacroTarget.None, Parameters, false, false);
        public bool TryGetLocalParameterBindings(SyntaxNode invocation, string name, TypeSyntax nameSyntax, MacroKind expectedKind,
            out ImmutableArray<MacroParameterBinding> bindings)
        {
            LocalCalls++;
            LastInvocation = invocation;
            LastKind = expectedKind;
            LastArity = nameSyntax.GetMacroArity();
            bindings = Bindings;
            return Local;
        }
        public bool TryResolveAttachedMacro(SyntaxNode context, string name, out LoadedAttachedMacro macro, out bool isAmbiguous)
        {
            AttachedCalls++;
            macro = new("test", Descriptor, Executor, name, []);
            isAmbiguous = false;
            return Found;
        }
        public bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous)
        {
            FreeCalls++;
            macro = new("test", Descriptor, Executor, name, []);
            isAmbiguous = false;
            return Found;
        }
    }
}
