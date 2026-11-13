using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroValidationContractTests
{
    [Theory]
    [InlineData("let x = M!()", MacroCarrierKinds.Parenthesized, MacroBodyRequirement.None, false, false, null)]
    [InlineData("let x = M!(1)", MacroCarrierKinds.Parenthesized, MacroBodyRequirement.None, false, false, "RAVM012")]
    [InlineData("let x = M! {}", MacroCarrierKinds.TokenTree, MacroBodyRequirement.None, false, false, "RAVM013")]
    [InlineData("let x = M! {}", MacroCarrierKinds.TokenTree, MacroBodyRequirement.Required, false, false, null)]
    [InlineData("let x = M!()", MacroCarrierKinds.Parenthesized, MacroBodyRequirement.Required, false, false, "RAVM013")]
    [InlineData("let x = M! 42", MacroCarrierKinds.Parenthesized, MacroBodyRequirement.None, false, false, "RAVM013")]
    [InlineData("M! Widget() {}", MacroCarrierKinds.Declaration, MacroBodyRequirement.Optional, false, false, "RAVM013")]
    [InlineData("M! Widget() {}", MacroCarrierKinds.Declaration, MacroBodyRequirement.Optional, false, true, null)]
    [InlineData("let x = M!()", MacroCarrierKinds.Parenthesized, MacroBodyRequirement.None, false, true, "RAVM013")]
    [InlineData("let x = M!(1) {}", MacroCarrierKinds.Parenthesized, MacroBodyRequirement.Optional, false, false, "RAVM012")]
    public void FreestandingCarrierBodyAndArgumentRulesRetainDiagnostics(string source, MacroCarrierKinds carriers,
        MacroBodyRequirement body, bool acceptsArguments, bool declaration, string? diagnosticId)
    {
        var invocation = Invocation(source);
        var services = new Services(Descriptor(carriers, body, acceptsArguments, declaration));
        var diagnostics = new DiagnosticBag();
        Assert.Equal(diagnosticId is null, MacroSemanticValidator.TryResolveFreestandingMacro(services, invocation, diagnostics, out var loaded));
        Assert.Same(services.Descriptor, loaded.Descriptor);
        CheckDiagnostic(diagnostics, diagnosticId);
        Assert.Equal(0, services.LocalCalls);
        Assert.Equal(diagnosticId is null, MacroSemanticValidator.TryResolveFreestandingMacro(services, invocation, null, out _));
    }

    [Theory]
    [InlineData("let x = M! 42")]
    [InlineData("let x = M! 42 {}")]
    public void UnsupportedExpressionHeaderArgumentsHaveExpressionLocation(string source)
    {
        var invocation = Invocation(source);
        var services = new Services(Descriptor(MacroCarrierKinds.ExpressionHeader, MacroBodyRequirement.Optional, false, false));
        var diagnostics = new DiagnosticBag();
        Assert.False(MacroSemanticValidator.TryResolveFreestandingMacro(services, invocation, diagnostics, out _));
        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Equal("RAVM012", diagnostic.Id);
        Assert.Equal(invocation.ExpressionArgument!.Span, diagnostic.Location.SourceSpan);
    }

    [Theory]
    [InlineData(false, false, false, "RAVM010")]
    [InlineData(true, false, false, "RAVM014")]
    [InlineData(false, true, false, "RAVM014")]
    [InlineData(false, false, true, null)]
    public void FailedImportedLookupHonorsLocalDeferralAndAmbiguity(bool importedAmbiguous, bool localAmbiguous, bool localFound, string? diagnosticId)
    {
        var invocation = Invocation("let x = M<int>!()");
        var services = new Services(Descriptor())
        {
            ImportedFound = false,
            ImportedAmbiguous = importedAmbiguous,
            LocalAmbiguous = localAmbiguous,
            LocalFound = localFound,
            LocalKind = MacroKind.Freestanding
        };
        var diagnostics = new DiagnosticBag();
        Assert.False(MacroSemanticValidator.TryResolveFreestandingMacro(services, invocation, diagnostics, out _));
        CheckDiagnostic(diagnostics, diagnosticId);
        Assert.Equal(1, services.LocalCalls);
        Assert.Equal(1, services.Arity);
        Assert.Same(invocation.Syntax, services.Context);
    }

    [Theory]
    [InlineData("#[M] class C {}", MacroTarget.Type, false, null)]
    [InlineData("#[M] class C {}", MacroTarget.Method, false, "RAVM011")]
    [InlineData("#[M(1)] class C {}", MacroTarget.Type, false, "RAVM012")]
    [InlineData("#[M(1)] class C {}", MacroTarget.Type, true, null)]
    public void AttachedTargetsAndArgumentsRetainDiagnostics(string source, MacroTarget target, bool acceptsArguments, string? diagnosticId)
    {
        var tree = SyntaxTree.ParseText(source);
        var attribute = tree.GetRoot().DescendantNodes().OfType<AttributeSyntax>().Single();
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var services = new Services(Descriptor(acceptsArguments: acceptsArguments, target: target, application: MacroApplicationKind.Attached));
        var diagnostics = new DiagnosticBag();
        Assert.Equal(diagnosticId is null, MacroSemanticValidator.TryResolveAttachedMacro(services, attribute, declaration, diagnostics, out _));
        CheckDiagnostic(diagnostics, diagnosticId);
        Assert.Equal(diagnosticId is null, MacroSemanticValidator.TryResolveAttachedMacro(services, attribute, declaration, null, out _));
    }

    [Fact]
    public void NonMacroAttributesAndMatchingLocalDeclarationsAreDeferredWithoutDiagnostics()
    {
        var tree = SyntaxTree.ParseText("[M] class C {}");
        var attribute = tree.GetRoot().DescendantNodes().OfType<AttributeSyntax>().Single();
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var services = new Services(Descriptor(application: MacroApplicationKind.Attached)) { ImportedFound = false, LocalFound = true, LocalKind = MacroKind.AttachedDeclaration };
        var diagnostics = new DiagnosticBag();
        Assert.False(MacroSemanticValidator.TryResolveAttachedMacro(services, attribute, declaration, diagnostics, out _));
        Assert.Equal(0, services.LocalCalls);
        tree = SyntaxTree.ParseText("#[M] class C {}");
        attribute = tree.GetRoot().DescendantNodes().OfType<AttributeSyntax>().Single();
        declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        Assert.False(MacroSemanticValidator.TryResolveAttachedMacro(services, attribute, declaration, diagnostics, out _));
        Assert.Equal(1, services.LocalCalls);
        Assert.Empty(diagnostics.AsEnumerable());
        services.LocalKind = MacroKind.Freestanding;
        Assert.False(MacroSemanticValidator.TryResolveAttachedMacro(services, attribute, declaration, diagnostics, out _));
        CheckDiagnostic(diagnostics, "RAVM010");
        Assert.Throws<ArgumentNullException>(() => MacroSemanticValidator.TryResolveAttachedMacro(services, null!, declaration, null, out _));
        Assert.Throws<ArgumentNullException>(() => MacroSemanticValidator.TryResolveAttachedMacro(services, attribute, null!, null, out _));
    }

    private static void CheckDiagnostic(DiagnosticBag diagnostics, string? id)
    {
        if (id is null) Assert.Empty(diagnostics.AsEnumerable());
        else Assert.Equal(id, Assert.Single(diagnostics.AsEnumerable()).Id);
    }

    private static FreestandingMacroInvocation Invocation(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        var syntax = tree.GetRoot().DescendantNodes().First(n => n is FreestandingMacroExpressionSyntax or FreestandingMacroMemberDeclarationSyntax or FreestandingMacroDeclarationSyntax);
        Assert.True(FreestandingMacroInvocation.TryCreate(syntax, out var invocation));
        return invocation;
    }

    private static MacroDefinitionDescriptor Descriptor(MacroCarrierKinds carriers = MacroCarrierKinds.Parenthesized,
        MacroBodyRequirement body = MacroBodyRequirement.None, bool acceptsArguments = false, bool declaration = false,
        MacroTarget target = MacroTarget.Type, MacroApplicationKind application = MacroApplicationKind.Freestanding)
        => new(new Executor(application), application,
            application == MacroApplicationKind.Attached ? MacroInvocationTargets.None : MacroInvocationTargets.Expression, null,
            carriers, body, target, ImmutableArray<MacroParameterDescriptor>.Empty, acceptsArguments, declaration);

    private sealed class Services(MacroDefinitionDescriptor descriptor) : MacroResolutionServices
    {
        public MacroDefinitionDescriptor Descriptor { get; } = descriptor;
        public bool ImportedFound = true;
        public bool ImportedAmbiguous;
        public bool LocalFound;
        public bool LocalAmbiguous;
        public MacroKind LocalKind;
        public int LocalCalls;
        public int Arity;
        public SyntaxNode? Context;
        public bool TryResolveAttachedMacro(SyntaxNode context, string name, out LoadedAttachedMacro macro, out bool isAmbiguous)
        {
            macro = new("test", Descriptor, (IMacroExecutor)Descriptor.Definition, name, []);
            isAmbiguous = ImportedAmbiguous;
            return ImportedFound;
        }
        public bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous)
        {
            macro = new("test", Descriptor, (IMacroExecutor)Descriptor.Definition, name, []);
            isAmbiguous = ImportedAmbiguous;
            return ImportedFound;
        }
        public bool TryResolveLocalMacro(SyntaxNode context, string name, int arity, out MacroKind kind, out bool isAmbiguous)
        {
            LocalCalls++;
            Arity = arity;
            Context = context;
            kind = LocalKind;
            isAmbiguous = LocalAmbiguous;
            return LocalFound;
        }
    }

    private sealed class Executor(MacroApplicationKind application) : IMacroExecutor
    {
        public MacroApplicationKind ApplicationKind => application;
        public MacroExecutionResult Expand(MacroExecutionContext context) => application == MacroApplicationKind.Attached
            ? MacroExecutionResult.Attached(null) : MacroExecutionResult.Freestanding(null);
    }
}
