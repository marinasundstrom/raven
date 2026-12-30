using System;
using System.Collections.Immutable;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class EmissionDispatchTests
{
    private static Diagnostic Message(string id, DiagnosticSeverity severity) =>
        Diagnostic.Create(DiagnosticDescriptor.Create(id, id, "", "", id, "test", severity, true), Location.None);

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DispatchPreservesStreamsOptionsAndDiagnosticOrder(bool custom)
    {
        var compilation = Compilation.Create("Test");
        var services = new Services();
        using var output = new MemoryStream();
        using var debug = new MemoryStream();
        var options = custom ? new EmitOptions().WithBackend(services) : null;
        var result = compilation.EmitWithServices(services, output, debug, null, options);
        Assert.True(result.Success);
        Assert.Equal(new[] { "SOURCE", "BACKEND" }, result.Diagnostics.Select(d => d.Id));
        Assert.Same(compilation, services.Validated);
        Assert.Same(custom ? compilation : null, services.CustomCompilation);
        Assert.Equal(custom ? 0 : 1, services.DefaultRequests);
        Assert.Same(options, services.Options);
        Assert.Same(output, services.Output);
        Assert.Same(debug, services.Debug);
        Assert.True(output.CanWrite && debug.CanWrite);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SetupErrorsPreserveSuppliedDiagnosticsAndSkipBinding(bool invalidOptions)
    {
        var error = Message("OPTIONS", DiagnosticSeverity.Error);
        var services = new Services
        {
            OptionsError = invalidOptions ? error : null,
            SetupFailure = new TargetInitializationException("Unavailable target")
        };
        using var output = new MemoryStream();
        var result = Compilation.Create("Test").EmitWithServices(services, output, null, [error], null);
        Assert.False(result.Success);
        Assert.Equal(invalidOptions ? new[] { "OPTIONS" } : ["OPTIONS", "RAVT004"],
            result.Diagnostics.Select(d => d.Id));
        Assert.Equal(invalidOptions ? 0 : 1, services.Setups);
        Assert.False(services.Completed);
        Assert.Null(services.Validated);
        Assert.Null(services.Output);
    }

    [Fact]
    public void InvalidResolvedPluginNeverReachesCustomBackend()
    {
        var original = Compilation.Create("Test").AddMacroSyntaxTrees(
            SyntaxTree.ParseText("[assembly: RavenCompilerPlugin]\nmacro M() {}"));
        var services = new Services { ContractError = Message("CONTRACT", DiagnosticSeverity.Error) };
        using var output = new MemoryStream();
        using var debug = new MemoryStream();
        var result = original.EmitWithServices(services, output, debug, null, new EmitOptions().WithBackend(services));
        Assert.False(result.Success);
        Assert.Equal("CONTRACT", result.Diagnostics.Last().Id);
        Assert.NotSame(original, services.Validated);
        Assert.Empty(Assert.IsType<Compilation>(services.Validated).MacroSyntaxTrees);
        Assert.Null(services.Output);
        Assert.Equal(0, services.DefaultRequests);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MissingSynthesizedMemberBecomesDiagnosticEvenInsideMethodContext(bool wrapped)
    {
        var missing = new MissingSynthesizedRuntimeMemberException("String.Concat", 2);
        var services = new Services { Failure = wrapped ? new InvalidOperationException("method", missing) : missing };
        using var output = new MemoryStream();
        var result = Compilation.Create("Test").EmitWithServices(services, output, null, null, null);
        Assert.False(result.Success);
        Assert.Equal("SOURCE", result.Diagnostics.First().Id);
        Assert.Same(missing.Diagnostic, result.Diagnostics.Last());
        Assert.Contains("String.Concat", missing.Diagnostic.GetMessage());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void UnexpectedFailuresPropagate(bool duringSetup)
    {
        var failure = new InvalidOperationException("unexpected");
        var services = duringSetup ? new Services { SetupFailure = failure } : new Services { Failure = failure };
        using var output = new MemoryStream();
        Assert.Same(failure, Assert.Throws<InvalidOperationException>(() =>
            Compilation.Create("Test").EmitWithServices(services, output, null, null, null)));
    }

    private sealed class Services : CompilationEmissionServices, MacroLoweringServices,
        ICompilationEmitter, ICompilationEmissionBackend
    {
        internal Diagnostic? OptionsError { get; init; }
        internal Diagnostic? ContractError { get; init; }
        internal Exception? SetupFailure { get; init; }
        internal Exception? Failure { get; init; }
        internal int Setups, DefaultRequests;
        internal bool Completed;
        internal Compilation? Validated, CustomCompilation;
        internal Stream? Output, Debug;
        internal EmitOptions? Options;

        public Diagnostic? GetTargetOptionsDiagnostic(Compilation compilation) => OptionsError;

        public void EnsureSetup(Compilation compilation)
        {
            Setups++;
            if (SetupFailure is not null)
                throw SetupFailure;
        }

        public void EnsureSourceDeclarationsComplete(Compilation compilation) => Completed = true;

        public ImmutableArray<Diagnostic> GetDiagnostics(Compilation compilation, SyntaxTree? tree)
        {
            Assert.True(Completed);
            return [Message("SOURCE", DiagnosticSeverity.Warning)];
        }

        public Diagnostic? GetResolvedTargetDiagnostic(Compilation compilation)
        {
            Validated = compilation;
            return ContractError;
        }

        public ICompilationEmitter GetEmitter(Compilation compilation)
        {
            Assert.Same(Validated, compilation);
            DefaultRequests++;
            return this;
        }

        public EmitResult Emit(Compilation compilation, Stream output, Stream? debugOutput, EmitOptions options)
        {
            CustomCompilation = compilation;
            return Emit(output, debugOutput, options);
        }

        public EmitResult Emit(Stream output, Stream? debugOutput, EmitOptions? options)
        {
            if (Failure is not null)
                throw Failure;
            Output = output;
            Debug = debugOutput;
            Options = options;
            return new EmitResult(true, [Message("BACKEND", DiagnosticSeverity.Warning)]);
        }

        public MacroLoweringServices GetModel(Compilation compilation, SyntaxTree tree) => this;
        public Symbol? GetDeclaredSymbol(SyntaxNode declaration) => null;
        public EmitResult Emit(Compilation compilation, Stream image) => throw new NotSupportedException();
    }
}
