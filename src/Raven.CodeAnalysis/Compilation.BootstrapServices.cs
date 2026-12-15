using System.Collections.Immutable;
using System.IO;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private sealed class BootstrapCompilationServices : CompilationEmissionServices, CompilationSetupServices
    {
        internal static readonly BootstrapCompilationServices Instance = new();

        public ISemanticDataLoader BeginSetup(Compilation compilation)
        {
            compilation._target.BeginSetup();
            return compilation._target.InitializeSemanticData();
        }

        public SourceContainerServices InitializeBinders(Compilation compilation)
        {
            compilation.BinderFactory = new BinderFactory(compilation);
            return compilation;
        }

        public void EnsureSourceTypesInitialized(Compilation compilation) => compilation.EnsureSourceTypesInitialized();

        public void InitializePrograms(Compilation compilation, MacroRegistry registry)
        {
            foreach (var name in registry.Namespaces)
                compilation.GetOrCreateNamespaceSymbol(name);

            compilation.InitializeTopLevelPrograms(compilation, registry, compilation.SourceGlobalNamespace,
                compilation.GetOrCreateNamespaceSymbol);
        }

        public Diagnostic? GetTargetOptionsDiagnostic(Compilation compilation) => compilation.GetTargetOptionsDiagnostic();

        public void EnsureSetup(Compilation compilation) => compilation.EnsureSetup();

        public void EnsureSourceDeclarationsComplete(Compilation compilation) => compilation.EnsureSourceDeclarationsComplete();

        public Diagnostic? GetResolvedTargetDiagnostic(Compilation compilation) => compilation.GetTargetCoreConfigurationDiagnostic();

        public ICompilationEmitter GetEmitter(Compilation compilation) => compilation._target.Emitter;

        public ImmutableArray<Diagnostic> GetDiagnostics(Compilation compilation, SyntaxTree? tree) =>
            tree is null ? compilation.GetDiagnostics() : compilation.GetDiagnostics(tree);

        public MacroLoweringServices GetModel(Compilation compilation, SyntaxTree tree) =>
            compilation.GetSemanticModel(tree);

        public EmitResult Emit(Compilation compilation, Stream image) => compilation.Emit(image);
    }
}
