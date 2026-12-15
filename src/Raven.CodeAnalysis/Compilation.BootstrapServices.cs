using System.Collections.Immutable;
using System.IO;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private sealed class BootstrapCompilationServices : CompilationEmissionServices
    {
        internal static readonly BootstrapCompilationServices Instance = new();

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
