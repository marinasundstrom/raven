using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private readonly Dictionary<SyntaxTree, TopLevelProgramMembers> _topLevelProgramMembers = new();

    internal readonly record struct TopLevelProgramMembers(
        SynthesizedProgramClassSymbol Program,
        SynthesizedMainMethodSymbol Main,
        SynthesizedMainAsyncMethodSymbol? Async);

    internal TopLevelProgramMembers GetOrCreateTopLevelProgram(
        CompilationUnitSyntax compilationUnit,
        SourceNamespaceSymbol targetNamespace,
        IReadOnlyList<GlobalStatementSyntax> bindableGlobals)
        => GetOrCreateTopLevelProgram(this, compilationUnit, targetNamespace, bindableGlobals);

    internal TopLevelProgramMembers GetOrCreateTopLevelProgram(
        EntryPointServices services,
        CompilationUnitSyntax compilationUnit,
        NamespaceSymbol targetNamespace,
        IReadOnlyList<GlobalStatementSyntax> bindableGlobals)
    {
        var tree = compilationUnit.SyntaxTree ?? throw new ArgumentException("A top-level program requires a syntax tree.", nameof(compilationUnit));
        if (_topLevelProgramMembers.TryGetValue(tree, out var existing))
            return existing;

        var returnsInt = false;
        var requiresAsync = false;
        var hasExecutableStatement = false;
        var hasMain = false;
        foreach (var global in bindableGlobals)
        {
            var statement = global.Statement;
            if (statement is FunctionStatementSyntax function)
            {
                hasMain |= function.Identifier.ValueText == EntryPointSignature.EntryPointName;
                continue;
            }

            hasExecutableStatement = true;
            returnsInt = returnsInt || ContainsNonUnitReturnOutsideNestedFunctions(statement);
            requiresAsync = requiresAsync || ContainsAwaitExpressionOutsideNestedFunctions(statement);
        }

        Location[] locations = [compilationUnit.GetLocation()];
        SyntaxReference[] references = [compilationUnit.GetReference()];
        var program = new SynthesizedProgramClassSymbol(services, targetNamespace, locations, references);
        var implementation = requiresAsync
            ? new SynthesizedMainAsyncMethodSymbol(program, locations, references, returnsInt)
            : null;
        var main = new SynthesizedMainMethodSymbol(program, locations, references,
            hasExecutableStatement && !hasMain, returnsInt, implementation);

        var members = new TopLevelProgramMembers(program, main, implementation);
        // Resolving an async return type can re-enter synthesis for this tree.
        _topLevelProgramMembers[tree] = members;
        return members;
    }
}
