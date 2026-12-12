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
        EntryPointServices services,
        CompilationUnitSyntax compilationUnit,
        NamespaceSymbol targetNamespace,
        IReadOnlyList<GlobalStatementSyntax> bindableGlobals)
    {
        var tree = compilationUnit.SyntaxTree!;
        if (_topLevelProgramMembers.TryGetValue(tree, out var existing))
            return existing;

        var returnsInt = false;
        var requiresAsync = false;
        foreach (var global in bindableGlobals)
        {
            returnsInt = returnsInt || ContainsNonUnitReturnOutsideNestedFunctions(global.Statement);
            requiresAsync = requiresAsync || ContainsAwaitExpressionOutsideNestedFunctions(global.Statement);
            if (returnsInt && requiresAsync)
                break;
        }

        Location[] locations = [compilationUnit.GetLocation()];
        SyntaxReference[] references = [compilationUnit.GetReference()];
        var program = new SynthesizedProgramClassSymbol(services, targetNamespace, locations, references);
        var implementation = requiresAsync
            ? new SynthesizedMainAsyncMethodSymbol(program, locations, references, returnsInt)
            : null;
        var main = new SynthesizedMainMethodSymbol(program, locations, references,
            HasRunnableFileScopeCode(bindableGlobals), returnsInt, implementation);

        var members = new TopLevelProgramMembers(program, main, implementation);
        // Resolving an async return type can re-enter synthesis for this tree.
        _topLevelProgramMembers[tree] = members;
        return members;
    }

    private static bool HasRunnableFileScopeCode(IReadOnlyList<GlobalStatementSyntax> bindableGlobals)
    {
        var hasExecutableStatement = false;
        foreach (var global in bindableGlobals)
        {
            if (global.Statement is FunctionStatementSyntax { Identifier.ValueText: "Main" })
                return false;

            if (global.Statement is not FunctionStatementSyntax)
                hasExecutableStatement = true;
        }

        return hasExecutableStatement;
    }
}
