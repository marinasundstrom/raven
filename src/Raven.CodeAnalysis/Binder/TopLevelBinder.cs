using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class TopLevelBinder(
    Binder parent,
    SemanticModel semanticModel,
    SourceMethodSymbol scriptMethod,
    SynthesizedMainMethodSymbol entryPointMethod,
    CompilationUnitSyntax compilationUnit)
    : BlockBinder(scriptMethod, parent), TopLevelStatementServices, TopLevelResultServices
{
    private readonly CompilationUnitSyntax _compilationUnit = compilationUnit;
    private bool _globalFunctionsDeclared;
    private bool _globalStatementsBound;

    public override SemanticModel SemanticModel { get; } = semanticModel;

    public SynthesizedMainMethodSymbol EntryPointMethod { get; } = entryPointMethod;

    public SourceMethodSymbol ScriptMethod { get; } = scriptMethod;

    public MethodSymbol MainMethod => ScriptMethod;

    public void DeclareGlobalFunctions(IEnumerable<GlobalStatementSyntax> statements)
    {
        if (_globalFunctionsDeclared)
            return;

        var declaredAny = false;
        foreach (var stmt in statements)
        {
            if (stmt.Statement is not FunctionStatementSyntax localFunc)
                continue;

            declaredAny = true;
            if (SemanticModel.GetBinder(localFunc, this) is not FunctionBinder binder)
                continue;

            var symbol = binder.GetMethodSymbol();
            if (HasMatchingFunction(symbol))
                SemanticModel.ReportTopLevelFunctionAlreadyDefined(symbol.Name, localFunc.Identifier.GetLocation());
            else
                AddFunctionToScope(symbol);
        }

        if (declaredAny)
            _globalFunctionsDeclared = true;
    }

    private bool HasMatchingFunction(MethodSymbol symbol)
    {
        if (!_functions.TryGetValue(symbol.Name, out var overloads))
            return false;

        foreach (var candidate in overloads)
        {
            if (HaveSameSignature(candidate, symbol))
                return true;
        }

        return false;
    }

    bool TopLevelStatementServices.IsSubmission => Compilation.IsSubmission;

    TypeSymbol TopLevelStatementServices.UnitType => Compilation.UnitTypeSymbol;

    LocalSymbol? TopLevelStatementServices.GetDeclaredLocal(VariableDeclaratorSyntax declarator)
        => SemanticModel.GetDeclaredSymbol(declarator) as LocalSymbol;

    public void BindGlobalStatements(IReadOnlyList<GlobalStatementSyntax> statements)
    {
        if (_globalStatementsBound)
            return;

        var block = TopLevelStatementBinding.Bind(this, statements);
        CacheBoundNode(_compilationUnit, block);
        _globalStatementsBound = true;
    }

    public void ApplyInferredTopLevelReturnTypes(IReadOnlyList<GlobalStatementSyntax> globalStatements)
    {
        if (TopLevelResultInference.Infer(this, globalStatements) is not { } inferredResultType)
            return;

        if (ScriptMethod.IsAsync)
        {
            ScriptMethod.SetReturnType(AsyncReturnTypeUtilities.InferAsyncReturnType(Compilation, inferredResultType));
            EntryPointMethod.SetReturnType(EntryPointSignature.ResolveBridgeReturnType(Compilation, ScriptMethod.ReturnType));
            return;
        }

        ScriptMethod.SetReturnType(inferredResultType);
    }

    TypeSymbol TopLevelResultServices.GetSpecialType(SpecialType type) => Compilation.GetSpecialType(type);

    NamedTypeSymbol? TopLevelResultServices.GetTypeByMetadataName(string name)
        => Compilation.GetTypeByMetadataName(name) as NamedTypeSymbol;

    TypeSymbol? TopLevelResultServices.BindPayload(ExpressionSyntax expression)
        => BindExpression(expression, allowReturn: false).Type;

    public override Symbol? LookupSymbol(string name) => LookupSymbolAt(name, null);

    internal Symbol? LookupSymbolAt(string name, IdentifierNameSyntax? usage)
    {
        // An active local can shadow the implicit command-line parameter.
        foreach (var parameter in ScriptMethod.Parameters)
        {
            if (parameter.Name != name)
                continue;

            if (!_locals.TryGetValue(name, out var local))
                return parameter;

            // A later semantic query may already have registered this local.
            var declarations = local.Symbol.DeclaringSyntaxReferences;
            if (usage is not null && !declarations.IsDefaultOrEmpty && declarations[0].Span.Start > usage.Span.Start)
                return parameter;

            return local.Symbol;
        }

        // Block lookup already includes the current namespace and global members.
        return base.LookupSymbol(name);
    }

    public ImmutableArray<ParameterSymbol> GetParameters() => ScriptMethod.Parameters;
}
