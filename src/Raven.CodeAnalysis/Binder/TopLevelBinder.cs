using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

class TopLevelBinder : BlockBinder, TopLevelStatementServices, TopLevelResultServices
{
    private readonly CompilationUnitSyntax _compilationUnit;
    private readonly SourceMethodSymbol _scriptMethod;
    private bool _globalFunctionsDeclared;
    private bool _globalStatementsBound;

    public TopLevelBinder(
        Binder parent,
        SemanticModel semanticModel,
        SourceMethodSymbol scriptMethod,
        SynthesizedMainMethodSymbol entryPointMethod,
        CompilationUnitSyntax compilationUnit)
        : base(scriptMethod, parent)
    {
        SemanticModel = semanticModel;
        _compilationUnit = compilationUnit;
        _scriptMethod = scriptMethod;
        EntryPointMethod = entryPointMethod;
    }

    public override SemanticModel SemanticModel { get; }

    public SynthesizedMainMethodSymbol EntryPointMethod { get; }

    public SourceMethodSymbol ScriptMethod => _scriptMethod;

    public MethodSymbol MainMethod => _scriptMethod;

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
            var binder = SemanticModel.GetBinder(localFunc, this);
            if (binder is FunctionBinder lfBinder)
            {
                var symbol = lfBinder.GetMethodSymbol();
                if (_functions.TryGetValue(symbol.Name, out var existing) && existing.Any(candidate => HaveSameSignature(candidate, symbol)))
                    SemanticModel.ReportTopLevelFunctionAlreadyDefined(symbol.Name, localFunc.Identifier.GetLocation());
                else
                    DeclareFunction(symbol);
            }
        }

        if (declaredAny)
            _globalFunctionsDeclared = true;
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

        if (_scriptMethod.IsAsync)
        {
            _scriptMethod.SetReturnType(AsyncReturnTypeUtilities.InferAsyncReturnType(Compilation, inferredResultType));
            EntryPointMethod.SetReturnType(EntryPointSignature.ResolveBridgeReturnType(Compilation, _scriptMethod.ReturnType));
            return;
        }

        _scriptMethod.SetReturnType(inferredResultType);
    }

    TypeSymbol TopLevelResultServices.GetSpecialType(SpecialType type) => Compilation.GetSpecialType(type);

    NamedTypeSymbol? TopLevelResultServices.GetTypeByMetadataName(string name)
        => Compilation.GetTypeByMetadataName(name) as NamedTypeSymbol;

    TypeSymbol? TopLevelResultServices.BindPayload(ExpressionSyntax expression)
        => BindExpression(expression, allowReturn: false).Type;

    public override Symbol? LookupSymbol(string name)
    {
        var paramSymbol = _scriptMethod.Parameters.FirstOrDefault(p => p.Name == name);
        if (paramSymbol is not null)
            return paramSymbol;

        var parentSymbol = base.LookupSymbol(name);
        if (parentSymbol != null)
            return parentSymbol;

        var currentNamespace = CurrentNamespace;
        if (currentNamespace is not null)
        {
            var namespaceMember = currentNamespace.GetMembers(name).FirstOrDefault();
            if (namespaceMember is not null)
                return namespaceMember;
        }

        return Compilation.SymbolLookup.GetGlobalMembersSourceFirst(name).FirstOrDefault();
    }

    public IEnumerable<ParameterSymbol> GetParameters()
    {
        return _scriptMethod.Parameters;
    }

    public void DeclareFunction(MethodSymbol symbol)
    {
        AddFunctionToScope(symbol);
    }
}
