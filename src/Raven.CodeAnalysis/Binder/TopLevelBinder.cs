

using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

class TopLevelBinder : BlockBinder, TopLevelStatementServices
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
        if (!TryInferTopLevelResultType(globalStatements, out var inferredResultType))
            return;

        if (_scriptMethod.IsAsync)
        {
            _scriptMethod.SetReturnType(AsyncReturnTypeUtilities.InferAsyncReturnType(Compilation, inferredResultType));
            EntryPointMethod.SetReturnType(EntryPointSignature.ResolveBridgeReturnType(Compilation, _scriptMethod.ReturnType));
            return;
        }

        _scriptMethod.SetReturnType(inferredResultType);
    }

    private bool TryInferTopLevelResultType(
        IReadOnlyList<GlobalStatementSyntax> globalStatements,
        out TypeSymbol inferredResultType)
    {
        inferredResultType = null!;

        TypeSymbol? okType = null;
        TypeSymbol? errorType = null;
        var foundResultReturn = false;

        using (_diagnostics.CreateNonReportingScope())
        {
            foreach (var statement in globalStatements)
            {
                CollectResultReturnTypes(statement.Statement, ref okType, ref errorType, ref foundResultReturn);
            }
        }

        if (!foundResultReturn)
            return false;

        okType ??= Compilation.GetSpecialType(SpecialType.System_Unit);
        errorType ??= Compilation.GetSpecialType(SpecialType.System_Object);

        if (okType.TypeKind == TypeKind.Error || errorType.TypeKind == TypeKind.Error)
            return false;

        var resultDefinition = LookupType("Result") as NamedTypeSymbol;
        if (resultDefinition is null || resultDefinition.Arity != 2)
            resultDefinition = Compilation.GetTypeByMetadataName("System.Result`2") as NamedTypeSymbol;
        if (resultDefinition is null || resultDefinition.Arity != 2)
            return false;

        inferredResultType = resultDefinition.Construct(okType, errorType);
        return inferredResultType.TypeKind != TypeKind.Error;
    }

    private void CollectResultReturnTypes(
        SyntaxNode node,
        ref TypeSymbol? okType,
        ref TypeSymbol? errorType,
        ref bool foundResultReturn)
    {
        if (IsNestedFunctionBoundary(node))
            return;

        if (node is ReturnStatementSyntax returnStatement)
        {
            if (TryGetResultReturnPayload(returnStatement.Expression, out var isOkCase, out var payloadType))
            {
                foundResultReturn = true;
                if (payloadType is not null && payloadType.TypeKind != TypeKind.Error)
                {
                    if (isOkCase)
                        okType = MergeInferenceType(okType, payloadType);
                    else
                        errorType = MergeInferenceType(errorType, payloadType);
                }
            }

            return;
        }

        if (node is ExpressionStatementSyntax expressionStatement)
        {
            if (TryGetResultReturnPayload(expressionStatement.Expression, out var isOkCase, out var payloadType))
            {
                foundResultReturn = true;
                if (payloadType is not null && payloadType.TypeKind != TypeKind.Error)
                {
                    if (isOkCase)
                        okType = MergeInferenceType(okType, payloadType);
                    else
                        errorType = MergeInferenceType(errorType, payloadType);
                }
            }
        }

        foreach (var child in node.ChildNodes())
        {
            if (IsNestedFunctionBoundary(child))
                continue;

            CollectResultReturnTypes(child, ref okType, ref errorType, ref foundResultReturn);
        }
    }

    private static bool IsNestedFunctionBoundary(SyntaxNode node)
        => node is FunctionStatementSyntax or FunctionExpressionSyntax;

    private bool TryGetResultReturnPayload(
        ExpressionSyntax? expression,
        out bool isOkCase,
        out TypeSymbol? payloadType)
    {
        isOkCase = false;
        payloadType = null;

        if (expression is null)
            return false;

        if (expression is MemberBindingExpressionSyntax bareCase)
        {
            var name = bareCase.Name.Identifier.ValueText;
            if (!ResultFacts.IsCaseName(name))
            {
                return false;
            }

            isOkCase = string.Equals(name, ResultFacts.OkCaseName, StringComparison.Ordinal);
            payloadType = Compilation.GetSpecialType(SpecialType.System_Unit);
            return true;
        }

        if (expression is not InvocationExpressionSyntax invocation ||
            invocation.Expression is not MemberBindingExpressionSyntax memberBinding)
        {
            return false;
        }

        var memberName = memberBinding.Name.Identifier.ValueText;
        if (!ResultFacts.IsCaseName(memberName))
        {
            return false;
        }

        isOkCase = string.Equals(memberName, ResultFacts.OkCaseName, StringComparison.Ordinal);

        if (invocation.ArgumentList.Arguments.Count == 0)
        {
            payloadType = Compilation.GetSpecialType(SpecialType.System_Unit);
            return true;
        }

        var payloadExpression = BindExpression(invocation.ArgumentList.Arguments[0].Expression, allowReturn: false);
        payloadType = payloadExpression.Type?.GetNonNullableType();
        return true;
    }

    private static TypeSymbol? MergeInferenceType(TypeSymbol? current, TypeSymbol incoming)
    {
        incoming = TypeSymbolNormalization.NormalizeForInference(incoming);

        if (current is null)
            return incoming;

        if (SymbolEqualityComparer.Default.Equals(current, incoming))
            return current;

        return TypeSymbolNormalization.GetBestCommonType([current, incoming]);
    }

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
