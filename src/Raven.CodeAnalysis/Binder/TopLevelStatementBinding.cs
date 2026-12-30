using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface TopLevelStatementServices
{
    bool IsSubmission { get; }
    MethodSymbol MainMethod { get; }
    TypeSymbol UnitType { get; }
    void ApplyInferredTopLevelReturnTypes(IReadOnlyList<GlobalStatementSyntax> statements);
    void DeclareGlobalFunctions(IEnumerable<GlobalStatementSyntax> statements);
    BoundStatement BindStatement(StatementSyntax statement);
    LocalSymbol? GetDeclaredLocal(VariableDeclaratorSyntax declarator);
}

internal static class TopLevelStatementBinding
{
    internal static BoundBlockStatement Bind(TopLevelStatementServices services, IReadOnlyList<GlobalStatementSyntax> statements)
    {
        services.ApplyInferredTopLevelReturnTypes(statements);
        services.DeclareGlobalFunctions(statements);

        var count = statements.Count;
        var bound = ImmutableArray.CreateBuilder<BoundStatement>(count);
        for (var i = 0; i < count; i++)
        {
            var syntax = statements[i].Statement;
            var statement = services.BindStatement(syntax);
            if (i == count - 1 && services.IsSubmission && syntax is ExpressionStatementSyntax &&
                statement is BoundExpressionStatement expression &&
                expression.Expression.Type is TypeSymbol resultType &&
                resultType.SpecialType is not (SpecialType.System_Unit or SpecialType.System_Void))
            {
                var value = expression.Expression;
                var result = new SubmissionResultSymbol(resultType, services.MainMethod);
                statement = new BoundExpressionStatement(new BoundLocalAssignmentExpression(
                    result, new BoundLocalAccess(result), value, services.UnitType));
            }

            bound.Add(statement);
        }

        ImmutableArray<LocalSymbol>.Builder? locals = null;
        for (var i = 0; i < count; i++)
        {
            if (statements[i].Statement is not UseDeclarationStatementSyntax { InBlockClause: null } declaration)
                continue;

            foreach (var declarator in declaration.Declaration.Declarators)
            {
                if (services.GetDeclaredLocal(declarator) is { } local)
                    (locals ??= ImmutableArray.CreateBuilder<LocalSymbol>()).Add(local);
            }
        }

        return new BoundBlockStatement(bound.MoveToImmutable(), locals?.DrainToImmutable() ?? ImmutableArray<LocalSymbol>.Empty);
    }
}
