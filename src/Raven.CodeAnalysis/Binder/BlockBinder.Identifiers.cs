using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : IdentifierServices
{
    private BoundExpression BindIdentifierName(IdentifierNameSyntax syntax,
        bool allowEventAccess = false, bool applyFlowNarrowing = true)
        => IdentifierBinding.Bind(this, syntax, allowEventAccess, applyFlowNarrowing);

    private Symbol? LookupIdentifierSymbol(IdentifierNameSyntax syntax, string name)
        => this switch
        {
            TopLevelBinder topLevel => topLevel.LookupSymbolAt(name, syntax),
            FunctionExpressionBinder lambda => lambda.LookupSymbolAt(name, syntax),
            _ => LookupSymbol(name)
        };

    Symbol? IdentifierServices.LookupAt(IdentifierNameSyntax syntax, string name)
        => LookupIdentifierSymbol(syntax, name);

    bool IdentifierServices.NeedsTypeArguments(NamedTypeSymbol type)
        => RequiresExplicitTypeArguments(NormalizeDefinition(type));

    LocalSymbol? IdentifierServices.RebindLocal(VariableDeclaratorSyntax declaration)
    {
        if (!SyntaxReferenceKey.TryCreate(declaration, out var key) || !_localDeclarationUpgradesInProgress.Add(key))
            return null;

        try
        {
            return BindLocalDeclaration(declaration).Local;
        }
        finally
        {
            _localDeclarationUpgradesInProgress.Remove(key);
        }
    }

    BoundExpression IdentifierServices.Narrow(BoundExpression access, Symbol symbol)
        => ApplyIsNotNullNarrowing(access, symbol);

    // Known method groups do not need the final lexical type candidate.
    IEnumerable<Symbol> IdentifierServices.MethodCandidatesNamed(string name)
        => BlockCandidates.Named(this, name, BlockLookupKind.MethodGroup);

    bool IdentifierServices.HasCase(string name) => HasUnionCase(name);

    void IdentifierServices.CacheFailure(IdentifierNameSyntax syntax, BoundErrorExpression error)
        => CacheBoundNode(syntax, error);
}
