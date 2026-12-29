using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : IdentifierServices
{
    private HashSet<SyntaxReferenceKey>? _localDeclarationUpgradesInProgress;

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
        if (!SyntaxReferenceKey.TryCreate(declaration, out var key))
            return null;

        var upgrades = _localDeclarationUpgradesInProgress ??= new();
        if (!upgrades.Add(key))
            return null;

        try
        {
            return BindLocalDeclaration(declaration).Local;
        }
        finally
        {
            upgrades.Remove(key);
        }
    }

    BoundExpression IdentifierServices.Narrow(BoundExpression access, Symbol symbol)
    {
        if (!Compilation.Options.EnableIsNotNullNarrowing ||
            !_isNotNullNarrowedSymbols.Contains(symbol) ||
            access.Type is not { IsNullable: true } nullableType ||
            !nullableType.TryGetNullableUnderlyingType(out var underlyingType))
        {
            return access;
        }

        if (nullableType.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
            return new BoundNullableValueExpression(access, underlyingType);

        return new BoundConversionExpression(
            access,
            underlyingType,
            new Conversion(isImplicit: true, isIdentity: true, isReference: !underlyingType.IsValueType),
            isNullableSuppression: true);
    }

    // Known method groups do not need the final lexical type candidate.
    IEnumerable<Symbol> IdentifierServices.MethodCandidatesNamed(string name)
        => BlockCandidates.Named(this, name, BlockLookupKind.MethodGroup);

    private bool HasUnionCase(string name, int? typeArgumentCount = null)
        => UnionCaseLookup.FindFirst(this, _containingSymbol, name, typeArgumentCount) is not null;

    bool IdentifierServices.HasCase(string name) => HasUnionCase(name);

    void IdentifierServices.CacheFailure(IdentifierNameSyntax syntax, BoundErrorExpression error)
        => CacheBoundNode(syntax, error);
}
