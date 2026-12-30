using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private static bool HasTypeInfo(TypeInfo typeInfo)
        => typeInfo.Type is not null || typeInfo.ConvertedType is not null;

    private static bool HasNonErrorTypeInfo(TypeInfo typeInfo)
        => typeInfo.Type is { TypeKind: not TypeKind.Error } ||
           typeInfo.ConvertedType is { TypeKind: not TypeKind.Error };

    private bool TryGetCachedBoundSymbolInfo(SyntaxNode node, out SymbolInfo info)
    {
        if (TryGetCachedBoundNode(node) is not { } boundNode)
        {
            info = default;
            return false;
        }

        info = boundNode switch
        {
            BoundExpression expression => expression.GetSymbolInfo(),
            BoundStatement statement => statement.GetSymbolInfo(),
            _ => default
        };
        if (!HasSymbolInfo(info))
            return false;

        Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoBoundCacheHit();
        info = ProjectBackingFieldSymbolsToAssociatedProperty(node, info);
        StoreSymbolMapping(node, info);
        return true;
    }

    private static bool HasSymbolInfo(SymbolInfo info)
        => info.Symbol is not null || !info.CandidateSymbols.IsDefaultOrEmpty;

    private static bool HasInvocationTargetSymbolInfo(SymbolInfo info)
    {
        if (info.Symbol is MethodSymbol)
            return true;
        if (info.CandidateSymbols.IsDefaultOrEmpty)
            return false;

        foreach (var candidate in info.CandidateSymbols)
        {
            if (candidate is MethodSymbol)
                return true;
        }

        return false;
    }

    private static SymbolInfo ProjectBackingFieldSymbolsToAssociatedProperty(SyntaxNode node, SymbolInfo info)
    {
        if (GetSymbolProjection(node, info.Symbol) is not { } projected)
            return info;

        var candidates = info.CandidateSymbols;
        // A successful binding normally repeats the selected symbol as its only candidate.
        if (candidates.IsDefaultOrEmpty || (candidates.Length == 1 && ReferenceEquals(candidates[0], info.Symbol)))
            return new SymbolInfo(projected, [projected], info.CandidateReason);

        var changed = false;
        var builder = ImmutableArray.CreateBuilder<Symbol>(candidates.Length);
        foreach (var candidate in candidates)
        {
            var replacement = ReferenceEquals(candidate, info.Symbol) ? projected : GetSymbolProjection(node, candidate);
            if (replacement is not null)
                changed = true;

            var symbol = replacement ?? candidate;
            if (!builder.Contains(symbol, SymbolEqualityComparer.Default))
                builder.Add(symbol);
        }

        if (!changed && SymbolEqualityComparer.Default.Equals(info.Symbol, projected))
            return info;

        return new SymbolInfo(projected, builder.ToImmutable(), info.CandidateReason);
    }

    private static Symbol? GetSymbolProjection(SyntaxNode node, Symbol? symbol)
    {
        if (node is IdentifierNameSyntax identifier &&
            !IsExplicitMemberName(identifier) &&
            GetPrimaryConstructorCaptureParameter(symbol) is { } parameter)
        {
            return parameter;
        }

        var associated = symbol switch
        {
            MethodSymbol method => method.AssociatedSymbol,
            FieldSymbol field when node is not IdentifierNameSyntax { Identifier.Text: "field" } => field.AssociatedSymbol,
            _ => null
        };
        return associated is PropertySymbol or EventSymbol ? associated : null;
    }

    private static bool IsExplicitMemberName(IdentifierNameSyntax identifier)
        => identifier.Parent is MemberAccessExpressionSyntax memberAccess &&
           ReferenceEquals(memberAccess.Name, identifier);

    private static ParameterSymbol? GetPrimaryConstructorCaptureParameter(Symbol? symbol)
    {
        while (symbol is not null)
        {
            var initializer = symbol switch
            {
                SourceFieldSymbol field => field.Initializer,
                SourcePropertySymbol property => property.BackingField?.Initializer,
                _ => null
            };
            if (initializer is BoundParameterAccess access)
            {
                foreach (var reference in symbol.DeclaringSyntaxReferences)
                {
                    if (reference.GetSyntax() is ParameterSyntax)
                        return access.Parameter;
                }
            }

            var underlying = symbol.UnderlyingSymbol;
            if (ReferenceEquals(underlying, symbol))
                break;
            symbol = underlying;
        }

        return null;
    }
}
