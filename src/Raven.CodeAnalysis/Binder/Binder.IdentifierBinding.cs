using System;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface SimpleNameLookupServices
{
    NamedTypeSymbol? LookupAccessibleType(string name, int arity);
    NamedTypeLookupResult LookupImportedType(string name, int? arity);
}

internal interface IdentifierBindingServices : SimpleNameLookupServices
{
    TypeSymbol ErrorTypeSymbol { get; }
    bool HasNativeSelfContract { get; }
    NamedTypeSymbol? FindSelfOwner();
    NamedTypeSymbol? ResolveRuntimeSelfType();
    TypeSymbol? LookupSubstitution(string name);
    TypeSymbol? LookupLocalType(string name);
}

internal abstract partial class Binder
{
    internal static ResolveTypeResult BindIdentifier<T>(IdentifierNameSyntax syntax, T context) where T : IdentifierBindingServices
    {
        var identifier = syntax.Identifier;
        var name = identifier.ValueText;
        if (name == "Self" && context.HasNativeSelfContract)
        {
            var self = ResolveSelf(context);
            return self is null
                ? Fail(context.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.TypeNotFound)
                : new ResolveTypeResult { ResolvedType = self };
        }

        if (context.LookupSubstitution(name) is { } substituted)
            return new ResolveTypeResult { ResolvedType = substituted };

        NamedTypeSymbol? mismatch = null;
        if (!identifier.IsMissing && context.LookupLocalType(name) is { } local)
        {
            if (local is not NamedTypeSymbol named)
                return new ResolveTypeResult { ResolvedType = local };
            if (named.IsAlias)
                return NamedResult(named);

            var normalized = NormalizeDefinition(named);
            if (!RequiresExplicitTypeArguments(normalized))
                return NamedResult(normalized);
            if (context.LookupAccessibleType(name, 0) is { } accessible)
                return NamedResult(accessible);

            // Defer diagnostics until we know no import can satisfy the name.
            mismatch = normalized;
        }

        var lookup = context.LookupImportedType(name, mismatch is null ? null : 0);
        if (lookup.IsAmbiguous)
            return Ambiguous(context.ErrorTypeSymbol, syntax, lookup.Candidates);

        if (lookup.Definition is { } definition)
        {
            if (mismatch is not null || !RequiresExplicitTypeArguments(definition))
                return NamedResult(definition);
            mismatch = definition;
        }

        return mismatch is null
            ? Fail(context.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.TypeNotFound)
            : Fail(context.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.ArityMismatch, mismatch);
    }

    private static TypeSymbol? ResolveSelf<T>(T context) where T : IdentifierBindingServices
    {
        var owner = context.FindSelfOwner();
        if (owner is null)
            return null;
        if (owner.TypeKind == TypeKind.Interface)
            return context.ResolveRuntimeSelfType();
        if (!owner.IsGenericType)
            return owner;

        var parameters = owner.TypeParameters;
        var arguments = new TypeSymbol[parameters.Length];
        for (var i = 0; i < arguments.Length; i++)
            arguments[i] = parameters[i];
        return owner.Construct(arguments);
    }

    private static ResolveTypeResult NamedResult(NamedTypeSymbol type)
        => new() { ResolvedType = type, ResolvedNamedDefinition = type };

    private static ResolveTypeResult Ambiguous(TypeSymbol error, TypeSyntax syntax, ImmutableArray<NamedTypeSymbol> candidates)
        => new()
        {
            ResolvedType = error,
            IsAmbiguous = true,
            AmbiguousCandidates = candidates,
            Failed = true,
            FailureKinds = [TypeResolutionFailureKind.Ambiguous],
            Issues = [ResolveTypeResult.ResolutionIssue.Ambiguous(syntax, candidates)]
        };

    protected static NamedTypeSymbol NormalizeDefinition(NamedTypeSymbol named)
        => named.ConstructedFrom as NamedTypeSymbol ?? named;

    protected static bool RequiresExplicitTypeArguments(NamedTypeSymbol named)
    {
        if (named.Arity == 0 || !ReferenceEquals(named, NormalizeDefinition(named)))
            return false;

        var arguments = named.TypeArguments;
        if (arguments.IsDefaultOrEmpty)
            return true;

        var parameters = named.TypeParameters;
        if (arguments.Length != parameters.Length)
            return false;

        for (var i = 0; i < parameters.Length; i++)
        {
            if (!SymbolEqualityComparer.Default.Equals(arguments[i], parameters[i]))
                return false;
        }

        return true;
    }
}
