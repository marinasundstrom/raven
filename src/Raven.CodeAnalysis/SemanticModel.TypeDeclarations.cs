using System.Collections.Immutable;
using System.Threading;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

/// <summary>A type-valued requirement identified by its declaring interface and member name.</summary>
public sealed record AssociatedTypeRequirement(NamedTypeSymbol DeclaringInterface, string Name)
{
    /// <summary>Returns the associated member names of an interface in declaration order.</summary>
    public static ImmutableArray<string> GetNames(NamedTypeSymbol contract)
        => contract.TypeKind == TypeKind.Interface
            ? AssociatedTypeBinding.DeclarationNames((NamedTypeSymbol)contract.OriginalDefinition)
            : [];
}

/// <summary>The selected interface conformance and its type argument, which may still be open.</summary>
public sealed record AssociatedTypeProjectionInfo(TypeSymbol Receiver, AssociatedTypeRequirement Requirement,
    NamedTypeSymbol Conformance, TypeSymbol BoundType);

public partial class SemanticModel
{
    /// <summary>Returns the unique association selected by a native projection, including its open witness.</summary>
    public AssociatedTypeProjectionInfo? GetAssociatedTypeInfo(AssociatedTypeSyntax syntax)
    {
        ValidateSyntaxNode(syntax, nameof(syntax));
        using var access = EnterSemanticAccess(CancellationToken.None);
        using var query = EnterSemanticQueryBinding();
        EnsureBindingReadyForSemanticQuery();
        return BindDeclaredTypeUse(syntax).Projection;
    }

    private Binder.ResolveTypeResult BindDeclaredTypeUse(TypeSyntax syntax)
    {
        var function = syntax.Ancestors().OfType<FunctionStatementSyntax>().FirstOrDefault();
        var options = function is not null && GetDeclaredSymbol(function) is MethodSymbol method
            ? new Binder.TypeResolutionOptions {
                TypeParameterSubstitutions = method.TypeParameters.ToDictionary(p => p.Name, p => (TypeSymbol)p)
            } : null;
        return GetBinder(syntax).BindTypeSyntax(syntax, options);
    }
}

public partial class Compilation
{
    /// <summary>Finds native associated bindings by member name, retaining every matching interface owner.</summary>
    public ImmutableArray<AssociatedTypeProjectionInfo> GetAssociatedTypeBindings(TypeSymbol receiver, string name)
    {
        if (Options.TargetPlatform != TargetPlatform.NeoCLR)
            return [];
        IEnumerable<NamedTypeSymbol> views = receiver.AllInterfaces;
        if (receiver is NamedTypeSymbol { TypeKind: TypeKind.Interface } contract)
            views = views.Prepend(contract);
        if (receiver is TypeParameterSymbol parameter)
            views = views.Concat(parameter.ConstraintTypes.OfType<IntersectionTypeSymbol>()
                .SelectMany(i => i.ConstituentTypes.OfType<NamedTypeSymbol>()));
        return [.. views.Distinct<NamedTypeSymbol>(SymbolEqualityComparer.Default)
            .Where(view => view.TypeKind == TypeKind.Interface && AssociatedTypeBinding.Slot(view, name) >= 0)
            .Select(view => AssociatedTypeBinding.Project(receiver, view, name))];
    }
}
