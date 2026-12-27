using System.Collections.Immutable;
using System.Threading;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

/// <summary>A type-valued requirement identified by its declaring interface and member name.</summary>
public sealed record AssociatedTypeRequirement(INamedTypeSymbol DeclaringInterface, string Name)
{
    /// <summary>Returns the associated member names of an interface in declaration order.</summary>
    public static ImmutableArray<string> GetNames(INamedTypeSymbol contract)
        => contract.TypeKind == TypeKind.Interface
            ? AssociatedTypeBinding.DeclarationNames((INamedTypeSymbol)contract.OriginalDefinition)
            : [];
}

/// <summary>The selected interface conformance and its type argument, which may still be open.</summary>
public sealed record AssociatedTypeProjectionInfo(ITypeSymbol Receiver, AssociatedTypeRequirement Requirement,
    INamedTypeSymbol Conformance, ITypeSymbol BoundType);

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
        var options = function is not null && GetDeclaredSymbol(function) is IMethodSymbol method
            ? new Binder.TypeResolutionOptions {
                TypeParameterSubstitutions = method.TypeParameters.ToDictionary(p => p.Name, p => (ITypeSymbol)p)
            } : null;
        return GetBinder(syntax).BindTypeSyntax(syntax, options);
    }
}

public partial class Compilation
{
    /// <summary>Finds native associated bindings by member name, retaining every matching interface owner.</summary>
    public ImmutableArray<AssociatedTypeProjectionInfo> GetAssociatedTypeBindings(ITypeSymbol receiver, string name)
    {
        if (Options.TargetPlatform != TargetPlatform.NeoCLR)
            return [];
        IEnumerable<INamedTypeSymbol> views = receiver.AllInterfaces;
        if (receiver is INamedTypeSymbol { TypeKind: TypeKind.Interface } contract)
            views = views.Prepend(contract);
        if (receiver is ITypeParameterSymbol parameter)
            views = views.Concat(parameter.ConstraintTypes.OfType<IIntersectionTypeSymbol>()
                .SelectMany(i => i.ConstituentTypes.OfType<INamedTypeSymbol>()));
        return [.. views.Distinct<INamedTypeSymbol>(SymbolEqualityComparer.Default)
            .Where(view => view.TypeKind == TypeKind.Interface && AssociatedTypeBinding.Slot(view, name) >= 0)
            .Select(view => AssociatedTypeBinding.Project(receiver, view, name))];
    }
}
