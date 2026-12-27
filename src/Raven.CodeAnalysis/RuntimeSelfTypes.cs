using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface IImportedSelfConstraint
{
    bool RequiresStructReceiver { get; }
}

internal static class RuntimeSelfTypes
{
    internal const string StructReceiverMarker = "RequiresStructReceiverAttribute";

    internal static bool DeclaresStructReceiver(INamedTypeSymbol contract)
    {
        if (contract.OriginalDefinition is not INamedTypeSymbol { TypeKind: TypeKind.Interface } definition)
            return false;
        if (definition is IImportedSelfConstraint imported)
            return imported.RequiresStructReceiver;
        if (definition.TypeParameters.Any(parameter => parameter.Name == "Self"))
            return false;
        return definition.DeclaringSyntaxReferences.Any(reference =>
            reference.GetSyntax() is InterfaceDeclarationSyntax declaration &&
            declaration.ConstraintClauses.Any(clause => clause.TypeParameter.Identifier.ValueText == "Self"
                && clause.Constraints.Count == 1 && clause.Constraints[0] is StructConstraintSyntax));
    }

    internal static bool RequiresStructReceiver(INamedTypeSymbol contract)
        => DeclaresStructReceiver(contract) || contract.AllInterfaces.Any(DeclaresStructReceiver);

    internal static INamedTypeSymbol ConformanceOwner(INamedTypeSymbol type, INamedTypeSymbol contract)
    {
        for (var current = type; current is not null; current = current.BaseType)
            if (current.Interfaces.Any(i => i.MetadataIdentityEquals(contract)
                || i.AllInterfaces.Any(inherited => inherited.MetadataIdentityEquals(contract))))
                return current;
        return type;
    }

    internal static bool SatisfiesConstraint(Compilation compilation, ITypeSymbol argument, ITypeSymbol constraint)
        => SatisfiesConstraintCore(compilation, argument, constraint, 0);

    private static bool SatisfiesConstraintCore(Compilation compilation, ITypeSymbol argument, ITypeSymbol constraint, int depth)
    {
        if (depth > 64)
            return false;
        bool Satisfies(ITypeSymbol type, ITypeSymbol bound) => SatisfiesConstraintCore(compilation, type, bound, depth + 1);
        if (argument is IStructuralUnionTypeSymbol sourceUnion)
            return sourceUnion.ConstituentTypes.All(t => Satisfies(t, constraint));
        if (constraint is IIntersectionTypeSymbol intersection)
            return intersection.ConstituentTypes.All(t => Satisfies(argument, t));
        if (argument is ITypeParameterSymbol parameterArgument &&
            (constraint is IStructuralUnionTypeSymbol || parameterArgument.ConstraintTypes.Any(t => t is IStructuralUnionTypeSymbol or IIntersectionTypeSymbol)))
            return parameterArgument.ConstraintTypes.Any(t => Satisfies(t, constraint));
        if (constraint is IStructuralUnionTypeSymbol union)
            return union.ConstituentTypes.Any(t => Satisfies(argument, t));
        if (argument is IIntersectionTypeSymbol sourceIntersection)
            return sourceIntersection.ConstituentTypes.Any(t => Satisfies(t, constraint));
        if (!SemanticFacts.SatisfiesTypeConstraint(argument, constraint))
            return false;
        if (!compilation.HasNativeSelfContract
            || constraint is not INamedTypeSymbol { TypeKind: TypeKind.Interface } contract)
            return true;
        if (!HasSelfContract(compilation, contract))
            return true;
        if (argument is ITypeParameterSymbol parameter)
            return parameter.ConstraintTypes.Any(bound => bound is INamedTypeSymbol { TypeKind: TypeKind.Interface } i
                && (i.MetadataIdentityEquals(contract) || i.AllInterfaces.Any(parent => parent.MetadataIdentityEquals(contract))));
        return argument is INamedTypeSymbol { TypeKind: not TypeKind.Interface } named
            && ConformanceOwner(named, contract).MetadataIdentityEquals(named);
    }

    internal static bool HasSelfContract(Compilation compilation, INamedTypeSymbol contract)
        => compilation.HasNativeSelfContract
            && contract.AllInterfaces.Prepend(contract).Any(i => Contains(compilation, i) || i.GetMembers().Any(member => member switch
            {
                IMethodSymbol method => Contains(compilation, method),
                IPropertySymbol property => Contains(compilation, property.Type),
                _ => false
            }));

    internal static bool IsSelf(Compilation compilation, ITypeSymbol type)
        => compilation.HasNativeSelfContract && compilation.Options.RuntimeSelfTypeContract is { } contract
            && type.ContainingAssembly?.Name == contract.AssemblyName
            && type.ToFullyQualifiedMetadataName() == contract.TypeName;

    internal static ITypeSymbol Substitute(Compilation compilation, ITypeSymbol type, ITypeSymbol implementingType)
    {
        if (!Contains(compilation, type))
            return type;
        if (IsSelf(compilation, type))
            return compilation.SelfImplementingType(implementingType);
        if (type is IArrayTypeSymbol array)
            return compilation.CreateArrayTypeSymbol(Substitute(compilation, array.ElementType, implementingType), array.Rank);
        if (type is INamedTypeSymbol named && !named.TypeArguments.IsDefaultOrEmpty)
            return ((INamedTypeSymbol)named.ConstructedFrom!).Construct(named.TypeArguments.Select(t => Substitute(compilation, t, implementingType)).ToArray());
        return type;
    }

    internal static bool Contains(Compilation compilation, ITypeSymbol type)
        => IsSelf(compilation, type)
            || type is IArrayTypeSymbol array && Contains(compilation, array.ElementType)
            || type is INamedTypeSymbol named && named.TypeArguments.Any(t => Contains(compilation, t));

    internal static bool Contains(Compilation compilation, IMethodSymbol method)
        => Contains(compilation, method.ReturnType) || method.Parameters.Any(p => Contains(compilation, p.Type));
}
