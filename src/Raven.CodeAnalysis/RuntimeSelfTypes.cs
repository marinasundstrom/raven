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

    internal static bool DeclaresStructReceiver(NamedTypeSymbol contract)
    {
        if (contract.OriginalDefinition is not NamedTypeSymbol { TypeKind: TypeKind.Interface } definition)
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

    internal static bool RequiresStructReceiver(NamedTypeSymbol contract)
        => DeclaresStructReceiver(contract) || contract.AllInterfaces.Any(DeclaresStructReceiver);

    internal static NamedTypeSymbol SignatureOwner(RuntimeSelfTypeServices compilation, NamedTypeSymbol type, Symbol requirement)
        => compilation.HasNativeSelfContract ? ConformanceOwner(type, requirement.ContainingType!) : type;

    internal static NamedTypeSymbol ConformanceOwner(NamedTypeSymbol type, NamedTypeSymbol contract)
    {
        for (var current = type; current is not null; current = current.BaseType)
            if (current.Interfaces.Any(i => i.MetadataIdentityEquals(contract)
                || i.AllInterfaces.Any(inherited => inherited.MetadataIdentityEquals(contract))))
                return current;
        return type;
    }

    internal static bool SatisfiesConstraint(RuntimeSelfTypeServices compilation, TypeSymbol argument, TypeSymbol constraint)
        => SatisfiesConstraintCore(compilation, argument, constraint, 0);

    private static bool SatisfiesConstraintCore(RuntimeSelfTypeServices compilation, TypeSymbol argument, TypeSymbol constraint, int depth)
    {
        if (depth > 64)
            return false;
        bool Satisfies(TypeSymbol type, TypeSymbol bound) => SatisfiesConstraintCore(compilation, type, bound, depth + 1);
        if (argument is StructuralUnionTypeSymbol sourceUnion)
            return sourceUnion.ConstituentTypes.All(t => Satisfies(t, constraint));
        if (constraint is IntersectionTypeSymbol intersection)
            return intersection.ConstituentTypes.All(t => Satisfies(argument, t));
        if (argument is TypeParameterSymbol parameterArgument &&
            (constraint is StructuralUnionTypeSymbol || parameterArgument.ConstraintTypes.Any(t => t is StructuralUnionTypeSymbol or IntersectionTypeSymbol)))
            return parameterArgument.ConstraintTypes.Any(t => Satisfies(t, constraint));
        if (constraint is StructuralUnionTypeSymbol union)
            return union.ConstituentTypes.Any(t => Satisfies(argument, t));
        if (argument is IntersectionTypeSymbol sourceIntersection)
            return sourceIntersection.ConstituentTypes.Any(t => Satisfies(t, constraint));
        if (!SemanticFacts.SatisfiesTypeConstraint(argument, constraint))
            return false;
        if (!compilation.HasNativeSelfContract
            || constraint is not NamedTypeSymbol { TypeKind: TypeKind.Interface } contract)
            return true;
        if (!HasSelfContract(compilation, contract))
            return true;
        if (argument is TypeParameterSymbol parameter)
            return parameter.ConstraintTypes.Any(bound => bound is NamedTypeSymbol { TypeKind: TypeKind.Interface } i
                && (i.MetadataIdentityEquals(contract) || i.AllInterfaces.Any(parent => parent.MetadataIdentityEquals(contract))));
        return argument is NamedTypeSymbol { TypeKind: not TypeKind.Interface } named
            && ConformanceOwner(named, contract).MetadataIdentityEquals(named);
    }

    internal static bool HasSelfContract(RuntimeSelfTypeServices compilation, NamedTypeSymbol contract)
        => compilation.HasNativeSelfContract
            && contract.AllInterfaces.Prepend(contract).Any(i => Contains(compilation, i) || i.GetMembers().Any(member => member switch
            {
                MethodSymbol method => Contains(compilation, method),
                PropertySymbol property => Contains(compilation, property.Type),
                _ => false
            }));

    internal static bool IsSelf(RuntimeSelfTypeServices compilation, TypeSymbol type)
        => compilation.HasNativeSelfContract && compilation.RuntimeSelfTypeContract is { } contract
            && type.ContainingAssembly?.Name == contract.AssemblyName
            && type.ToFullyQualifiedMetadataName() == contract.TypeName;

    internal static TypeSymbol Substitute(RuntimeSelfTypeServices compilation, TypeSymbol type, TypeSymbol implementingType)
    {
        if (!Contains(compilation, type))
            return type;
        if (IsSelf(compilation, type))
            return compilation.SelfImplementingType(implementingType);
        if (type is ArrayTypeSymbol array)
            return compilation.CreateArrayTypeSymbol(Substitute(compilation, array.ElementType, implementingType), array.Rank, array.FixedLength);
        if (type is NamedTypeSymbol named)
        {
            var arguments = named.TypeArguments;
            if (arguments.IsDefaultOrEmpty)
                return type;

            var substituted = new TypeSymbol[arguments.Length];
            for (var i = 0; i < arguments.Length; i++)
                substituted[i] = Substitute(compilation, arguments[i], implementingType);
            return ((NamedTypeSymbol)named.ConstructedFrom!).Construct(substituted);
        }

        return type;
    }

    internal static bool Contains(RuntimeSelfTypeServices compilation, TypeSymbol type)
    {
        if (!compilation.HasNativeSelfContract)
            return false;
        if (IsSelf(compilation, type))
            return true;
        if (type is ArrayTypeSymbol array)
            return Contains(compilation, array.ElementType);
        if (type is NamedTypeSymbol named)
        {
            foreach (var argument in named.TypeArguments)
                if (Contains(compilation, argument))
                    return true;
        }

        return false;
    }

    internal static bool Contains(RuntimeSelfTypeServices compilation, MethodSymbol method)
    {
        if (!compilation.HasNativeSelfContract)
            return false;
        if (Contains(compilation, method.ReturnType))
            return true;
        foreach (var parameter in method.Parameters)
            if (Contains(compilation, parameter.Type))
                return true;
        return false;
    }
}
