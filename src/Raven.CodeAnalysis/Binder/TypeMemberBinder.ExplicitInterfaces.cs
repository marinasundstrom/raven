using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private NamedTypeSymbol? ResolveNamedTypeSyntax(Binder binder, TypeSyntax typeSyntax)
    {
        return binder.TryBindNamedTypeFromTypeSyntax(typeSyntax, out var namedType, reportDiagnostics: true)
            ? namedType
            : null;
    }

    private bool ImplementsInterface(NamedTypeSymbol interfaceType)
    {
        var seen = new HashSet<Symbol>(SymbolEqualityComparer.Default);
        EnsureInterfaceHierarchy(_containingType, seen);
        var implemented = seen.Contains(interfaceType);
        EnsureInterfaceHierarchy(interfaceType, seen);
        if (implemented)
            return true;

        // AllInterfaces also includes interfaces inherited through the base class.
        foreach (var inherited in _containingType.AllInterfaces)
            if (SymbolEqualityComparer.Default.Equals(inherited, interfaceType))
                return true;

        return false;
    }

    private void EnsureInterfaceHierarchy(NamedTypeSymbol type, HashSet<Symbol> seen)
    {
        if (!seen.Add(type))
            return;

        var source = type as SourceNamedTypeSymbol ?? type.OriginalDefinition as SourceNamedTypeSymbol;
        if (source is not null)
        {
            foreach (var reference in source.DeclaringSyntaxReferences)
            {
                if (reference.SyntaxTree is not { } tree)
                    continue;

                var model = SemanticModel.GetDeclaringSemanticModel(source, tree);
                if (!model.RootBinderCreated)
                    model.EnsureRootBinderCreated();
            }
        }

        foreach (var inherited in type.Interfaces)
            EnsureInterfaceHierarchy(inherited, seen);
    }

    private ImmutableArray<Symbol> GetExplicitInterfaceMembers(NamedTypeSymbol interfaceType, string name)
    {
        SemanticModel.TryEnsureSourceTypeMemberSignatureDeclared(interfaceType, name, out var lookupType);
        return lookupType.GetMembers(name);
    }

    private MethodSymbol? FindExplicitInterfaceImplementation(
        NamedTypeSymbol interfaceType, string methodName, TypeSymbol returnType,
        (TypeSymbol type, RefKind refKind)[] parameters, ImmutableArray<TypeSymbol> typeArguments)
    {
        foreach (var member in GetExplicitInterfaceMembers(interfaceType, methodName))
        {
            if (member is not MethodSymbol method || method.IsStatic || method.IsFinal ||
                method.Arity != typeArguments.Length || method.Parameters.Length != parameters.Length ||
                !AccessibilityUtilities.IsAccessible(method, _containingType))
                continue;

            // Compare in the implementation's type parameter context, but retain the interface slot.
            MethodSymbol signature = method.Arity == 0 ? method : new ConstructedMethodSymbol(method, typeArguments);
            var compilation = SemanticModel.Compilation;
            if (compilation.HasNativeSelfContract && RuntimeSelfTypes.Contains(compilation, signature))
                signature = new NativeSelfMethodSymbol(compilation, _containingType, signature);

            if (ReturnTypesMatch(returnType, signature.ReturnType) && ExplicitImplementationSignaturesMatch(signature, parameters))
                return method;
        }

        return null;
    }

    private PropertySymbol? FindExplicitInterfacePropertyImplementation(
        NamedTypeSymbol interfaceType, string propertyName, TypeSymbol propertyType, bool isIndexer,
        (TypeSymbol type, RefKind refKind)[] parameters)
    {
        foreach (var member in GetExplicitInterfaceMembers(interfaceType, propertyName))
        {
            if (member is not PropertySymbol property || property.IsStatic || property.IsIndexer != isIndexer ||
                !AccessibilityUtilities.IsAccessible(property, _containingType))
                continue;

            var compilation = SemanticModel.Compilation;
            PropertySymbol signature = compilation.HasNativeSelfContract &&
                (isIndexer || RuntimeSelfTypes.Contains(compilation, property.Type))
                ? new NativeSelfPropertySymbol(compilation, _containingType, property)
                : property;
            if (TypesMatchForExplicitImplementation(signature.Type, propertyType) &&
                (!isIndexer || IndexerParametersMatch(signature, parameters)))
                return property;
        }

        return null;
    }

    private EventSymbol? FindExplicitInterfaceEventImplementation(NamedTypeSymbol interfaceType, string eventName, TypeSymbol eventType)
    {
        foreach (var member in GetExplicitInterfaceMembers(interfaceType, eventName))
        {
            if (member is EventSymbol candidate && !candidate.IsStatic &&
                AccessibilityUtilities.IsAccessible(candidate, _containingType) &&
                TypesMatchForExplicitImplementation(candidate.Type, eventType))
                return candidate;
        }

        return null;
    }

    private static string GetInterfaceMetadataName(NamedTypeSymbol interfaceType)
    {
        // Explicit members of different constructions need distinct CLR member names.
        if (interfaceType.Arity > 0)
            return interfaceType.ToDisplayString(new SymbolDisplayFormat()
                .WithTypeQualificationStyle(SymbolDisplayTypeQualificationStyle.NameAndContainingTypesAndNamespaces)
                .WithGenericsOptions(SymbolDisplayGenericsOptions.IncludeTypeParameters));

        var metadataName = interfaceType.ToFullyQualifiedMetadataName();
        if (!string.IsNullOrEmpty(metadataName) && metadataName[0] == '.')
            return metadataName[1..];

        return metadataName;
    }

    private static bool ExplicitImplementationSignaturesMatch(MethodSymbol existing, (TypeSymbol type, RefKind refKind)[] parameters)
    {
        if (existing.Parameters.Length != parameters.Length)
            return false;

        for (int i = 0; i < parameters.Length; i++)
        {
            var existingParam = existing.Parameters[i];
            var newParam = parameters[i];

            if (existingParam.RefKind != newParam.refKind)
                return false;

            if (!TypesMatchForExplicitImplementation(existingParam.Type, newParam.type))
                return false;
        }

        return true;
    }
}
