using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    // Index syntax only. Binding and arity selection still use the current declaration state.
    private ILookup<string, BaseTypeDeclarationSyntax>? _localTypeDeclarations;

    private ILookup<string, BaseTypeDeclarationSyntax> LocalTypeDeclarations =>
        _localTypeDeclarations ?? LazyInitializer.EnsureInitialized(ref _localTypeDeclarations,
            () => SyntaxTree.GetRoot().DescendantNodes().OfType<BaseTypeDeclarationSyntax>()
                .ToLookup(static declaration => declaration.Identifier.ValueText, StringComparer.Ordinal));

    private bool TryLookupAvailableNamedType(string name, int arity, out NamedTypeSymbol? type)
    {
        type = null;
        if (string.IsNullOrEmpty(name))
            return false;

        if (Compilation.TryGetDeclaredTypeSymbol(name, arity, out var declaredType))
        {
            type = declaredType;
            return true;
        }

        foreach (var declaration in LocalTypeDeclarations[name])
        {
            var candidate = TryDeclareAvailableSourceTypeSymbol(declaration, out var sourceType)
                ? sourceType
                : GetDeclaredSymbol(declaration) as NamedTypeSymbol;
            if (candidate is not null && MatchesArity(candidate, arity))
            {
                type = candidate;
                return true;
            }
        }

        if (Compilation.TryGetDeclaredTypeDeclaration(name, arity, out var sourceTypeDeclaration) &&
            sourceTypeDeclaration.SyntaxTree is { } tree &&
            Compilation.TryGetSemanticModelForDeclarationBinding(tree, out var sourceTypeModel))
        {
            var sourceType = sourceTypeModel.TryDeclareAvailableSourceTypeSymbol(sourceTypeDeclaration, out var declaredSourceType)
                ? declaredSourceType
                : sourceTypeModel.GetDeclaredTypeSymbolForDeclaration(sourceTypeDeclaration);
            if (MatchesArity(sourceType, arity))
            {
                type = sourceType;
                return true;
            }
        }

        if (TryLookupImportedMetadataTypeFromSyntax(SyntaxTree.GetRoot(), name, arity, out type))
            return true;

        if (!Compilation.SourceDeclarationsDeclared)
            return false;

        foreach (var member in Compilation.GlobalNamespace.GetMembers(name))
        {
            if (member is NamedTypeSymbol candidate && MatchesArity(candidate, arity))
            {
                type = candidate;
                return true;
            }
        }

        type = Compilation.SymbolLookup.GetTypeBySimpleName(name, arity);
        return type is not null;
    }

    private bool TryLookupImportedMetadataTypeFromSyntax(
        SyntaxNode context,
        string name,
        int arity,
        out NamedTypeSymbol? type)
    {
        var metadataTypeName = GetMetadataTypeName(name, arity);
        foreach (var importDirective in EnumerateImportDirectives(context))
        {
            var importName = importDirective.Name.ToValueString();
            if (string.IsNullOrWhiteSpace(importName))
                continue;

            if (importName.EndsWith(".*", StringComparison.Ordinal))
            {
                var namespaceName = importName[..^2];
                if (string.IsNullOrEmpty(namespaceName))
                    continue;

                type = Compilation.SymbolLookup.GetTypeByMetadataNameMetadataOnly(namespaceName + "." + metadataTypeName);
                if (type is not null)
                    return true;

                continue;
            }

            var simpleImportedName = TypeNameSyntaxFacts.Terminal(importDirective.Name)?.Identifier.ValueText;
            if (!string.Equals(simpleImportedName, name, StringComparison.Ordinal))
                continue;

            var importedTypeName = TypeNameSyntaxFacts.ImportMetadataName(importDirective.Name, arity);
            type = Compilation.SymbolLookup.GetTypeByMetadataNameMetadataOnly(importedTypeName);
            if (type is not null)
                return true;
        }

        type = null;
        return false;
    }

    private bool TryLookupAvailableTypeFromBinder(SimpleNameSyntax typeName, out TypeSymbol? type)
    {
        var arity = typeName is GenericNameSyntax genericName
            ? genericName.TypeArgumentList.Arguments.Count
            : 0;

        using var sourceNamespaceLookupSuppression = Compilation.SuppressSourceNamespaceLookupDeclarationCompletion();

        var binder = GetBinderForIncrementalSemanticQuery(typeName);
        var name = typeName.Identifier.ValueText;
        type = binder.LookupType(name);
        if (IsMatchingAvailableType(type, arity))
            return true;

        var metadataName = GetMetadataTypeName(name, arity);
        type = LookupImportedType(binder, name, arity, metadataName);
        if (type is not null)
            return true;

        type = Compilation.SymbolLookup.GetTypeByMetadataNameMetadataOnly(metadataName);
        return type is not null;
    }

    private TypeSymbol? LookupImportedType(Binder firstBinder, string name, int arity, string metadataName)
    {
        for (var binder = firstBinder; binder is not null; binder = binder.ParentBinder)
        {
            if (binder is ImportBinder importBinder)
            {
                foreach (var scope in importBinder.GetImportedNamespacesOrTypeScopes())
                {
                    var type = scope.LookupType(name);
                    if (IsMatchingAvailableType(type, arity))
                        return type;

                    if (scope is NamespaceSymbol namespaceSymbol &&
                        TryGetNamespaceMetadataName(namespaceSymbol, out var namespaceMetadataName) &&
                        Compilation.SymbolLookup.GetTypeByMetadataNameMetadataOnly(namespaceMetadataName + "." + metadataName) is { } metadataType)
                    {
                        return metadataType;
                    }
                }

                foreach (var importedType in importBinder.GetImportedTypes())
                {
                    if (string.Equals(importedType.Name, name, StringComparison.Ordinal) &&
                        IsMatchingAvailableType(importedType, arity))
                    {
                        return importedType;
                    }
                }
            }

            if (binder is NamespaceBinder namespaceBinder)
            {
                var type = namespaceBinder.NamespaceSymbol.LookupType(name);
                if (IsMatchingAvailableType(type, arity))
                    return type;
            }
        }

        return null;
    }

    private static string GetMetadataTypeName(string name, int arity)
        => arity > 0 ? name + "`" + arity : name;

    private static bool TryGetNamespaceMetadataName(NamespaceSymbol namespaceSymbol, out string metadataName)
    {
        metadataName = namespaceSymbol.ToMetadataName() ?? string.Empty;
        return !string.IsNullOrEmpty(metadataName);
    }

    private static bool IsMatchingAvailableType(TypeSymbol? type, int arity)
        => type is not null &&
           type.TypeKind != TypeKind.Error &&
           (type is not NamedTypeSymbol namedType ||
            MatchesArity(namedType, arity));

    private static bool MatchesArity(NamedTypeSymbol type, int arity)
        => type.Arity == arity || (!type.TypeParameters.IsDefault && type.TypeParameters.Length == arity);

    private static IEnumerable<ImportDirectiveSyntax> EnumerateImportDirectives(SyntaxNode node)
    {
        foreach (var ancestor in node.AncestorsAndSelf())
        {
            switch (ancestor)
            {
                case CompilationUnitSyntax compilationUnit:
                    foreach (var import in compilationUnit.Imports)
                        yield return import;
                    break;
                case BaseNamespaceDeclarationSyntax namespaceDeclaration:
                    foreach (var import in namespaceDeclaration.Imports)
                        yield return import;
                    break;
            }
        }
    }
}
