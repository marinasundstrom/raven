using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class BinderFactory(Compilation compilation)
{
    private readonly Compilation _compilation = compilation;

    public Binder? GetBinder(SyntaxNode node, Binder? parentBinder = null)
    {
        if (parentBinder is null)
            return null;

        return node switch
        {
            AttributeListSyntax list => CreateAttributeBinder(list, parentBinder),
            AttributeSyntax { Parent: AttributeListSyntax list } => CreateAttributeBinder(list, parentBinder),
            BaseNamespaceDeclarationSyntax ns => CreateNamespaceBinder(ns, parentBinder),
            ConstructorInitializerSyntax when parentBinder is MethodBinder methodBinder &&
                methodBinder.GetMethodSymbol() is SourceMethodSymbol constructor
                => new ConstructorInitializerBinder(constructor, parentBinder),
            EqualsValueClauseSyntax { Parent: ParameterSyntax } => new ParameterDefaultValueBinder(parentBinder),
            TypeSyntax when parentBinder is FunctionBinder functionBinder &&
                node.Ancestors().Any(static ancestor => ancestor is TypeConstraintSyntax)
                => functionBinder.GetMethodBodyBinder(),
            BlockSyntax or BlockStatementSyntax or ArrowExpressionClauseSyntax => CreateBlockBinder(parentBinder),
            IfExpressionSyntax or IfPatternExpressionSyntax or IfStatementSyntax or IfPatternStatementSyntax or
                ElseExpressionClauseSyntax => new LocalScopeBinder(parentBinder),
            WhileStatementSyntax or WhilePatternStatementSyntax or LoopStatementSyntax or ForStatementSyntax
                => new BlockBinder(parentBinder.ContainingSymbol ?? _compilation.Assembly, parentBinder),
            FunctionStatementSyntax function => new FunctionBinder(parentBinder, function),
            MacroDeclarationSyntax macro => new MacroBinder(parentBinder, macro),
            // SemanticModel owns declaration binders and caches them separately.
            _ => parentBinder
        };
    }

    private Binder CreateAttributeBinder(AttributeListSyntax attributeList, Binder parentBinder)
    {
        var owner = ResolveAttributeOwner(attributeList, parentBinder)
            ?? parentBinder.ContainingSymbol
            ?? _compilation.Assembly;

        return new AttributeBinder(owner, parentBinder);
    }

    private Symbol? ResolveAttributeOwner(AttributeListSyntax attributeList, Binder parentBinder)
    {
        var parentNode = attributeList.Parent;
        if (parentNode is null)
            return null;

        if (AttributeUsageHelper.IsNamespaceContainerAttributeDeclaration(attributeList))
        {
            var namespaceName = string.Join(
                ".",
                parentNode.Ancestors()
                    .OfType<BaseNamespaceDeclarationSyntax>()
                    .Reverse()
                    .Select(static current => current.Name.ToValueString()));
            var namespaceSymbol = string.IsNullOrEmpty(namespaceName)
                ? _compilation.SourceGlobalNamespace
                : _compilation.GetOrCreateNamespaceSymbol(namespaceName)?.AsSourceNamespace();
            if (namespaceSymbol is not null)
                return _compilation.GetOrCreateNamespaceMembersContainer(namespaceSymbol, parentNode);
        }

        if (parentNode is CompilationUnitSyntax)
            return _compilation.Assembly;

        if (parentNode is TypeDeclarationSyntax { ParameterList: not null } typeDeclaration &&
            AttributeOwnerLookup.HasExplicitAttributeTarget(attributeList, "method") &&
            AttributeOwnerLookup.ResolvePrimaryConstructor(typeDeclaration, parentBinder) is { } primaryConstructor)
        {
            return primaryConstructor;
        }

        return parentBinder.BindDeclaredSymbol(parentNode);
    }

    private static Binder CreateBlockBinder(Binder parentBinder)
    {
        if (parentBinder is MacroBinder macroBinder)
            return new MacroBodyBinder(macroBinder.GetMacroSymbol(), parentBinder);

        // Only a block directly under a method introduces a method body scope.
        var method = parentBinder switch
        {
            MethodBinder declaration => declaration.GetMethodSymbol(),
            FunctionBinder function => function.GetMethodSymbol(),
            FunctionExpressionBinder { ContainingSymbol: MethodSymbol lambda } => lambda,
            _ => null
        };
        return method is null ? new LocalScopeBinder(parentBinder) : new MethodBodyBinder(method, parentBinder);
    }

    private Binder CreateNamespaceBinder(BaseNamespaceDeclarationSyntax nsSyntax, Binder parentBinder)
    {
        var parentNamespace = parentBinder.CurrentNamespace;
        var namespaceName = nsSyntax is FileScopedNamespaceDeclarationSyntax
            ? nsSyntax.Name.ToValueString()
            : parentNamespace.QualifyName(nsSyntax.Name.ToValueString());

        var nsSymbol = _compilation.GetOrCreateNamespaceSymbol(namespaceName)
            ?? throw new InvalidOperationException($"Unable to resolve namespace '{namespaceName}'.");

        var nsBinder = new NamespaceBinder(parentBinder, nsSymbol);

        var namespaceImports = new List<NamespaceOrTypeSymbol>();
        var typeImports = new List<TypeSymbol>();
        var aliases = new Dictionary<string, IReadOnlyList<AliasSymbol>>();

        var provisionalImportBinder = new ImportBinder(nsBinder, namespaceImports, typeImports, aliases);
        var resolver = new ImportTargetResolver(_compilation, provisionalImportBinder, aliases, ImportLookupScope.Namespace);
        var inheritedImportKeys = CollectInheritedImportKeys();

        foreach (var importDirective in nsSyntax.Imports)
        {
            var importName = importDirective.Name.ToValueString();
            if (inheritedImportKeys.Contains(importName))
            {
                nsBinder.Diagnostics.ReportImportDirectiveRedundantWithGlobalImport(
                    importName,
                    importDirective.GetLocation());
                continue;
            }

            if (IsWildcard(importDirective.Name, out var nsName))
            {
                var nsImport = resolver.ResolveWildcardImportTarget(nsSymbol, nsName);
                if (nsImport != null)
                    namespaceImports.Add(nsImport);
                else
                    nsBinder.Diagnostics.ReportInvalidImportTarget(nsName.GetLocation());
                continue;
            }

            if (TypeNameSyntaxFacts.IsIncompleteImportName(importDirective.Name))
                continue;

            var namespaceSymbol = resolver.ResolveNamespace(nsSymbol, importName);
            if (namespaceSymbol != null)
            {
                nsBinder.Diagnostics.ReportTypeExpectedWithoutWildcard(importDirective.Name.GetLocation());
                continue;
            }

            TypeSymbol? typeSymbol = TypeNameSyntaxFacts.Terminal(importDirective.Name) is GenericNameSyntax
                ? resolver.ResolveGenericType(nsSymbol, importDirective.Name, open: true)
                : resolver.ResolveType(nsSymbol, importName);

            if (typeSymbol != null)
            {
                typeImports.Add(typeSymbol);
            }
            else if (resolver.TryResolveImportedConstant(nsSymbol, importDirective.Name) is { } constant)
            {
                resolver.AddAliasImport(constant);
            }
            else if (resolver.TryResolveImportedNamespaceMember(nsSymbol, importDirective.Name) is { } namespaceMember)
            {
                resolver.AddAliasImport(namespaceMember);
            }
            else
            {
                nsBinder.Diagnostics.ReportInvalidImportTarget(importDirective.Name.GetLocation());
            }
        }

        foreach (var aliasDirective in nsSyntax.Aliases)
        {
            if (!resolver.TryBindAlias(nsSymbol, aliasDirective))
                nsBinder.Diagnostics.ReportInvalidAliasType(aliasDirective.Target.GetLocation());
        }

        var importBinder = new ImportBinder(nsBinder, namespaceImports, typeImports, aliases);

        foreach (var diagnostic in nsBinder.Diagnostics.AsEnumerable())
            importBinder.Diagnostics.Report(diagnostic);

        return importBinder;

        HashSet<string> CollectInheritedImportKeys()
        {
            var keys = new HashSet<string>(_compilation.GlobalImportKeys, StringComparer.Ordinal);

            if (nsSyntax.SyntaxTree.GetRoot() is CompilationUnitSyntax compilationUnit)
            {
                foreach (var import in compilationUnit.Imports)
                    keys.Add(import.Name.ToValueString());
            }

            foreach (var ancestorNamespace in nsSyntax
                         .Ancestors()
                         .OfType<BaseNamespaceDeclarationSyntax>())
            {
                foreach (var import in ancestorNamespace.Imports)
                    keys.Add(import.Name.ToValueString());
            }

            return keys;
        }

        static bool IsWildcard(NameSyntax nameSyntax, out NameSyntax baseName)
        {
            if (nameSyntax is QualifiedNameSyntax { Right: WildcardNameSyntax, Left: var left })
            {
                baseName = left;
                return true;
            }

            baseName = default!;
            return false;
        }
    }
}
