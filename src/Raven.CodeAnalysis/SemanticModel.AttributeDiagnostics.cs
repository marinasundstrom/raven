using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private AttributeBinder GetAttributeBinder(Binder binder)
        => binder as AttributeBinder ?? new AttributeBinder(binder.ContainingSymbol ?? Compilation.Assembly, binder);

    private BoundExpression? BindAttributeExpression(AttributeSyntax attribute)
    {
        if (TryGetCachedBoundNode(attribute) is BoundExpression cached)
            return cached;

        var binder = GetBinderForIncrementalSemanticQuery(attribute.Parent ?? attribute);
        return GetAttributeBinder(binder).GetOrBindForSemanticQuery(attribute) as BoundExpression;
    }

    private void BindDeclarationAttributeDiagnostics(SyntaxNode declaration, Binder currentBinder,
        bool requireCompleteDeclarations, CancellationToken cancellationToken, ImmutableArray<Diagnostic>.Builder? diagnosticSink)
    {
        foreach (var child in declaration.ChildNodes())
        {
            if (child is TypeParameterListSyntax list)
            {
                foreach (var parameter in list.Parameters)
                    _ = GetDeclaredSymbol(parameter)?.GetAttributes();
            }
        }

        var attributeLists = GetDeclarationAttributeLists(declaration);
        if (attributeLists.Count == 0)
            return;

        var seenAttributes = new Dictionary<AttributeTargets, HashSet<NamedTypeSymbol>>();
        foreach (var attributeList in attributeLists)
        {
            cancellationToken.ThrowIfCancellationRequested();

            var attributeListBinder = SelectDiagnosticBinder(attributeList, currentBinder, requireCompleteDeclarations);
            var owner = ResolveAttributeOwner(declaration, attributeList, currentBinder, attributeListBinder);
            if (owner is SynthesizedNamespaceMembersClassSymbol namespaceMembersContainer)
            {
                _ = namespaceMembersContainer.GetAttributes();
                continue;
            }

            var defaultTarget = AttributeUsageHelper.GetDefaultTargetForOwner(owner);

            foreach (var attribute in attributeList.Attributes)
            {
                cancellationToken.ThrowIfCancellationRequested();

                if (attribute.IsMacroAttribute())
                {
                    _ = GetMacroExpansion(attribute);
                    continue;
                }

                var attributeBinder = SelectDiagnosticBinder(attribute, attributeListBinder, requireCompleteDeclarations) as AttributeBinder
                    ?? new AttributeBinder(owner, attributeListBinder);
                RemoveCachedBoundNode(attribute);
                var boundAttribute = attributeBinder.BindAttribute(attribute);
                var data = AttributeDataFactory.Create(boundAttribute, attribute);

                if (data is not null)
                {
                    AttributeUsageHelper.TryValidateAttribute(
                        Compilation,
                        attributeBinder.Diagnostics,
                        owner,
                        attribute,
                        data,
                        defaultTarget,
                        seenAttributes);
                }
                diagnosticSink?.AddRange(attributeBinder.Diagnostics.AsEnumerable());
            }
        }
    }

    private static SyntaxList<AttributeListSyntax> GetDeclarationAttributeLists(SyntaxNode declaration)
        => declaration switch
        {
            CompilationUnitSyntax compilationUnit => compilationUnit.AttributeLists,
            BaseNamespaceDeclarationSyntax namespaceDeclaration => namespaceDeclaration.AttributeLists,
            BaseTypeDeclarationSyntax typeDeclaration => typeDeclaration.AttributeLists,
            DelegateDeclarationSyntax delegateDeclaration => delegateDeclaration.AttributeLists,
            CaseDeclarationSyntax caseDeclaration => caseDeclaration.AttributeLists,
            EnumMemberDeclarationSyntax enumMember => enumMember.AttributeLists,
            MethodDeclarationSyntax methodDeclaration => methodDeclaration.AttributeLists,
            FunctionStatementSyntax functionStatement => functionStatement.AttributeLists,
            MacroDeclarationSyntax macro => macro.AttributeLists,
            ConstructorDeclarationSyntax constructorDeclaration => constructorDeclaration.AttributeLists,
            ParameterlessConstructorDeclarationSyntax initDeclaration => initDeclaration.AttributeLists,
            InitializerBlockDeclarationSyntax initBlockDeclaration => initBlockDeclaration.AttributeLists,
            FinallyDeclarationSyntax finallyDeclaration => finallyDeclaration.AttributeLists,
            PropertyDeclarationSyntax propertyDeclaration => propertyDeclaration.AttributeLists,
            IndexerDeclarationSyntax indexerDeclaration => indexerDeclaration.AttributeLists,
            EventDeclarationSyntax eventDeclaration => eventDeclaration.AttributeLists,
            AccessorDeclarationSyntax accessorDeclaration => accessorDeclaration.AttributeLists,
            FieldDeclarationSyntax fieldDeclaration => fieldDeclaration.AttributeLists,
            ConstDeclarationSyntax constDeclaration => constDeclaration.AttributeLists,
            TypeParameterSyntax typeParameter => typeParameter.AttributeLists,
            ParameterSyntax parameter => parameter.AttributeLists,
            ArrowTypeClauseSyntax arrowTypeClause => arrowTypeClause.AttributeLists,
            _ => SyntaxList<AttributeListSyntax>.Empty
        };

    private Symbol ResolveAttributeOwner(
        SyntaxNode declaration,
        AttributeListSyntax attributeList,
        Binder currentBinder,
        Binder attributeListBinder)
    {
        if (declaration is TypeParameterSyntax or ParameterSyntax && GetDeclaredSymbol(declaration) is { } typeParameter)
            return typeParameter;

        if (declaration is CompilationUnitSyntax)
        {
            if (HasExplicitAttributeTarget(attributeList, "module"))
                return Compilation.Module;

            return Compilation.Assembly;
        }

        if (HasExplicitAttributeTarget(attributeList, "class"))
        {
            if (AttributeUsageHelper.IsNamespaceContainerAttributeDeclaration(attributeList) &&
                declaration.Parent is CompilationUnitSyntax or BaseNamespaceDeclarationSyntax or GlobalStatementSyntax)
            {
                var namespaceName = string.Join(
                    ".",
                    declaration.Ancestors()
                        .OfType<BaseNamespaceDeclarationSyntax>()
                        .Reverse()
                        .Select(static current => current.Name.ToValueString()));
                var namespaceSymbol = string.IsNullOrEmpty(namespaceName)
                    ? Compilation.SourceGlobalNamespace
                    : Compilation.GetOrCreateNamespaceSymbol(namespaceName)?.AsSourceNamespace();
                if (namespaceSymbol is not null)
                    return Compilation.GetOrCreateNamespaceMembersContainer(namespaceSymbol, declaration);
            }
        }

        if (declaration is TypeDeclarationSyntax { ParameterList: not null } typeDeclaration &&
            HasExplicitAttributeTarget(attributeList, "method") &&
            ResolvePrimaryConstructor(typeDeclaration, currentBinder) is { } primaryConstructor)
        {
            return primaryConstructor;
        }

        if (declaration is BaseTypeDeclarationSyntax or InterfaceDeclarationSyntax or ExtensionDeclarationSyntax or
            UnionDeclarationSyntax or EnumDeclarationSyntax or DelegateDeclarationSyntax)
        {
            return GetDeclaredTypeSymbol(declaration);
        }

        if (declaration is CaseDeclarationSyntax caseDeclaration)
            return GetUnionCaseSymbol(caseDeclaration);

        // Resolve member ownership through attached-macro replacement, just
        // as member body traversal does, while retaining authored attributes.
        if (TryGetMacroReplacementSyntax(declaration, out var replacementDeclaration))
            declaration = replacementDeclaration;

        if (declaration is PropertyDeclarationSyntax &&
            HasExplicitAttributeTarget(attributeList, "field") &&
            currentBinder.BindDeclaredSymbol(declaration) is SourcePropertySymbol { BackingField: { } backingField })
        {
            return backingField;
        }

        if (declaration is EventDeclarationSyntax &&
            HasExplicitAttributeTarget(attributeList, "field") &&
            currentBinder.BindDeclaredSymbol(declaration) is SourceEventSymbol { BackingField: { } eventBackingField })
        {
            return eventBackingField;
        }

        if (declaration is FieldDeclarationSyntax fieldDeclaration)
        {
            var declarator = fieldDeclaration.Declaration.Declarators.FirstOrDefault();
            if (declarator is not null &&
                currentBinder.BindDeclaredSymbol(declarator) is { } field)
            {
                return field;
            }
        }

        if (declaration is ConstDeclarationSyntax constDeclaration)
        {
            var declarator = constDeclaration.Declaration.Declarators.FirstOrDefault();
            if (declarator is not null &&
                currentBinder.BindDeclaredSymbol(declarator) is { } constant)
            {
                return constant;
            }
        }

        return currentBinder.BindDeclaredSymbol(declaration)
            ?? attributeListBinder.ContainingSymbol
            ?? currentBinder.ContainingSymbol
            ?? Compilation.Assembly;
    }

    private static MethodSymbol? ResolvePrimaryConstructor(TypeDeclarationSyntax declaration, Binder currentBinder)
    {
        if (currentBinder.BindDeclaredSymbol(declaration) is not NamedTypeSymbol type)
            return null;

        foreach (var member in type.GetMembers())
        {
            if (member is not MethodSymbol { MethodKind: MethodKind.Constructor } constructor)
                continue;

            foreach (var reference in constructor.DeclaringSyntaxReferences)
            {
                if (reference.GetSyntax() == declaration)
                    return constructor;
            }
        }

        return null;
    }

    private static bool HasExplicitAttributeTarget(AttributeListSyntax attributeList, string targetName)
        => string.Equals(
            attributeList.Target?.Identifier.ValueText,
            targetName,
            StringComparison.OrdinalIgnoreCase);

    private Binder SelectDiagnosticBinder(SyntaxNode node, Binder parentBinder, bool requireCompleteDeclarations)
        => requireCompleteDeclarations
            ? GetBinder(node, parentBinder)
            : GetBinderForIncrementalSemanticQuery(node, parentBinder);
}
