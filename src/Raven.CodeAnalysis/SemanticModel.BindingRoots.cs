using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    // A transferred span can now identify a different method's statement.
    // Reuse only nodes on the current query's path to the root.
    private static SyntaxNode? FindBindingAncestor(SyntaxNode node, TextSpan span, SyntaxKind kind)
    {
        if (!span.Contains(node.Span))
            return null;

        for (var current = node; current is not null; current = current.Parent)
        {
            if (current.Kind == kind && current.Span == span)
                return current;
        }

        return null;
    }

    private SyntaxNode? GetInterestBindingRoot(SyntaxNode node, bool includeExtendedExecutableRoots)
    {
        if (!includeExtendedExecutableRoots &&
            Compilation.TryGetInterestBindingRootDescriptor(node, out var cached) &&
            FindBindingAncestor(node, cached.Span, cached.Kind) is { } cachedRoot)
            return cachedRoot;

        SyntaxNode? statement = null;
        SyntaxNode? control = null;
        for (var current = node; current is not null; current = current.Parent)
        {
            if (current is BlockStatementSyntax &&
                current.Parent is BaseMethodDeclarationSyntax or FunctionStatementSyntax or MacroDeclarationSyntax or AccessorDeclarationSyntax &&
                includeExtendedExecutableRoots)
                return current;

            if (control is null && current is IfStatementSyntax or IfPatternStatementSyntax or WhileStatementSyntax or WhilePatternStatementSyntax or ForStatementSyntax)
                control = current;

            if (statement is null && current is StatementSyntax or ArrowExpressionClauseSyntax)
            {
                statement = current;
                if (!includeExtendedExecutableRoots)
                    break;
            }
        }

        // Extended queries must never replace a statement-only entry with its enclosing block.
        if (includeExtendedExecutableRoots)
            return control ?? statement;

        if (statement is not null)
            Compilation.StoreInterestBindingRootDescriptor(node,
                new Compilation.InterestBindingRootDescriptor(statement.Span, statement.Kind));
        return statement;
    }

    private bool TryGetExecutableOwner(SyntaxNode node, out SyntaxNode owner)
    {
        if (Compilation.TryGetExecutableOwnerDescriptor(node, out var cached) &&
            FindBindingAncestor(node, cached.Span, cached.Kind) is { } cachedOwner)
        {
            owner = cachedOwner;
            return !ReferenceEquals(owner, node);
        }

        owner = node;
        for (var current = node; current is not null; current = current.Parent)
        {
            if (current is FunctionExpressionSyntax or FunctionStatementSyntax or MacroDeclarationSyntax or
                BaseMethodDeclarationSyntax or BaseConstructorDeclarationSyntax or ParameterlessConstructorDeclarationSyntax or
                AccessorDeclarationSyntax or PropertyDeclarationSyntax or EventDeclarationSyntax or GlobalStatementSyntax or CompilationUnitSyntax)
            {
                owner = current;
                break;
            }
        }

        Compilation.StoreExecutableOwnerDescriptor(node, new Compilation.ExecutableOwnerDescriptor(owner.Span, owner.Kind));
        return !ReferenceEquals(owner, node);
    }

    private static bool IsMemberInitializerExpression(SyntaxNode node)
        => node is ExpressionSyntax
        {
            Parent: EqualsValueClauseSyntax
            {
                Parent: PropertyDeclarationSyntax or VariableDeclaratorSyntax
                { Parent: VariableDeclarationSyntax { Parent: FieldDeclarationSyntax or ConstDeclarationSyntax } }
            }
        };

    private bool TryGetContextualBindingRoot(SyntaxNode node, out SyntaxNode root)
    {
        if (Compilation.TryGetContextualBindingRootDescriptor(node, out var cached) &&
            FindBindingAncestor(node, cached.Span, cached.Kind) is { } cachedRoot && !ReferenceEquals(cachedRoot, node))
        {
            root = cachedRoot;
            return true;
        }

        if (node is CompilationUnitSyntax)
        {
            root = node;
            return false;
        }

        // Preserve the established priority across kinds and the nearest match within each kind.
        SyntaxNode? ifPattern = null, ifExpression = null, loop = null, loopPattern = null;
        SyntaxNode? block = null, arrow = null, global = null, initializer = null, unit = null;
        for (var current = node; current is not null; current = current.Parent)
        {
            switch (current)
            {
                case IfStatementSyntax:
                    root = current;
                    return true;
                case IfPatternStatementSyntax:
                    ifPattern ??= current;
                    break;
                case IfPatternExpressionSyntax when node is not IfPatternExpressionSyntax:
                    ifExpression ??= current;
                    break;
                case WhileStatementSyntax:
                    loop ??= current;
                    break;
                case WhilePatternStatementSyntax:
                    loopPattern ??= current;
                    break;
                case BlockStatementSyntax:
                    block ??= current;
                    break;
                case ArrowExpressionClauseSyntax:
                    arrow ??= current;
                    break;
                case GlobalStatementSyntax:
                    global ??= current;
                    break;
                case ExpressionSyntax when initializer is null && IsMemberInitializerExpression(current):
                    initializer = current;
                    break;
                case CompilationUnitSyntax:
                    unit = current;
                    break;
            }
        }

        if ((ifPattern ?? ifExpression ?? loop ?? loopPattern) is { } control)
        {
            root = control;
            return true;
        }

        root = block ?? arrow ?? global ?? initializer ?? unit ?? node;
        Compilation.StoreContextualBindingRootDescriptor(node, new Compilation.ContextualBindingRootDescriptor(root.Span, root.Kind));
        return !ReferenceEquals(root, node);
    }

    private bool TryGetBinderParentAnchor(SyntaxNode node, [NotNullWhen(true)] out SyntaxNode? anchor)
    {
        if (node.Parent is null)
        {
            anchor = null;
            return false;
        }

        if (Compilation.TryGetBinderParentAnchorDescriptor(node, out var cachedDescriptor) &&
            FindBindingAncestor(node.Parent, cachedDescriptor.Span, cachedDescriptor.Kind) is { } cachedAnchor)
        {
            anchor = cachedAnchor;
            return true;
        }

        if (TryComputeBinderParentAnchor(node, out anchor))
        {
            Compilation.StoreBinderParentAnchorDescriptor(
                node,
                new Compilation.BinderParentAnchorDescriptor(anchor.Span, anchor.Kind));
            return true;
        }

        anchor = null;
        return false;
    }

    private static bool TryComputeBinderParentAnchor(SyntaxNode node, [NotNullWhen(true)] out SyntaxNode? anchor)
    {
        for (var current = node.Parent; current is not null; current = current.Parent)
        {
            if (CreatesDistinctBinder(current) || CanUseStructuralBinderCache(current))
            {
                anchor = current;
                return true;
            }
        }

        anchor = null;
        return false;
    }

    private static bool CanUseStructuralBinderCache(SyntaxNode node)
    {
        return node is
            CompilationUnitSyntax or
            BaseNamespaceDeclarationSyntax or
            TypeDeclarationSyntax or
            InterfaceDeclarationSyntax or
            ExtensionDeclarationSyntax or
            UnionDeclarationSyntax or
            EnumDeclarationSyntax or
            DelegateDeclarationSyntax or
            MethodDeclarationSyntax or
            ConstructorDeclarationSyntax or
            OperatorDeclarationSyntax or
            ConversionOperatorDeclarationSyntax or
            FunctionStatementSyntax or
            MacroDeclarationSyntax or
            AccessorDeclarationSyntax or
            PropertyDeclarationSyntax or
            EventDeclarationSyntax or
            IndexerDeclarationSyntax;
    }

    private static bool CreatesDistinctBinder(SyntaxNode node)
    {
        return node is
            EqualsValueClauseSyntax { Parent: ParameterSyntax } or
            ConstructorInitializerSyntax or
            AttributeListSyntax or
            AttributeSyntax or
            BlockSyntax or
            BlockStatementSyntax or
            ArrowExpressionClauseSyntax or
            IfExpressionSyntax or
            IfPatternExpressionSyntax or
            IfStatementSyntax or
            IfPatternStatementSyntax or
            ElseExpressionClauseSyntax or
            WhileStatementSyntax or
            WhilePatternStatementSyntax or
            ForStatementSyntax or
            FunctionStatementSyntax or
            MacroDeclarationSyntax;
    }

    internal Compilation.ContextualBindingRootDescriptor GetContextualBindingRootDescriptorForTesting(SyntaxNode node)
    {
        if (!TryGetContextualBindingRoot(node, out var root))
            return new Compilation.ContextualBindingRootDescriptor(node.Span, node.Kind);

        return new Compilation.ContextualBindingRootDescriptor(root.Span, root.Kind);
    }

    internal Compilation.InterestBindingRootDescriptor? GetInterestBindingRootDescriptorForTesting(
        SyntaxNode node,
        bool includeExtendedExecutableRoots)
    {
        var root = GetInterestBindingRoot(node, includeExtendedExecutableRoots);
        return root is null
            ? null
            : new Compilation.InterestBindingRootDescriptor(root.Span, root.Kind);
    }

    internal Compilation.ExecutableOwnerDescriptor GetExecutableOwnerDescriptorForTesting(SyntaxNode node)
    {
        if (!TryGetExecutableOwner(node, out var owner))
            return new Compilation.ExecutableOwnerDescriptor(node.Span, node.Kind);

        return new Compilation.ExecutableOwnerDescriptor(owner.Span, owner.Kind);
    }

    internal Compilation.BinderParentAnchorDescriptor? GetBinderParentAnchorDescriptorForTesting(SyntaxNode node)
    {
        return TryGetBinderParentAnchor(node, out var anchor)
            ? new Compilation.BinderParentAnchorDescriptor(anchor.Span, anchor.Kind)
            : null;
    }
}
