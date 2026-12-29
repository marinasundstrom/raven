using System;
using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected readonly Dictionary<string, (LabelSymbol Symbol, LabeledStatementSyntax Syntax)> _labelsByName = new(StringComparer.Ordinal);
    private SyntaxNode? _scannedBody;

    private static bool IsLabelBoundary(SyntaxNode node)
        => node is FunctionStatementSyntax or FunctionExpressionSyntax or BaseMethodDeclarationSyntax
            or AccessorDeclarationSyntax or BaseTypeDeclarationSyntax;

    private BlockDeclarationBinder LabelOwner()
    {
        var owner = this;
        for (var current = ParentBinder; current is not null; current = current.ParentBinder)
        {
            if (current is not BlockDeclarationBinder block)
                continue;
            if (!ReferenceEquals(block._containingSymbol, _containingSymbol))
                break;
            owner = block;
        }
        return owner;
    }

    private BlockDeclarationBinder EnsureLabelsDeclared(SyntaxNode node)
    {
        var owner = LabelOwner();
        if (owner._scannedBody is { } scanned && ReferenceEquals(scanned.SyntaxTree, node.SyntaxTree) && scanned.Span.Contains(node.Span))
            return owner;

        var body = GetLabelBody(node);
        var stack = new Stack<SyntaxNode>();
        stack.Push(body);
        while (NextLabel(stack) is { } labeled)
            owner.DeclareLabel(labeled);

        owner._scannedBody = body;
        return owner;
    }

    internal static SyntaxNode GetLabelBody(SyntaxNode node)
    {
        var body = node;
        for (var current = node.Parent; current is not null && !IsLabelBoundary(current); current = current.Parent)
        {
            if (current is BlockStatementSyntax or BlockSyntax or CompilationUnitSyntax)
                body = current;
        }

        return body;
    }

    internal static LabeledStatementSyntax? NextLabel(Stack<SyntaxNode> stack)
    {
        while (stack.Count > 0)
        {
            var current = stack.Pop();
            if (IsLabelBoundary(current))
                continue;
            if (current is LabeledStatementSyntax labeled)
            {
                stack.Push(labeled.Statement);
                return labeled;
            }
            PushLabelChildren(stack, current);
        }
        return null;
    }

    private static void PushLabelChildren(Stack<SyntaxNode> stack, SyntaxNode parent)
    {
        // Push in reverse so the first declaration in source order owns the label.
        var children = parent.ChildNodesAndTokens();
        for (var index = children.Count - 1; index >= 0; index--)
        {
            if (children[index].TryGetNode(out var child))
                stack.Push(child);
        }
    }

    protected LabelSymbol DeclareLabelSymbol(LabeledStatementSyntax syntax)
    {
        var owner = EnsureLabelsDeclared(syntax);
        return owner._labelsByName.TryGetValue(syntax.Identifier.ValueText, out var entry)
            ? entry.Symbol
            : owner.CreateLabelSymbol(string.Empty, syntax.Identifier.GetLocation(), syntax);
    }

    private void DeclareLabel(LabeledStatementSyntax syntax)
    {
        var identifier = syntax.Identifier;
        if (identifier.IsMissing)
            return;
        var name = identifier.ValueText;
        if (SyntaxFacts.IsReservedWordKind(identifier.Kind))
        {
            _diagnostics.ReportReservedWordCannotBeLabel(name, identifier.GetLocation());
            return;
        }
        if (_labelsByName.ContainsKey(name))
        {
            _diagnostics.ReportLabelAlreadyDefined(name, identifier.GetLocation());
            return;
        }
        _labelsByName.Add(name, (CreateLabelSymbol(name, identifier.GetLocation(), syntax), syntax));
    }

    private LabelSymbol CreateLabelSymbol(string name, Location location, SyntaxNode syntax)
        => new LabelSymbolImplementation(name, _containingSymbol, _containingSymbol.ContainingType as NamedTypeSymbol,
            _containingSymbol.ContainingNamespace, [location], GetDeclaringSyntaxReferences(syntax));

    private LabelSymbol? LookupLabel(SyntaxToken identifier, SyntaxNode transfer, out LabeledStatementSyntax? target)
    {
        target = null;
        if (identifier.IsMissing || identifier.Kind == SyntaxKind.None)
            return null;
        var name = identifier.ValueText;
        if (SyntaxFacts.IsReservedWordKind(identifier.Kind))
        {
            _diagnostics.ReportReservedWordCannotBeLabel(name, identifier.GetLocation());
            return null;
        }
        var owner = EnsureLabelsDeclared(transfer);
        if (!owner._labelsByName.TryGetValue(name, out var entry))
        {
            _diagnostics.ReportLabelNotFound(name, identifier.GetLocation());
            return null;
        }
        target = entry.Syntax;
        return entry.Symbol;
    }

    protected BoundStatement BindLabeledStatement(LabeledStatementSyntax statement)
    {
        if (_expressionContextDepth > 0)
            _diagnostics.ReportLabelInExpression(statement.Identifier.GetLocation());
        return new BoundLabeledStatement(DeclareLabelSymbol(statement), BindStatement(statement.Statement));
    }
}
