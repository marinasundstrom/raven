using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly record struct MacroFragmentVisibleSymbol(string Name, Symbol Symbol);

internal sealed class MacroFragmentBinder : BlockBinder
{
    private readonly ImmutableArray<MacroFragmentVisibleSymbol> _fragmentSymbols;
    private readonly Dictionary<(int Start, int Length), ImmutableArray<MacroFragmentVisibleSymbol>> _nestedMacroVisibleSymbols = new();
    private readonly List<MacroFragmentInferredTypeAnnotation> _inferredTypeAnnotations = new();

    public MacroFragmentBinder(
        Binder parent,
        ImmutableArray<MacroFragmentLocal> fragmentLocals,
        ImmutableArray<MacroFragmentVisibleSymbol> visibleSymbols,
        SyntaxTree syntaxTree)
        : base(
            parent.ContainingSymbol ?? parent.Compilation.GlobalNamespace,
            parent)
    {
        if (fragmentLocals.IsEmpty)
        {
            _fragmentSymbols = visibleSymbols;
            return;
        }

        var owner = ContainingSymbol;
        var containingNamespace = owner as NamespaceSymbol ?? owner.ContainingNamespace;
        var builder = ImmutableArray.CreateBuilder<MacroFragmentVisibleSymbol>(fragmentLocals.Length + visibleSymbols.Length);
        foreach (var local in fragmentLocals)
        {
            var locations = local.DeclarationSpan is { } declarationSpan
                ? new[] { Location.Create(syntaxTree, declarationSpan) }
                : [];
            Symbol symbol = local.IsParameter
                ? new SourceParameterSymbol(
                    local.Name,
                    local.Type,
                    owner,
                    owner.ContainingType,
                    containingNamespace,
                    locations,
                    declaringSyntaxReferences: [])
                : new SourceLocalSymbol(
                    local.Name,
                    local.Type,
                    isMutable: false,
                    owner,
                    owner.ContainingType,
                    containingNamespace,
                    locations,
                    declaringSyntaxReferences: []);
            builder.Add(new MacroFragmentVisibleSymbol(local.Name, symbol));
        }

        builder.AddRange(visibleSymbols);
        _fragmentSymbols = builder.MoveToImmutable();
    }

    public override Symbol? LookupSymbol(string name)
        => LookupSymbols(name).FirstOrDefault();

    public override IEnumerable<Symbol> LookupSymbols(string name)
    {
        var seen = new HashSet<string>(StringComparer.Ordinal);
        foreach (var visibleSymbol in _fragmentSymbols)
        {
            if (string.Equals(visibleSymbol.Name, name, StringComparison.Ordinal) &&
                seen.Add(visibleSymbol.Symbol.GetLookupIdentityKey()))
            {
                yield return visibleSymbol.Symbol;
            }
        }

        foreach (var symbol in base.LookupSymbols(name))
        {
            if (seen.Add(symbol.GetLookupIdentityKey()))
                yield return symbol;
        }
    }

    public override IEnumerable<Symbol> LookupAvailableSymbols()
    {
        var seen = new HashSet<string>(StringComparer.Ordinal);
        foreach (var visibleSymbol in _fragmentSymbols)
        {
            if (seen.Add(visibleSymbol.Symbol.GetLookupIdentityKey()))
                yield return visibleSymbol.Symbol;
        }

        foreach (var symbol in base.LookupAvailableSymbols())
        {
            if (seen.Add(symbol.GetLookupIdentityKey()))
                yield return symbol;
        }
    }

    internal void BindFragment(SyntaxNode fragment, TypeSymbol? targetType)
    {
        switch (fragment)
        {
            case ExpressionSyntax expression when targetType is not null:
                BindExpressionWithTargetTypeForSemanticQuery(expression, targetType);
                break;
            case ExpressionSyntax expression:
                BindExpression(expression);
                break;
            case StatementSyntax statement:
                BindStatement(statement);
                break;
        }
    }

    public override BoundBlockStatement BindBlockStatement(BlockStatementSyntax block)
    {
        if (TryGetCachedBoundNode(block) is BoundBlockStatement cached)
        {
            // Cached block binding belongs to an earlier fragment binder. Replay
            // the statements so this binder reconstructs the position-sensitive
            // local scope needed by nested macro tooling.
            foreach (var statement in block.Statements)
                BindStatement(statement);

            return cached;
        }

        return base.BindBlockStatement(block);
    }

    public override BoundStatement BindStatement(StatementSyntax statement)
    {
        foreach (var nestedMacro in statement.DescendantNodesAndSelf().OfType<FreestandingMacroExpressionSyntax>())
            CaptureNestedMacroVisibleSymbols(nestedMacro);

        return base.BindStatement(statement);
    }

    protected override void OnFreestandingMacroExpressionBinding(FreestandingMacroExpressionSyntax syntax)
        => CaptureNestedMacroVisibleSymbols(syntax);

    protected override FreestandingMacroExpansionResult? GetFreestandingMacroExpansion(
        FreestandingMacroExpressionSyntax syntax)
        => RequiredSemanticModel.GetFreestandingMacroExpansionForFragmentTooling(syntax);

    private void CaptureNestedMacroVisibleSymbols(FreestandingMacroExpressionSyntax syntax)
    {
        var builder = ImmutableArray.CreateBuilder<MacroFragmentVisibleSymbol>();
        var localSymbols = new HashSet<Symbol>(ReferenceEqualityComparer.Instance);
        foreach (var (name, local) in _locals)
        {
            builder.Add(new MacroFragmentVisibleSymbol(name, local.Symbol));
            localSymbols.Add(local.Symbol);
        }

        foreach (var symbol in LookupAvailableSymbols())
        {
            if (!localSymbols.Contains(symbol))
                builder.Add(new MacroFragmentVisibleSymbol(symbol.Name, symbol));
        }

        _nestedMacroVisibleSymbols[(syntax.Span.Start, syntax.Span.Length)] = builder.ToImmutable();
    }

    internal bool TryGetNestedMacroVisibleSymbols(
        FreestandingMacroExpressionSyntax syntax,
        out ImmutableArray<MacroFragmentVisibleSymbol> visibleSymbols)
        => _nestedMacroVisibleSymbols.TryGetValue((syntax.Span.Start, syntax.Span.Length), out visibleSymbols);

    protected override void OnComprehensionTargetBound(IdentifierNameSyntax syntax, LocalSymbol local)
    {
        if (local.Type.TypeKind != TypeKind.Error)
            _inferredTypeAnnotations.Add(new MacroFragmentInferredTypeAnnotation(syntax.Identifier.Span, local.Type));
    }

    protected override void OnLocalDeclared(LocalSymbol local, SyntaxNode declaringSyntax)
    {
        base.OnLocalDeclared(local, declaringSyntax);

        if (local.Type.TypeKind == TypeKind.Error)
            return;

        switch (declaringSyntax)
        {
            case VariableDeclaratorSyntax { TypeAnnotation: null } declarator:
                AddInferredLocal(declarator.Identifier, local.Type);
                break;
            case SingleVariableDesignationSyntax designation when IsInferredPatternDesignation(designation):
                AddInferredLocal(designation.Identifier, local.Type);
                break;
        }
    }

    private void AddInferredLocal(SyntaxToken identifier, TypeSymbol type)
    {
        var span = identifier.Span;
        foreach (var annotation in _inferredTypeAnnotations)
        {
            if (annotation.Span == span)
                return;
        }

        _inferredTypeAnnotations.Add(new MacroFragmentInferredTypeAnnotation(span, type));
    }

    private static bool IsInferredPatternDesignation(SingleVariableDesignationSyntax designation)
    {
        if (designation.Identifier.IsMissing ||
            string.IsNullOrEmpty(designation.Identifier.ValueText) ||
            designation.Identifier.Text == "_")
        {
            return false;
        }

        var inPattern = false;
        foreach (var ancestor in designation.Ancestors())
        {
            if (ancestor is TypedVariableDesignationSyntax)
                return false;
            if (ancestor is PatternSyntax)
                inPattern = true;
        }

        return inPattern;
    }

    internal ImmutableArray<MacroFragmentInferredTypeAnnotation> GetInferredTypeAnnotations()
        => _inferredTypeAnnotations.ToImmutableArray();

    internal static ImmutableArray<MacroFragmentVisibleSymbol> CreateVisibleSymbols(IEnumerable<Symbol> symbols)
        => symbols.Select(static symbol => new MacroFragmentVisibleSymbol(symbol.Name, symbol)).ToImmutableArray();
}
