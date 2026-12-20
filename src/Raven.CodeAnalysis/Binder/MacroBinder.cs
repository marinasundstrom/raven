using System;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class MacroBinder(Binder parent, MacroDeclarationSyntax syntax) : Binder(parent)
{
    private readonly MacroDeclarationSyntax _syntax = syntax;
    private MacroDeclarationSymbol? _symbol;

    public override Symbol? BindDeclaredSymbol(SyntaxNode node)
        => node == _syntax
            ? GetMacroSymbol()
            : base.BindDeclaredSymbol(node);

    public override Compilation Compilation
        => ParentBinder?.Compilation
            ?? (_symbol?.ContainingAssembly as SourceAssemblySymbol)?.Compilation
            ?? base.Compilation;

    public override SemanticModel SemanticModel
        => ParentBinder?.SemanticModel
            ?? Compilation.GetSemanticModel(_syntax.SyntaxTree!);

    public MacroDeclarationSymbol GetMacroSymbol()
    {
        if (_symbol is not null)
            return _symbol;

        var compilation = Compilation;
        compilation.EnsureSourceDeclarationsDeclared();
        return compilation.TryGetMacroSymbol(_syntax, out _symbol)
            ? _symbol
            : throw new InvalidOperationException("Unable to resolve macro declaration.");
    }
}
