using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation : DeclarationPhaseServices, DefaultConstructorServices
{
    private readonly SemanticModelStore<SemanticModel> _semanticModels;

    internal bool SourceDeclarationsComplete => _sourceDeclarationsComplete;

    internal bool SourceDeclarationsDeclared => _sourceDeclarationsDeclared;

    /// <summary>
    /// Gets completion items available at a position in a syntax tree within this compilation.
    /// </summary>
    /// <param name="syntaxTree">The syntax tree to query.</param>
    /// <param name="position">The zero-based position in the syntax tree.</param>
    /// <returns>A sequence of completion items.</returns>
    public IEnumerable<CompletionItem> GetCompletions(SyntaxTree syntaxTree, int position)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);
        return GetSemanticModel(syntaxTree).GetCompletions(position);
    }

    /// <summary>
    /// Gets macro signature help at a position in a syntax tree within this compilation.
    /// </summary>
    public MacroSignatureHelp? GetMacroSignatureHelp(SyntaxTree syntaxTree, int position)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);
        return GetSemanticModel(syntaxTree).GetMacroSignatureHelp(position);
    }

    /// <summary>
    /// Gets ordinary Raven fragment regions reported for a token-tree macro invocation.
    /// </summary>
    public ImmutableArray<MacroFragmentRegion> GetMacroFragmentRegions(
        FreestandingMacroExpressionSyntax expression,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(expression);
        var syntaxTree = expression.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(expression));
        return GetSemanticModel(syntaxTree).GetMacroFragmentRegions(expression, cancellationToken);
    }

    public ImmutableArray<MacroFragmentRegion> GetMacroFragmentRegions(
        FreestandingMacroDeclarationSyntax declaration,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(declaration);
        var syntaxTree = declaration.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(declaration));
        return GetSemanticModel(syntaxTree).GetMacroFragmentRegions(declaration, cancellationToken);
    }

    public ImmutableArray<MacroFragmentRegion> GetMacroFragmentRegions(
        FreestandingMacroMemberDeclarationSyntax member,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(member);
        var syntaxTree = member.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(member));
        return GetSemanticModel(syntaxTree).GetMacroFragmentRegions(member, cancellationToken);
    }

    /// <summary>
    /// Gets ordinary Raven semantic information at an authored position inside a
    /// fragment reported by a token-tree macro.
    /// </summary>
    public MacroFragmentSemanticInfo? GetMacroFragmentSemanticInfo(
        FreestandingMacroExpressionSyntax expression,
        int position,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(expression);
        var syntaxTree = expression.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(expression));
        return GetSemanticModel(syntaxTree).GetMacroFragmentSemanticInfo(expression, position, cancellationToken);
    }

    public MacroFragmentSemanticInfo? GetMacroFragmentSemanticInfo(
        FreestandingMacroDeclarationSyntax declaration,
        int position,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(declaration);
        var syntaxTree = declaration.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(declaration));
        return GetSemanticModel(syntaxTree).GetMacroFragmentSemanticInfo(declaration, position, cancellationToken);
    }

    public MacroFragmentSemanticInfo? GetMacroFragmentSemanticInfo(
        FreestandingMacroMemberDeclarationSyntax member,
        int position,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(member);
        var syntaxTree = member.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(member));
        return GetSemanticModel(syntaxTree).GetMacroFragmentSemanticInfo(member, position, cancellationToken);
    }

    /// <summary>
    /// Gets the token stream and optional classifications for a token-tree macro invocation.
    /// </summary>
    public ImmutableArray<MacroTokenInfo> GetMacroTokens(
        FreestandingMacroExpressionSyntax expression,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(expression);
        var syntaxTree = expression.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(expression));
        return GetSemanticModel(syntaxTree).GetMacroTokens(expression, cancellationToken);
    }

    public ImmutableArray<MacroTokenInfo> GetMacroTokens(
        FreestandingMacroDeclarationSyntax declaration,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(declaration);
        var syntaxTree = declaration.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(declaration));
        return GetSemanticModel(syntaxTree).GetMacroTokens(declaration, cancellationToken);
    }

    public ImmutableArray<MacroTokenInfo> GetMacroTokens(
        FreestandingMacroMemberDeclarationSyntax member,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(member);
        var syntaxTree = member.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(member));
        return GetSemanticModel(syntaxTree).GetMacroTokens(member, cancellationToken);
    }

    /// <summary>
    /// Gets the compiler-owned token-and-fragment snapshot for a token-tree macro invocation.
    /// </summary>
    public MacroInputSnapshot GetMacroInputSnapshot(
        FreestandingMacroExpressionSyntax expression,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(expression);
        var syntaxTree = expression.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(expression));
        return GetSemanticModel(syntaxTree).GetMacroInputSnapshot(expression, cancellationToken);
    }

    public MacroInputSnapshot GetMacroInputSnapshot(
        FreestandingMacroDeclarationSyntax declaration,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(declaration);
        var syntaxTree = declaration.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(declaration));
        return GetSemanticModel(syntaxTree).GetMacroInputSnapshot(declaration, cancellationToken);
    }

    public MacroInputSnapshot GetMacroInputSnapshot(
        FreestandingMacroMemberDeclarationSyntax member,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(member);
        var syntaxTree = member.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(member));
        return GetSemanticModel(syntaxTree).GetMacroInputSnapshot(member, cancellationToken);
    }

    /// <summary>
    /// Gets a position-preserving embedded-language projection for a token-tree macro invocation.
    /// </summary>
    public MacroEmbeddedLanguageProjection? GetMacroEmbeddedLanguageProjection(
        FreestandingMacroExpressionSyntax expression,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(expression);
        var syntaxTree = expression.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(expression));
        return GetSemanticModel(syntaxTree).GetMacroEmbeddedLanguageProjection(expression, cancellationToken);
    }

    public MacroEmbeddedLanguageProjection? GetMacroEmbeddedLanguageProjection(
        FreestandingMacroMemberDeclarationSyntax member,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(member);
        var syntaxTree = member.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(member));
        return GetSemanticModel(syntaxTree).GetMacroEmbeddedLanguageProjection(member, cancellationToken);
    }

    public MacroEmbeddedLanguageProjection? GetMacroEmbeddedLanguageProjection(
        FreestandingMacroDeclarationSyntax declaration,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(declaration);
        var syntaxTree = declaration.SyntaxTree
            ?? throw new ArgumentException("Macro invocation is not attached to a syntax tree.", nameof(declaration));
        return GetSemanticModel(syntaxTree).GetMacroEmbeddedLanguageProjection(declaration, cancellationToken);
    }

    /// <summary>
    /// Gets the embedded-language projection that owns a position in a syntax tree.
    /// </summary>
    public MacroEmbeddedLanguageProjection? GetMacroEmbeddedLanguageProjection(
        SyntaxTree syntaxTree,
        int position,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);
        return GetSemanticModel(syntaxTree).GetMacroEmbeddedLanguageProjection(position, cancellationToken);
    }

    /// <summary>
    /// Gets completion items available at a position in a syntax tree within this compilation asynchronously.
    /// </summary>
    /// <param name="syntaxTree">The syntax tree to query.</param>
    /// <param name="position">The zero-based position in the syntax tree.</param>
    /// <param name="cancellationToken">Token used to cancel the operation.</param>
    /// <returns>A materialized set of completion items.</returns>
    public Task<ImmutableArray<CompletionItem>> GetCompletionsAsync(
        SyntaxTree syntaxTree,
        int position,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);
        return GetSemanticModel(syntaxTree).GetCompletionsAsync(position, cancellationToken);
    }

    public SemanticModel GetSemanticModel(SyntaxTree syntaxTree)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);

        return TryGetSemanticModel(syntaxTree, out var model)
            ? model
            : throw new ArgumentException("Syntax tree is not part of compilation", nameof(syntaxTree));
    }

    /// <summary>
    /// Gets the semantic model that owns an authored position, including when
    /// <paramref name="syntaxTree"/> was split into local macro and consumer
    /// projections.
    /// </summary>
    public SemanticModel GetSemanticModel(SyntaxTree syntaxTree, int position)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);
        if ((uint)position > (uint)syntaxTree.Length)
            throw new ArgumentOutOfRangeException(nameof(position));

        // Registered generated trees already have an owner, even when their text
        // is identical to an unrelated source document.
        if (TryGetSemanticModel(syntaxTree, out var model))
            return model;

        var projectedTree = _semanticModels.FindProjection(syntaxTree, position, _macroSyntaxTrees);
        if (projectedTree is null)
            throw new ArgumentException("Syntax tree is not part of compilation", nameof(syntaxTree));

        return GetSemanticModel(projectedTree);
    }

    internal bool TryGetSemanticModel(SyntaxTree syntaxTree, [NotNullWhen(true)] out SemanticModel? semanticModel)
    {
        EnsureSetup();

        if (_macroSyntaxTrees.Contains(syntaxTree))
            return _macroSignatureCompilation!.TryGetSemanticModel(syntaxTree, out semanticModel);

        semanticModel = _semanticModels.GetOrCreate(syntaxTree);
        return semanticModel is not null;
    }

    internal bool TryGetExistingSemanticModel(SyntaxTree syntaxTree, [NotNullWhen(true)] out SemanticModel? semanticModel)
    {
        if (_macroSyntaxTrees.Contains(syntaxTree) &&
            _macroSignatureCompilation is not null)
        {
            return _macroSignatureCompilation.TryGetExistingSemanticModel(syntaxTree, out semanticModel);
        }

        semanticModel = _semanticModels.GetExisting(syntaxTree);
        return semanticModel is not null;
    }

    internal ImmutableArray<string> GetObservedMacroFilePaths()
        => _semanticModels.SourceModels
            .Concat(_semanticModels.GeneratedModels)
            .SelectMany(static model => model.GetObservedMacroFilePaths())
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .Order(StringComparer.OrdinalIgnoreCase)
            .ToImmutableArray();

    internal bool TryGetSemanticModelForDeclarationBinding(SyntaxTree syntaxTree, [NotNullWhen(true)] out SemanticModel? semanticModel)
        => TryGetSemanticModel(syntaxTree, out semanticModel);

    internal SemanticModel CreateTransientSemanticModel(SyntaxTree syntaxTree)
    {
        EnsureSetup();

        if (_macroSyntaxTrees.Contains(syntaxTree))
            return _macroSignatureCompilation!.CreateTransientSemanticModel(syntaxTree);

        EnsureSourceDeclarationsComplete();

        return _semanticModels.CreateTransient(syntaxTree)
            ?? throw new ArgumentException("Syntax tree is not part of compilation", nameof(syntaxTree));
    }

    internal void RegisterGeneratedSyntaxTree(SyntaxTree syntaxTree, SemanticModel semanticModel)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);
        ArgumentNullException.ThrowIfNull(semanticModel);

        _semanticModels.RegisterGenerated(syntaxTree, semanticModel);
    }

    internal IEnumerable<SyntaxNode> GetEffectiveNamespaceMembers(
        SyntaxNode containerNode,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(containerNode);

        var semanticModel = GetSemanticModel(containerNode.SyntaxTree!);
        foreach (var member in containerNode.ChildNodes())
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (member is FreestandingMacroMemberDeclarationSyntax or FreestandingMacroDeclarationSyntax)
            {
                var directExpansion = member switch
                {
                    FreestandingMacroMemberDeclarationSyntax directInvocation =>
                        semanticModel.GetMacroExpansion(directInvocation, cancellationToken),
                    FreestandingMacroDeclarationSyntax declaration =>
                        semanticModel.GetMacroExpansion(declaration, cancellationToken),
                    _ => null
                };
                if (directExpansion?.HasMemberExpansion == true)
                {
                    foreach (var expandedMember in directExpansion.Members)
                        yield return expandedMember;

                    continue;
                }

                if (directExpansion?.Node is MemberDeclarationSyntax directExpandedDeclaration)
                {
                    yield return directExpandedDeclaration;
                    continue;
                }

                yield return member;
                continue;
            }

            if (member is not GlobalStatementSyntax
                {
                    Statement: ExpressionStatementSyntax
                    {
                        Expression: FreestandingMacroExpressionSyntax invocation
                    }
                })
            {
                yield return member;
                continue;
            }

            var expansion = semanticModel.GetMacroExpansion(invocation, cancellationToken);
            if (expansion?.HasMemberExpansion == true)
            {
                foreach (var expandedMember in expansion.Members)
                    yield return expandedMember;

                continue;
            }

            if (expansion?.Node is MemberDeclarationSyntax expandedDeclaration)
            {
                yield return expandedDeclaration;
                continue;
            }

            yield return member;
        }
    }

    internal void EnsureSourceDeclarationsComplete()
        => EnsureDeclarationPhase(this, SourceDeclarationPhase.Complete);

    internal void EnsureSourceDeclarationsDeclared()
        => EnsureDeclarationPhase(this, SourceDeclarationPhase.Signatures);

    internal void EnsureSourceTypeDeclarationsDeclared()
        => EnsureDeclarationPhase(this, SourceDeclarationPhase.Types);

    void DeclarationPhaseServices.EnsureSetup() => EnsureSetup();

    IEnumerable<SourceDeclarationModel> DeclarationPhaseServices.GetDeclarationModels()
    {
        EnsureSemanticModelsCreated();
        // ConcurrentDictionary.Values already returns a stable snapshot.
        return _semanticModels.SourceModels;
    }

    void DeclarationPhaseServices.SelectSourceObjectRoot() => SelectSourceObjectRoot();

    void DeclarationPhaseServices.EnsureDefaultConstructorsDeclared() => EnsureDefaultConstructorsDeclared(this);

    DefaultConstructorModel? DefaultConstructorServices.GetConstructorModel(SyntaxTree tree)
        => _semanticModels.GetSource(tree);

    private void EnsureSemanticModelsCreated()
        => _semanticModels.EnsureCreated(PerformanceInstrumentation.Setup);
}

public partial class SemanticModel : SourceDeclarationModel, DefaultConstructorModel
{
    SourceNamedTypeSymbol DefaultConstructorModel.GetDeclaredTypeSymbolForDeclaration(SyntaxNode node)
        => GetDeclaredTypeSymbolForDeclaration(node);

    void SourceDeclarationModel.EnsureDeclarations() => EnsureDeclarations();

    void SourceDeclarationModel.EnsureSourceCoreNamespaceValuesDeclared() => EnsureSourceCoreNamespaceValuesDeclared();

    void SourceDeclarationModel.EnsureMemberSignaturesDeclared() => EnsureMemberSignaturesDeclared();

    void SourceDeclarationModel.EnsureCompilationUnitDeclarationBindersCreated() => EnsureCompilationUnitDeclarationBindersCreated();

    void SourceDeclarationModel.CompleteSealedHierarchyDeclarations() => CompleteSealedHierarchyDeclarations();
}
