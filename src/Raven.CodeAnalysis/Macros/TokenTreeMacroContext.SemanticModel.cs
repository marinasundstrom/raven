using System;
using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

public partial class TokenTreeMacroContext
{
    public TokenTreeMacroContext(
        Compilation compilation,
        SemanticModel semanticModel,
        FreestandingMacroExpressionSyntax syntax,
        CancellationToken cancellationToken = default)
        : this(
            compilation,
            semanticModel,
            FreestandingMacroInvocation.Create(syntax),
            tokenStreamProvider: null,
            keywords: ImmutableArray<MacroKeyword>.Empty,
            cancellationToken)
    {
    }

    public TokenTreeMacroContext(
        Compilation compilation,
        SemanticModel semanticModel,
        FreestandingMacroMemberDeclarationSyntax syntax,
        CancellationToken cancellationToken = default)
        : this(
            compilation,
            semanticModel,
            FreestandingMacroInvocation.Create(syntax),
            tokenStreamProvider: null,
            keywords: ImmutableArray<MacroKeyword>.Empty,
            cancellationToken)
    {
    }

    public TokenTreeMacroContext(
        Compilation compilation,
        SemanticModel semanticModel,
        FreestandingMacroDeclarationSyntax syntax,
        CancellationToken cancellationToken = default)
        : this(
            compilation,
            semanticModel,
            FreestandingMacroInvocation.Create(syntax),
            tokenStreamProvider: null,
            keywords: ImmutableArray<MacroKeyword>.Empty,
            cancellationToken)
    {
    }

    internal TokenTreeMacroContext(
        Compilation compilation,
        SemanticModel semanticModel,
        FreestandingMacroExpressionSyntax syntax,
        IMacroDefinition macro,
        CancellationToken cancellationToken = default)
        : this(compilation, semanticModel, FreestandingMacroInvocation.Create(syntax), macro, cancellationToken)
    {
    }

    internal TokenTreeMacroContext(
        Compilation compilation,
        SemanticModel semanticModel,
        FreestandingMacroInvocation invocation,
        IMacroDefinition macro,
        CancellationToken cancellationToken = default)
        : this(
            compilation,
            semanticModel,
            invocation,
            macro as IMacroTokenStreamProvider,
            macro is IMacroKeywordProvider keywordProvider
                ? keywordProvider.Keywords
                : ImmutableArray<MacroKeyword>.Empty,
            cancellationToken)
    {
        ArgumentNullException.ThrowIfNull(macro);
    }

    private TokenTreeMacroContext(
        Compilation compilation,
        SemanticModel semanticModel,
        FreestandingMacroInvocation invocation,
        IMacroTokenStreamProvider? tokenStreamProvider,
        ImmutableArray<MacroKeyword> keywords,
        CancellationToken cancellationToken)
        : this(SemanticModelMacroServices.Create(compilation, semanticModel, invocation), invocation, tokenStreamProvider, keywords, cancellationToken)
    {
    }

    public Compilation Compilation => HostServices.Compilation;

    public SemanticModel SemanticModel => HostServices.SemanticModel;

    private SemanticModelMacroServices HostServices => _services as SemanticModelMacroServices
        ?? throw new InvalidOperationException("This internal context has no semantic-model host adapter.");
}
