namespace Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static Raven.CodeAnalysis.Syntax.InternalSyntax.SyntaxFactory;

internal sealed class MacroInvocationSyntaxParser : SyntaxParser
{
    public MacroInvocationSyntaxParser(ParseContext parent) : base(parent)
    {
    }

    public SyntaxList ParseMethodClauses()
    {
        if (!CanStartMacroName())
            return SyntaxList.Empty;

        // A bodyless method can be followed by a freestanding member macro.
        // Only commit that ambiguous prefix if the method has a body.
        var start = CreateCheckpoint("method-clauses");
        var couldStartMember = HasLineBreakBeforePeekToken() && IsBangInvocationStart();
        var clauses = new List<GreenNode>();
        while (CanStartMacroName())
        {
            var checkpoint = CreateCheckpoint("method-clause");
            var name = ParseMacroName();
            if (name.IsMissing || HasLineBreakBeforePeekToken() ||
                !ConsumeToken(SyntaxKind.ExclamationToken, out var bang))
            {
                checkpoint.Rewind();
                break;
            }

            if (clauses.Count == 0 && couldStartMember && PeekToken().IsKind(SyntaxKind.OpenBraceToken))
            {
                start.Rewind();
                return SyntaxList.Empty;
            }

            var condition = PeekToken().IsKind(SyntaxKind.OpenBraceToken) || HasLineBreakBeforePeekToken()
                ? new ExpressionSyntax.Missing()
                : new ExpressionSyntaxParser(this, stopOnOpenBrace: true, allowBlockOperand: false).ParseExpression();
            if (condition.IsMissing)
                AddDiagnostic(DiagnosticInfo.Create(CompilerDiagnostics.ExpressionExpected, GetEndOfLastToken()));

            clauses.Add(MacroClause(name, bang, ExpressionHeaderMacroCarrier(condition, null)));
        }

        if (couldStartMember && !PeekToken().IsKind(SyntaxKind.OpenBraceToken))
        {
            start.Rewind();
            return SyntaxList.Empty;
        }

        return List(clauses);
    }

    public bool IsBangInvocationStart(bool allowExpressionHeader = false)
    {
        if (!CanStartMacroName())
            return false;

        var checkpoint = CreateCheckpoint("freestanding-macro-lookahead");
        var name = ParseMacroName();
        var isStart = !name.IsMissing &&
            HasAttachedBang(name) &&
            ConsumeToken(SyntaxKind.ExclamationToken, out _);

        if (!isStart)
        {
            checkpoint.Rewind();
            return false;
        }

        if (PeekToken().IsKind(SyntaxKind.OpenParenToken))
        {
            _ = new ExpressionSyntaxParser(this).ParseArgumentListSyntax(
                allowLegacyNamedArgumentEquals: false);
            checkpoint.Rewind();
            return true;
        }

        if (HasLineBreakBeforePeekToken())
        {
            checkpoint.Rewind();
            return false;
        }

        if (PeekToken().IsKind(SyntaxKind.OpenBraceToken))
        {
            checkpoint.Rewind();
            return true;
        }

        if (!allowExpressionHeader || IsOperatorLeadingHeader(PeekToken()))
        {
            checkpoint.Rewind();
            return false;
        }

        var expressionStart = Position;
        _ = new ExpressionSyntaxParser(this, stopOnOpenBrace: true).ParseExpression();
        isStart = Position > expressionStart;
        checkpoint.Rewind();
        return isStart;
    }

    public bool IsDeclarationInvocationStart()
    {
        if (!CanStartMacroName())
            return false;

        var checkpoint = CreateCheckpoint("declaration-macro-lookahead");
        var name = ParseMacroName();
        var isStart = !name.IsMissing &&
            HasAttachedBang(name) &&
            ConsumeToken(SyntaxKind.ExclamationToken, out _) &&
            !HasLineBreakBeforePeekToken() &&
            CanTokenBeIdentifier(PeekToken());

        if (isStart)
        {
            var header = ParseDeclarationHeader();
            var hasDeclarationHeaderShape = header.TypeParameterList is not null ||
                header.ParameterList is not null ||
                header.Suffix is not null ||
                header.ConstraintClauses.SlotCount > 0 ||
                header.PermitsClause is not null;
            isStart = hasDeclarationHeaderShape ||
                PeekToken().IsKind(SyntaxKind.OpenBraceToken) ||
                PeekToken().IsKind(SyntaxKind.EndOfFileToken) ||
                PeekToken().IsKind(SyntaxKind.CloseBraceToken) ||
                PeekToken().IsKind(SyntaxKind.SemicolonToken) ||
                HasLineBreakBeforePeekToken();
        }

        checkpoint.Rewind();
        return isStart;
    }

    public FreestandingMacroExpressionSyntax ParseExpression()
    {
        var invocation = ParseInvocation(allowExpressionHeader: true);
        return FreestandingMacroExpression(
            invocation.Name,
            invocation.ExclamationToken,
            invocation.Carrier);
    }

    public FreestandingMacroMemberDeclarationSyntax ParseMember(
        SyntaxList attributeLists,
        SyntaxList modifiers)
    {
        var invocation = ParseInvocation(allowExpressionHeader: false);
        TryConsumeTerminator(out var terminatorToken);
        return FreestandingMacroMemberDeclaration(
            attributeLists,
            modifiers,
            invocation.Name,
            invocation.ExclamationToken,
            invocation.Carrier,
            terminatorToken);
    }

    public FreestandingMacroDeclarationSyntax ParseDeclaration(
        SyntaxList attributeLists,
        SyntaxList modifiers)
    {
        var name = ParseMacroName();
        ConsumeTokenOrMissing(SyntaxKind.ExclamationToken, out var exclamationToken);

        var header = ParseDeclarationHeader();
        var tokenTree = PeekToken().IsKind(SyntaxKind.OpenBraceToken)
            ? ParseTokenTree()
            : null;

        TryConsumeTerminator(out var terminatorToken);
        var carrier = DeclarationMacroCarrier(header, tokenTree);
        return FreestandingMacroDeclaration(
            attributeLists,
            modifiers,
            name,
            exclamationToken,
            carrier,
            terminatorToken);
    }

    private MacroDeclarationHeaderSyntax ParseDeclarationHeader()
    {
        SyntaxToken identifier;
        if (CanTokenBeIdentifier(PeekToken()))
        {
            identifier = ReadIdentifierToken();
        }
        else
        {
            identifier = MissingToken(SyntaxKind.IdentifierToken);
            AddDiagnostic(DiagnosticInfo.Create(
                CompilerDiagnostics.IdentifierExpected,
                GetEndOfLastToken()));
        }

        var typeParser = new TypeDeclarationParser(this);
        var typeParameterList = PeekToken().IsKind(SyntaxKind.LessThanToken)
            ? typeParser.ParseTypeParameterList()
            : null;
        var parameterList = PeekToken().IsKind(SyntaxKind.OpenParenToken)
            ? new StatementSyntaxParser(this).ParseParameterList()
            : null;

        MacroDeclarationSuffixSyntax? suffix = null;
        if (PeekToken().IsKind(SyntaxKind.ColonToken))
        {
            suffix = MacroBaseListSuffix(typeParser.ParseBaseList()!);
        }
        else if (PeekToken().IsKind(SyntaxKind.ArrowToken))
        {
            suffix = MacroReturnTypeSuffix(
                new TypeAnnotationClauseSyntaxParser(this).ParseReturnTypeAnnotation()!);
        }

        var constraintClauses = new ConstrainClauseListParser(this).ParseConstraintClauseList();
        var permitsClause = suffix is MacroReturnTypeSuffixSyntax
            ? null
            : typeParser.ParsePermitsClause();
        return MacroDeclarationHeader(
            identifier,
            typeParameterList,
            parameterList,
            suffix,
            constraintClauses,
            permitsClause);
    }

    private InvocationParts ParseInvocation(bool allowExpressionHeader)
    {
        var name = ParseMacroName();
        ConsumeTokenOrMissing(SyntaxKind.ExclamationToken, out var exclamationToken);
        ArgumentListSyntax? argumentList = null;

        if (PeekToken().IsKind(SyntaxKind.OpenParenToken))
        {
            argumentList = new ExpressionSyntaxParser(this).ParseArgumentListSyntax(
                allowLegacyNamedArgumentEquals: false);
        }

        ExpressionSyntax? expression = null;
        if (argumentList is null &&
            allowExpressionHeader &&
            !HasLineBreakBeforePeekToken() &&
            !PeekToken().IsKind(SyntaxKind.OpenBraceToken) &&
            !IsOperatorLeadingHeader(PeekToken()))
        {
            expression = new ExpressionSyntaxParser(this, stopOnOpenBrace: true).ParseExpression();
        }

        var tokenTree = PeekToken().IsKind(SyntaxKind.OpenBraceToken) &&
            !HasLineBreakBeforePeekToken()
            ? ParseTokenTree()
            : null;

        if (argumentList is null && expression is null && tokenTree is null)
        {
            AddDiagnostic(DiagnosticInfo.Create(
                CompilerDiagnostics.CharacterExpected,
                GetSpanOfLastToken(),
                "( or {"));
        }

        MacroCarrierSyntax carrier = argumentList switch
        {
            not null => ParenthesizedMacroCarrier(argumentList, tokenTree),
            null when expression is not null => ExpressionHeaderMacroCarrier(expression, tokenTree),
            _ => TokenTreeMacroCarrier(tokenTree!),
        };

        return new InvocationParts(name, exclamationToken, carrier);
    }

    private bool HasAttachedBang(NameSyntax name)
        => name.GetLastToken() is { } lastToken &&
           lastToken.TrailingTrivia.Width == 0 &&
           PeekToken().LeadingTrivia.Width == 0 &&
           PeekToken().IsKind(SyntaxKind.ExclamationToken);

    private bool CanStartMacroName()
    {
        var token = PeekToken();
        if (SyntaxFacts.IsKeywordKind(token.Kind) && PeekToken(1).IsKind(SyntaxKind.ExclamationToken))
        {
            // Keyword aliases must be adjacent to their bang so ordinary
            // expressions such as `if !condition` keep their language meaning.
            return token.TrailingTrivia.Width == 0 && PeekToken(1).LeadingTrivia.Width == 0;
        }

        return CanTokenBeIdentifier(token);
    }

    private NameSyntax ParseMacroName()
    {
        if (SyntaxFacts.IsKeywordKind(PeekToken().Kind) &&
            PeekToken(1).IsKind(SyntaxKind.ExclamationToken))
        {
            var keyword = ToIdentifierToken(ReadToken());
            UpdateLastToken(keyword);
            return IdentifierName(keyword);
        }

        return new NameSyntaxParser(this).ParseName();
    }

    private static bool IsOperatorLeadingHeader(SyntaxToken token)
        => SyntaxFacts.IsUnaryOperatorToken(token.Kind) ||
            token.IsKind(SyntaxKind.DotToken);

    private MacroTokenTreeSyntax ParseTokenTree()
    {
        var openBraceToken = ReadToken();
        var bodyToken = ReadMacroBodyToken(out var isTerminated);
        var closeBraceToken = isTerminated
            ? ReadToken()
            : MissingToken(SyntaxKind.CloseBraceToken);

        if (!isTerminated)
        {
            AddDiagnostic(DiagnosticInfo.Create(
                CompilerDiagnostics.CharacterExpected,
                GetSpanOfLastToken(),
                SyntaxFacts.GetSyntaxTokenText(SyntaxKind.CloseBraceToken) ?? "}"));
        }

        return MacroTokenTree(openBraceToken, bodyToken, closeBraceToken);
    }

    private readonly record struct InvocationParts(
        NameSyntax Name,
        SyntaxToken ExclamationToken,
        MacroCarrierSyntax Carrier);
}
