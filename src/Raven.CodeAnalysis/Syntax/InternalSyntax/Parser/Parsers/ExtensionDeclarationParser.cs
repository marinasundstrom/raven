namespace Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using System;
using System.Collections.Generic;

using static SyntaxFactory;

internal sealed class ExtensionDeclarationParser : SyntaxParser
{
    public ExtensionDeclarationParser(ParseContext context) : base(context)
    {
    }

    internal ExtensionDeclarationSyntax Parse(SyntaxList attributeLists, SyntaxList modifiers)
    {
        var extensionKeyword = ReadToken();

        SyntaxToken identifier;
        if (CanTokenBeIdentifier(PeekToken()))
        {
            identifier = ReadIdentifierToken();
        }
        else
        {
            identifier = ExpectToken(SyntaxKind.IdentifierToken);

            if (identifier.IsMissing)
            {
                identifier = Token(SyntaxKind.None);
            }
        }

        TypeParameterListSyntax? typeParameterList = null;
        if (PeekToken().IsKind(SyntaxKind.LessThanToken))
            typeParameterList = ParseTypeParameterList();

        var forKeyword = ExpectToken(SyntaxKind.ForKeyword);
        var receiverType = new NameSyntaxParser(this).ParseTypeName();

        var constraintClauses = new ConstrainClauseListParser(this).ParseConstraintClauseList();

        ConsumeTokenOrMissing(SyntaxKind.OpenBraceToken, out var openBraceToken);

        List<GreenNode> members = new();
        while (true)
        {
            var current = PeekToken();
            if (current.IsKind(SyntaxKind.CloseBraceToken))
                break;

            if (current.IsKind(SyntaxKind.EndOfFileToken))
                break;

            var memberStart = Position;
            var member = ParseMember();
            members.Add(member);

            SetTreatNewlinesAsTokens(false);

            var separator = PeekToken();
            if (separator.IsKind(SyntaxKind.CommaToken))
            {
                separator = ReadToken();
                var skippedToken = CreateSkippedToken([separator], GetSpanOfLastToken());
                members.Add(IncompleteMemberDeclaration(
                    SyntaxList.Empty,
                    SyntaxList.Empty,
                    skippedToken,
                    Token(SyntaxKind.None)));
            }

            if (Position == memberStart)
            {
                var skipped = ParseUnexpectedToken();
                members[members.Count - 1] = IncompleteMemberDeclaration(
                    SyntaxList.Empty, SyntaxList.Empty, skipped, Token(SyntaxKind.None));
            }
        }

        ConsumeTokenOrMissing(SyntaxKind.CloseBraceToken, out var closeBraceToken);

        var terminatorToken = ConsumeOptionalTypeTerminator();

        return ExtensionDeclaration(
            attributeLists,
            modifiers,
            extensionKeyword,
            identifier,
            typeParameterList,
            forKeyword,
            receiverType,
            constraintClauses,
            openBraceToken,
            List(members),
            closeBraceToken,
            terminatorToken);
    }

    private MemberDeclarationSyntax ParseMember()
    {
        var attributeLists = AttributeDeclarationParser.ParseAttributeLists(this);
        var modifiers = ParseMemberModifiers();
        var bindingKeyword = Token(SyntaxKind.None);
        if (PeekToken().Kind is SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
            bindingKeyword = ReadToken();

        var funcKeyword = MissingToken(SyntaxKind.FuncKeyword);

        if (PeekToken().IsKind(SyntaxKind.FuncKeyword))
        {
            funcKeyword = ReadToken();
        }

        if (!funcKeyword.IsMissing && PeekToken().IsKind(SyntaxKind.CheckedKeyword) &&
            (SyntaxFacts.IsOverloadableOperatorToken(PeekToken(1).Kind) ||
             PeekToken(1).Kind is SyntaxKind.ExplicitKeyword or SyntaxKind.ImplicitKeyword))
        {
            var checkedKeyword = ReadToken();
            return PeekToken().Kind is SyntaxKind.ExplicitKeyword or SyntaxKind.ImplicitKeyword
                ? ParseConversionOperatorMemberFromFunc(attributeLists, modifiers, funcKeyword, checkedKeyword)
                : ParseOperatorMemberFromFunc(attributeLists, modifiers, funcKeyword, checkedKeyword);
        }

        if (!funcKeyword.IsMissing &&
            (PeekToken().IsKind(SyntaxKind.ExplicitKeyword) || PeekToken().IsKind(SyntaxKind.ImplicitKeyword)) &&
            PeekToken(1).IsKind(SyntaxKind.OpenParenToken))
            return ParseConversionOperatorMemberFromFunc(attributeLists, modifiers, funcKeyword);

        if (!funcKeyword.IsMissing && SyntaxFacts.IsOverloadableOperatorToken(PeekToken().Kind))
            return ParseOperatorMemberFromFunc(attributeLists, modifiers, funcKeyword);

        if (PeekToken().IsKind(SyntaxKind.EventKeyword))
            return ParseEventMember(attributeLists, modifiers);

        SyntaxToken identifier;
        if (PeekToken().IsKind(SyntaxKind.SelfKeyword))
            identifier = ReadToken();
        else if (CanTokenBeIdentifier(PeekToken()))
        {
            identifier = ReadIdentifierToken();
        }
        else
        {
            identifier = ExpectToken(SyntaxKind.IdentifierToken);
        }

        TypeParameterListSyntax? typeParameterList = null;
        if (PeekToken().IsKind(SyntaxKind.LessThanToken))
            typeParameterList = ParseTypeParameterList();

        if (!funcKeyword.IsMissing || PeekToken().IsKind(SyntaxKind.OpenParenToken))
            return ParseMethodMember(attributeLists, modifiers, funcKeyword, identifier, typeParameterList);

        if (identifier.IsKind(SyntaxKind.SelfKeyword) && PeekToken().IsKind(SyntaxKind.OpenBracketToken))
        {
            var parameters = new TypeDeclarationParser(this).ParseBracketedParameterList();
            var type = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation() ?? CreateMissingTypeAnnotationClause();
            var accessors = PeekToken().IsKind(SyntaxKind.OpenBraceToken) ? ParseAccessorList() : null;
            var body = PeekToken().IsKind(SyntaxKind.FatArrowToken) ? new ExpressionSyntaxParser(this).ParseArrowExpressionClause() : null;
            TryConsumeTerminator(out var terminator);
            return IndexerDeclaration(attributeLists, modifiers, bindingKeyword, null, identifier, parameters, type, accessors, body, null, terminator);
        }
        return ParsePropertyMember(attributeLists, modifiers, bindingKeyword, identifier);
    }

    private MemberDeclarationSyntax ParseMethodMember(
        SyntaxList attributeLists,
        SyntaxList modifiers,
        SyntaxToken funcKeyword,
        SyntaxToken identifier,
        TypeParameterListSyntax? typeParameterList)
    {
        var parameterList = new StatementSyntaxParser(this).ParseParameterList(allowDestructuringPatterns: true, allowDiscardParameters: true);
        var returnType = new TypeAnnotationClauseSyntaxParser(this).ParseReturnTypeAnnotation();

        var constraintClauses = new ConstrainClauseListParser(this).ParseConstraintClauseList();

        BlockStatementSyntax? body = null;
        ArrowExpressionClauseSyntax? expressionBody = null;
        var next = PeekToken();
        if (next.IsKind(SyntaxKind.OpenBraceToken))
        {
            body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        }
        else if (next.IsKind(SyntaxKind.FatArrowToken))
        {
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();
        }

        TryConsumeTerminator(out var terminatorToken);

        return MethodDeclaration(
            attributeLists,
            modifiers,
            funcKeyword,
            explicitInterfaceSpecifier: null,
            identifier,
            typeParameterList,
            functionType: null,
            parameterList,
            returnType,
            argumentsBinding: null,
            constraintClauses,
            List([]),
            body,
            expressionBody,
            terminatorToken);
    }

    private MemberDeclarationSyntax ParseOperatorMemberFromFunc(SyntaxList attributeLists, SyntaxList modifiers, SyntaxToken declarationKeyword, SyntaxToken? checkedKeyword = null)
    {
        var operatorToken = ParseOverloadableOperatorToken();

        ConsumeTokenOrMissing(SyntaxKind.OpenParenToken, out var openParenToken);
        var parameterList = new StatementSyntaxParser(this).ParseParameterList(openParenToken);
        var returnType = new TypeAnnotationClauseSyntaxParser(this).ParseReturnTypeAnnotation();

        BlockStatementSyntax? body = null;
        ArrowExpressionClauseSyntax? expressionBody = null;
        var next = PeekToken();
        if (next.IsKind(SyntaxKind.OpenBraceToken))
        {
            body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        }
        else if (next.IsKind(SyntaxKind.FatArrowToken))
        {
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();
        }

        TryConsumeTerminator(out var terminatorToken);

        return OperatorDeclaration(
            attributeLists,
            modifiers,
            declarationKeyword,
            checkedKeyword ?? Token(SyntaxKind.None),
            operatorToken,
            parameterList,
            returnType,
            body,
            expressionBody,
            terminatorToken);
    }

    private MemberDeclarationSyntax ParseConversionOperatorMemberFromFunc(SyntaxList attributeLists, SyntaxList modifiers, SyntaxToken funcKeyword, SyntaxToken? checkedKeyword = null)
    {
        SyntaxToken conversionKindKeyword;
        if (ConsumeToken(SyntaxKind.ImplicitKeyword, out var implicitKeyword))
        {
            conversionKindKeyword = implicitKeyword;
        }
        else if (ConsumeToken(SyntaxKind.ExplicitKeyword, out var explicitKeyword))
        {
            conversionKindKeyword = explicitKeyword;
        }
        else
        {
            conversionKindKeyword = MissingToken(SyntaxKind.ImplicitKeyword);
        }
        ConsumeTokenOrMissing(SyntaxKind.OpenParenToken, out var openParenToken);
        var parameterList = new StatementSyntaxParser(this).ParseParameterList(openParenToken);
        var returnType = new TypeAnnotationClauseSyntaxParser(this).ParseReturnTypeAnnotation();

        BlockStatementSyntax? body = null;
        ArrowExpressionClauseSyntax? expressionBody = null;
        var next = PeekToken();
        if (next.IsKind(SyntaxKind.OpenBraceToken))
        {
            body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        }
        else if (next.IsKind(SyntaxKind.FatArrowToken))
        {
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();
        }

        TryConsumeTerminator(out var terminatorToken);

        return ConversionOperatorDeclaration(
            attributeLists,
            modifiers,
            funcKeyword,
            checkedKeyword ?? Token(SyntaxKind.None),
            conversionKindKeyword,
            parameterList,
            returnType,
            body,
            expressionBody,
            terminatorToken);
    }

    private MemberDeclarationSyntax ParsePropertyMember(
        SyntaxList attributeLists,
        SyntaxList modifiers,
        SyntaxToken bindingKeyword,
        SyntaxToken identifier)
    {
        var typeAnnotation = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation()
            ?? CreateMissingTypeAnnotationClause();

        AccessorListSyntax? accessorList = null;
        if (PeekToken().IsKind(SyntaxKind.OpenBraceToken))
            accessorList = ParseAccessorList();

        ArrowExpressionClauseSyntax? expressionBody = null;
        if (PeekToken().IsKind(SyntaxKind.FatArrowToken))
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();

        EqualsValueClauseSyntax? initializer = null;
        if (IsNextToken(SyntaxKind.EqualsToken, out _))
            initializer = new EqualsValueClauseSyntaxParser(this).Parse();

        TryConsumeTerminator(out var terminatorToken);

        return PropertyDeclaration(
            attributeLists,
            modifiers,
            bindingKeyword,
            explicitInterfaceSpecifier: null,
            identifier,
            typeAnnotation,
            accessorList,
            expressionBody,
            initializer,
            terminatorToken);
    }

    private MemberDeclarationSyntax ParseEventMember(
        SyntaxList attributeLists,
        SyntaxList modifiers)
    {
        var eventKeyword = ReadToken();

        SyntaxToken identifier;
        if (CanTokenBeIdentifier(PeekToken()))
        {
            identifier = ReadIdentifierToken();
        }
        else
        {
            identifier = ExpectToken(SyntaxKind.IdentifierToken);
        }

        var typeAnnotation = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation()
            ?? CreateMissingTypeAnnotationClause();

        AccessorListSyntax? accessorList = null;
        if (PeekToken().IsKind(SyntaxKind.OpenBraceToken))
        {
            accessorList = ParseAccessorList();
        }

        TryConsumeTerminator(out var terminatorToken);

        return EventDeclaration(
            attributeLists,
            modifiers,
            eventKeyword,
            explicitInterfaceSpecifier: null,
            identifier,
            typeAnnotation,
            accessorList,
            terminatorToken);
    }

    private TypeAnnotationClauseSyntax CreateMissingTypeAnnotationClause()
    {
        var colonToken = MissingToken(SyntaxKind.ColonToken);
        var missingType = IdentifierName(MissingToken(SyntaxKind.IdentifierToken));
        return TypeAnnotationClause(colonToken, missingType);
    }

    private AccessorListSyntax ParseAccessorList()
    {
        var openBraceToken = ReadToken();
        var accessors = new List<GreenNode>();

        SetTreatNewlinesAsTokens(false);

        while (true)
        {
            var token = PeekToken();
            if (token.IsKind(SyntaxKind.CloseBraceToken))
                break;

            if (token.IsKind(SyntaxKind.EndOfFileToken))
                break;

            var accessorStart = Position;
            var accessor = ParseAccessorDeclaration();
            accessors.Add(accessor);

            if (Position == accessorStart)
            {
                var skipped = ParseUnexpectedToken();
                var keyword = accessor.Keyword.WithLeadingTrivia(skipped.LeadingTrivia.AddRange(accessor.Keyword.LeadingTrivia));
                accessors[accessors.Count - 1] = accessor.Update(accessor.Kind, accessor.AttributeLists,
                    accessor.Modifiers, keyword, accessor.Body, accessor.ExpressionBody, accessor.TerminatorToken);
            }
        }

        ConsumeTokenOrMissing(SyntaxKind.CloseBraceToken, out var closeBraceToken);
        SetTreatNewlinesAsTokens(false);

        return AccessorList(openBraceToken, List(accessors), closeBraceToken);
    }

    private AccessorDeclarationSyntax ParseAccessorDeclaration()
    {
        var attributeLists = AttributeDeclarationParser.ParseAttributeLists(this);
        var modifiers = ParseAccessorModifiers();

        if (!ConsumeToken(SyntaxKind.GetKeyword, out var keyword) &&
            !ConsumeToken(SyntaxKind.SetKeyword, out keyword) &&
            !ConsumeToken(SyntaxKind.AddKeyword, out keyword) &&
            !ConsumeToken(SyntaxKind.RemoveKeyword, out keyword))
        {
            keyword = MissingToken(SyntaxKind.GetKeyword);
        }

        BlockStatementSyntax? body = null;
        ArrowExpressionClauseSyntax? expressionBody = null;
        var token = PeekToken();

        if (token.IsKind(SyntaxKind.OpenBraceToken))
        {
            body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        }
        else if (token.IsKind(SyntaxKind.FatArrowToken))
        {
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();
        }

        SetTreatNewlinesAsTokens(true);

        SyntaxToken terminatorToken;
        if (RequiresSameLineAccessorSeparator())
        {
            ConsumeTokenOrMissing(SyntaxKind.SemicolonToken, out terminatorToken);
        }
        else
        {
            TryConsumeTerminator(out terminatorToken);
        }

        SetTreatNewlinesAsTokens(false);

        var accessorKind = keyword.Kind switch
        {
            SyntaxKind.GetKeyword => SyntaxKind.GetAccessorDeclaration,
            SyntaxKind.SetKeyword => SyntaxKind.SetAccessorDeclaration,
            SyntaxKind.AddKeyword => SyntaxKind.AddAccessorDeclaration,
            SyntaxKind.RemoveKeyword => SyntaxKind.RemoveAccessorDeclaration,
            _ => SyntaxKind.GetAccessorDeclaration,
        };

        return AccessorDeclaration(accessorKind, attributeLists, modifiers, keyword, body, expressionBody, terminatorToken);
    }

    private bool RequiresSameLineAccessorSeparator()
    {
        var next = PeekToken();
        return IsAccessorKeyword(next) && !HasLeadingEndOfLineTrivia(next);
    }

    private static bool IsAccessorKeyword(SyntaxToken token)
    {
        return token.Kind is SyntaxKind.GetKeyword
            or SyntaxKind.SetKeyword
            or SyntaxKind.AddKeyword
            or SyntaxKind.RemoveKeyword;
    }

    private SyntaxList ParseAccessorModifiers()
    {
        SyntaxList modifiers = SyntaxList.Empty;
        SyntaxToken modifier;

        while (true)
        {
            if (ConsumeToken(SyntaxKind.AsyncKeyword, out modifier) ||
                ConsumeToken(SyntaxKind.RefKeyword, out modifier) ||
                ConsumeToken(SyntaxKind.OutKeyword, out modifier) ||
                ConsumeToken(SyntaxKind.InKeyword, out modifier))
            {
                modifiers = modifiers.Add(modifier);
                continue;
            }

            break;
        }

        return modifiers;
    }

    private TypeParameterListSyntax ParseTypeParameterList()
    {
        var lessThanToken = ReadToken();
        List<GreenNode> parameters = new();

        while (true)
        {
            var token = PeekToken();
            if (token.IsKind(SyntaxKind.GreaterThanToken))
                break;

            var attributeLists = AttributeDeclarationParser.ParseAttributeLists(this);
            token = PeekToken();

            var varianceKeyword = Token(SyntaxKind.None);
            if (token.IsKind(SyntaxKind.InKeyword) || token.IsKind(SyntaxKind.OutKeyword))
            {
                varianceKeyword = ReadToken();
                token = PeekToken();
            }

            SyntaxToken identifier;
            if (CanTokenBeIdentifier(token))
            {
                identifier = ReadIdentifierToken();
            }
            else
            {
                identifier = ExpectToken(SyntaxKind.IdentifierToken);
            }

            var colonToken = Token(SyntaxKind.None);
            SyntaxList constraints = SyntaxList.Empty;

            if (PeekToken().IsKind(SyntaxKind.ColonToken))
            {
                colonToken = ReadToken();
                var constraintNodes = new List<GreenNode>();
                while (true)
                {
                    var constraint = new ConstrainClauseListParser(this).ParseTypeParameterConstraint();
                    constraintNodes.Add(constraint);

                    var separator = PeekToken();
                    if (!separator.IsKind(SyntaxKind.CommaToken))
                        break;

                    ReadToken();
                    constraintNodes.Add(separator);
                }

                new ConstrainClauseListParser(this).ValidateTypeParameterConstraints(constraintNodes);
                constraints = List(constraintNodes);
            }

            parameters.Add(TypeParameter(attributeLists, varianceKeyword, identifier, colonToken, constraints));

            var commaToken = PeekToken();
            if (commaToken.IsKind(SyntaxKind.CommaToken))
            {
                ReadToken();
                parameters.Add(commaToken);
            }
            else
            {
                if (!commaToken.IsKind(SyntaxKind.GreaterThanToken))
                    break;
            }
        }

        ConsumeTokenOrMissing(SyntaxKind.GreaterThanToken, out var greaterThanToken);
        return TypeParameterList(lessThanToken, List(parameters), greaterThanToken);
    }

    private SyntaxList ParseMemberModifiers()
    {
        return ParseTypeMemberModifiers();
    }

    private SyntaxToken ConsumeOptionalTypeTerminator()
    {
        var current = PeekToken();
        if (current.Kind == SyntaxKind.SemicolonToken)
            return ReadToken();

        if (HasLineBreakBeforePeekToken() || current.Kind is SyntaxKind.EndOfFileToken or SyntaxKind.CloseBraceToken)
            return Token(SyntaxKind.None);

        return Token(SyntaxKind.None);
    }

    private SyntaxToken ParseUnexpectedToken()
    {
        var span = GetSpanOfPeekedToken();
        return CreateSkippedToken([ReadToken()], span);
    }
}
