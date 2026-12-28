namespace Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Syntax.InternalSyntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static SyntaxFactory;

internal class TypeDeclarationParser : SyntaxParser
{
    internal static SyntaxKind PeekTypeKeyword(ParseContext context)
    {
        var checkpoint = context.CreateCheckpoint("TypeDeclarationPeek");

        var parser = new TypeDeclarationParser(context);
        _ = AttributeDeclarationParser.ParseAttributeLists(parser);
        var modifiers = parser.ParseModifiers();
        var hasRecordModifier = modifiers.GetChildren().Any(x => x.IsKind(SyntaxKind.RecordKeyword));

        var nextToken = context.PeekToken();
        var kind = nextToken.Kind;
        if (hasRecordModifier && CanTokenBeIdentifier(nextToken))
        {
            kind = SyntaxKind.ClassKeyword;
        }

        checkpoint.Rewind();
        return kind;
    }

    public TypeDeclarationParser(ParseContext context) : base(context)
    {

    }

    internal BaseTypeDeclarationSyntax Parse()
    {
        var attributeLists = AttributeDeclarationParser.ParseAttributeLists(this);

        var modifiers = ParseModifiers();

        var typeKeyword = ReadToken();

        SyntaxToken classOrStructKeyword = Token(SyntaxKind.None);

        var isRecordDecl = typeKeyword.IsKind(SyntaxKind.RecordKeyword);

        if (isRecordDecl
            && (ConsumeTokenOrNone(SyntaxKind.ClassKeyword, out classOrStructKeyword) || ConsumeTokenOrNone(SyntaxKind.StructKeyword, out classOrStructKeyword)))
        { }

        SyntaxToken identifier;
        if (CanTokenBeIdentifier(PeekToken()))
        {
            identifier = ReadIdentifierToken();
        }
        else
        {
            identifier = ExpectToken(SyntaxKind.IdentifierToken);
        }

        TypeParameterListSyntax? typeParameterList = null;
        if (PeekToken().IsKind(SyntaxKind.LessThanToken))
        {
            typeParameterList = ParseTypeParameterList();
        }

        var canHavePrimaryConstructor = typeKeyword.IsKind(SyntaxKind.ClassKeyword) ||
                                        typeKeyword.IsKind(SyntaxKind.StructKeyword) ||
                                        typeKeyword.IsKind(SyntaxKind.RecordKeyword);
        var primaryConstructorAccessibilityKeyword = Token(SyntaxKind.None);
        if (canHavePrimaryConstructor &&
            IsAccessibilityKeyword(PeekToken().Kind) &&
            PeekToken(1).IsKind(SyntaxKind.OpenParenToken))
        {
            primaryConstructorAccessibilityKeyword = ReadToken();
        }

        ParameterListSyntax? parameterList = null;
        if (canHavePrimaryConstructor && PeekToken().IsKind(SyntaxKind.OpenParenToken))
        {
            parameterList = ParseParameterList(allowAccessModifiers: true);
        }

        BaseListSyntax? baseList = ParseBaseList();

        var constraintClauses = new ConstrainClauseListParser(this).ParseConstraintClauseList();

        PermitsClauseSyntax? permitsClause = ParsePermitsClause();

        List<GreenNode> memberList = new List<GreenNode>();

        var nextToken = PeekToken();
        var hasOpenBrace = nextToken.IsKind(SyntaxKind.OpenBraceToken);

        SyntaxToken openBraceToken;
        if (hasOpenBrace)
        {
            openBraceToken = ReadToken();
        }
        else
        {
            openBraceToken = Token(SyntaxKind.None);
        }

        SyntaxToken closeBraceToken;
        if (!hasOpenBrace)
        {
            closeBraceToken = Token(SyntaxKind.None);
        }
        else
        {
            while (true)
            {
                var t = PeekToken();

                if (t.IsKind(SyntaxKind.CloseBraceToken) || t.IsKind(SyntaxKind.EndOfFileToken))
                    break;

                var memberStart = Position;
                var member = ParseMember();

                if (Position == memberStart)
                {
                    var skippedToken = ParseIncompleteTypeMemberTokens();
                    TryConsumeTerminator(out var memberTerminatorToken);
                    var incompleteMember = IncompleteMemberDeclaration(SyntaxList.Empty, SyntaxList.Empty, skippedToken, memberTerminatorToken);
                    memberList.Add(incompleteMember);
                }
                else
                {
                    memberList.Add(member);
                }

                SetTreatNewlinesAsTokens(false);

                var commaToken = PeekToken();
                if (commaToken.IsKind(SyntaxKind.CommaToken))
                {
                    commaToken = ReadToken();
                    var skippedToken = CreateSkippedToken([commaToken], GetSpanOfLastToken());
                    memberList.Add(IncompleteMemberDeclaration(
                        SyntaxList.Empty,
                        SyntaxList.Empty,
                        skippedToken,
                        Token(SyntaxKind.None)));
                }
            }

            if (!ConsumeTokenOrMissing(SyntaxKind.CloseBraceToken, out closeBraceToken))
            {
                AddDiagnostic(DiagnosticInfo.Create(CompilerDiagnostics.CharacterExpected,
                    GetSpanOfPeekedToken(), "}"));
            }
        }

        var terminatorToken = ConsumeOptionalTypeTerminator();

        if (typeKeyword.IsKind(SyntaxKind.InterfaceKeyword))
        {
            return InterfaceDeclaration(attributeLists, modifiers, typeKeyword, identifier, typeParameterList, baseList, primaryConstructorAccessibilityKeyword, null, constraintClauses, permitsClause, openBraceToken, List(memberList), closeBraceToken, terminatorToken);
        }

        if (typeKeyword.IsKind(SyntaxKind.StructKeyword))
        {
            return StructDeclaration(attributeLists, modifiers, typeKeyword, identifier, typeParameterList, primaryConstructorAccessibilityKeyword, parameterList, baseList, constraintClauses, openBraceToken, List(memberList), closeBraceToken, terminatorToken);
        }

        if (isRecordDecl)
        {
            return RecordDeclaration(attributeLists, modifiers, typeKeyword, classOrStructKeyword, identifier, typeParameterList, primaryConstructorAccessibilityKeyword, parameterList, baseList, constraintClauses, permitsClause, openBraceToken, List(memberList), closeBraceToken, terminatorToken);
        }

        return ClassDeclaration(attributeLists, modifiers, typeKeyword, identifier, typeParameterList, primaryConstructorAccessibilityKeyword, parameterList, baseList, constraintClauses, permitsClause, openBraceToken, List(memberList), closeBraceToken, terminatorToken);
    }

    private static bool IsAccessibilityKeyword(SyntaxKind kind)
        => kind is SyntaxKind.PublicKeyword or
                   SyntaxKind.InternalKeyword or
                   SyntaxKind.ProtectedKeyword or
                   SyntaxKind.PrivateKeyword;

    private static bool IsPossibleTypeMemberStart(SyntaxToken token)
    {
        return token.Kind is
            SyntaxKind.OpenBracketToken or
            SyntaxKind.HashToken or
            SyntaxKind.OpenBraceToken or
            SyntaxKind.PublicKeyword or
            SyntaxKind.PrivateKeyword or
            SyntaxKind.InternalKeyword or
            SyntaxKind.ProtectedKeyword or
            SyntaxKind.FileprivateKeyword or
            SyntaxKind.StaticKeyword or
            SyntaxKind.RefKeyword or
            SyntaxKind.ReadonlyKeyword or
            SyntaxKind.AbstractKeyword or
            SyntaxKind.FinalKeyword or
            SyntaxKind.FinallyKeyword or
            SyntaxKind.SealedKeyword or
            SyntaxKind.PartialKeyword or
            SyntaxKind.VirtualKeyword or
            SyntaxKind.AsyncKeyword or
            SyntaxKind.ExternKeyword or
            SyntaxKind.OpenKeyword or
            SyntaxKind.RecordKeyword or
            SyntaxKind.OverrideKeyword or
            SyntaxKind.ClassKeyword or
            SyntaxKind.StructKeyword or
            SyntaxKind.InterfaceKeyword or
            SyntaxKind.ExtensionKeyword or
            SyntaxKind.EnumKeyword or
            SyntaxKind.UnionKeyword or
            SyntaxKind.DelegateKeyword or
            SyntaxKind.EventKeyword or
            SyntaxKind.FieldKeyword or
            SyntaxKind.ValKeyword or
            SyntaxKind.VarKeyword or
            SyntaxKind.ConstKeyword or
            SyntaxKind.FuncKeyword or
            SyntaxKind.InitKeyword or
            SyntaxKind.SelfKeyword or
            SyntaxKind.CaseKeyword or
            SyntaxKind.IdentifierToken;
    }

    private SyntaxToken ParseIncompleteTypeMemberTokens()
    {
        var span = GetSpanOfPeekedToken();

        var skippedTokens = ConsumeSkippedTokensUntil(token =>
            token.Kind is SyntaxKind.CloseBraceToken or SyntaxKind.EndOfFileToken or SyntaxKind.CommaToken ||
            IsPossibleTypeMemberStart(token),
            stopAtImplicitLineBreak: true);

        return CreateSkippedToken(skippedTokens, span);
    }

    internal static bool IsTypeDefinitionStart(ParseContext context, SyntaxToken token)
    {
        if (token.Kind != SyntaxKind.IdentifierToken || token.GetValueText() != "type" || !CanTokenBeIdentifier(context.PeekToken(1)))
            return false;

        var kind = context.PeekToken(2).Kind;
        return kind == SyntaxKind.LessThanToken || kind == SyntaxKind.EqualsToken && context.PeekToken(3).Kind is SyntaxKind.OpenParenToken or SyntaxKind.IntKeyword or SyntaxKind.LongKeyword;
    }

    internal MemberDeclarationSyntax ParseTypeDefinition(SyntaxList attributes, SyntaxList modifiers)
    {
        var keyword = ReadToken();
        var name = ReadIdentifierToken();
        var parameters = PeekToken().Kind == SyntaxKind.LessThanToken ? ParseTypeParameterList() : null;
        if (!ConsumeTokenOrMissing(SyntaxKind.EqualsToken, out var equals))
            AddDiagnostic(DiagnosticInfo.Create(CompilerDiagnostics.CharacterExpected, GetSpanOfPeekedToken(), "="));

        if (parameters is null && PeekToken().Kind is SyntaxKind.IntKeyword or SyntaxKind.LongKeyword)
        {
            var underlying = ReadToken();
            var isKeyword = ExpectToken(SyntaxKind.IsKeyword);
            var pattern = new PatternSyntaxParser(this, allowWholePatternDesignation: false).ParsePattern();
            TryConsumeTerminator(out var end);
            return RangeRefinementDeclaration(attributes, modifiers, keyword, name, equals, underlying, isKeyword, pattern, end);
        }
        var inputs = ParseParameterList();
        var result = new TypeAnnotationClauseSyntaxParser(this).ParseReturnTypeAnnotation();
        if (result is null)
        {
            AddDiagnostic(DiagnosticInfo.Create(CompilerDiagnostics.CharacterExpected, GetSpanOfPeekedToken(), "->"));
            result = ArrowTypeClause(MissingToken(SyntaxKind.ArrowToken), SyntaxList.Empty, IdentifierName(MissingToken(SyntaxKind.IdentifierToken)));
        }

        var constraints = new ConstrainClauseListParser(this).ParseConstraintClauseList();
        TryConsumeTerminator(out var terminator);
        return NominalCallableDeclaration(attributes, modifiers, keyword, name, parameters, equals, inputs, result, constraints, terminator);
    }

    internal TypeParameterListSyntax ParseTypeParameterList()
    {
        var lessThanToken = ReadToken();

        List<GreenNode> parameters = new List<GreenNode>();

        var parsedParameters = 0;
        var restoreNewlinesAsTokens = TreatNewlinesAsTokens;
        SetTreatNewlinesAsTokens(false);

        SyntaxToken greaterThanToken;

        try
        {
            while (true)
            {
                var token = PeekToken();

                if (parsedParameters > 0)
                {
                    if (TryConsumeImplicitSeparator(SyntaxKind.GreaterThanToken, out var separatorToken))
                    {
                        parameters.Add(separatorToken);
                    }
                    else if (!PeekToken().IsKind(SyntaxKind.GreaterThanToken) &&
                             !PeekToken().IsKind(SyntaxKind.EndOfFileToken))
                    {
                        parameters.Add(MissingToken(SyntaxKind.CommaToken));
                        AddDiagnostic(
                            DiagnosticInfo.Create(
                                CompilerDiagnostics.CharacterExpected,
                                GetSpanOfPeekedToken(),
                                ","));
                    }

                    token = PeekToken();
                }

                while (IsNewLineLike(token))
                {
                    ReadToken();
                    token = PeekToken();
                }

                if (token.IsKind(SyntaxKind.EndOfFileToken) ||
                    token.IsKind(SyntaxKind.GreaterThanToken))
                {
                    break;
                }

                var parameterStart = Position;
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

                if (Position == parameterStart)
                {
                    var current = PeekToken();
                    var tokenText = string.IsNullOrEmpty(current.Text)
                        ? current.Kind.ToString()
                        : current.Text;

                    AddDiagnostic(
                        DiagnosticInfo.Create(
                            CompilerDiagnostics.UnexpectedTokenInIncompleteSyntax,
                            GetSpanOfPeekedToken(),
                            tokenText));

                    if (current.IsKind(SyntaxKind.GreaterThanToken) || current.IsKind(SyntaxKind.EndOfFileToken))
                        break;

                    // Keep a parameter node for the separator already inserted above.
                    // Preserve the invalid token as trivia on its missing identifier.
                    var skipped = new SyntaxTrivia(new SkippedTokensTrivia(new SyntaxList([ReadToken()])));
                    identifier = identifier.WithLeadingTrivia(identifier.LeadingTrivia.Add(skipped));
                }

                parameters.Add(TypeParameter(attributeLists, varianceKeyword, identifier, colonToken, constraints));
                parsedParameters++;
            }

            ConsumeTokenOrMissing(SyntaxKind.GreaterThanToken, out greaterThanToken);
        }
        finally
        {
            SetTreatNewlinesAsTokens(restoreNewlinesAsTokens);
        }

        if (greaterThanToken.IsMissing)
        {
            AddDiagnostic(
                DiagnosticInfo.Create(
                    CompilerDiagnostics.CharacterExpected,
                    GetSpanOfLastToken(),
                    ">"));
        }

        return TypeParameterList(lessThanToken, List(parameters), greaterThanToken);
    }

    internal BaseListSyntax? ParseBaseList()
    {
        if (ConsumeToken(SyntaxKind.ColonToken, out var colonToken))
        {
            var types = new List<GreenNode>();
            while (true)
            {
                var type = new NameSyntaxParser(this).ParseTypeName();

                GreenNode baseEntry;
                if (PeekToken().IsKind(SyntaxKind.OpenParenToken))
                {
                    var argumentList = new ExpressionSyntaxParser(this).ParseArgumentListSyntax();
                    baseEntry = PrimaryConstructorBaseType(type, argumentList);
                }
                else
                {
                    baseEntry = SimpleBaseType(type);
                }

                types.Add(baseEntry);

                var commaToken = PeekToken();
                if (commaToken.IsKind(SyntaxKind.CommaToken))
                {
                    ReadToken();
                    types.Add(commaToken);
                }
                else
                {
                    break;
                }
            }

            return BaseList(colonToken, List(types));
        }

        return null;
    }

    internal PermitsClauseSyntax? ParsePermitsClause()
    {
        if (ConsumeToken(SyntaxKind.PermitsKeyword, out var permitsKeyword))
        {
            var types = new List<GreenNode>();
            while (true)
            {
                var type = new NameSyntaxParser(this).ParseTypeName();
                types.Add(type);

                var commaToken = PeekToken();
                if (commaToken.IsKind(SyntaxKind.CommaToken))
                {
                    ReadToken();
                    types.Add(commaToken);
                }
                else
                {
                    break;
                }
            }

            return PermitsClause(permitsKeyword, List(types));
        }

        return null;
    }

    private SyntaxList ParseModifiers()
    {
        return ParseTypeMemberModifiers();
    }

    internal MemberDeclarationSyntax ParseMember()
    {
        var memberDeclarationCheckpoint = CreateCheckpoint();

        var attributeLists = AttributeDeclarationParser.ParseAttributeLists(this);
        var modifiers = ParseModifiers();
        var hasRecordModifier = modifiers.GetChildren().Any(x => x.IsKind(SyntaxKind.RecordKeyword));

        var keywordOrIdentifier = PeekToken();

        if (keywordOrIdentifier.Kind == SyntaxKind.IdentifierToken && keywordOrIdentifier.GetValueText() == "type" &&
            CanTokenBeIdentifier(PeekToken(1)))
        {
            var keyword = ReadToken();
            var name = new NameSyntaxParser(this).ParseTypeName();
            var hasBinding = ConsumeTokenOrNone(SyntaxKind.EqualsToken, out var equals);
            var target = hasBinding ? new NameSyntaxParser(this).ParseTypeName() : null;
            TryConsumeTerminator(out var terminator);
            return AssociatedTypeMember(attributeLists, modifiers, keyword, name, equals, target, terminator);
        }

        var memberMacroParser = new MacroInvocationSyntaxParser(this);
        if (memberMacroParser.IsDeclarationInvocationStart())
            return memberMacroParser.ParseDeclaration(attributeLists, modifiers);

        // In a member declaration, `func !(...)` is the logical-not operator.
        // The keyword/operator prefix takes precedence over a bang macro name.
        var isLogicalNotOperator = keywordOrIdentifier.IsKind(SyntaxKind.FuncKeyword) &&
            PeekToken(1).IsKind(SyntaxKind.ExclamationToken) && PeekToken(2).IsKind(SyntaxKind.OpenParenToken);
        if (!isLogicalNotOperator && memberMacroParser.IsBangInvocationStart())
            return memberMacroParser.ParseMember(attributeLists, modifiers);

        if (!IsPossibleTypeMemberStart(keywordOrIdentifier))
        {
            var skippedToken = ParseIncompleteTypeMemberTokens();
            TryConsumeTerminator(out var terminatorToken);
            return IncompleteMemberDeclaration(attributeLists, modifiers, skippedToken, terminatorToken);
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.OpenBracketToken) || keywordOrIdentifier.IsKind(SyntaxKind.HashToken))
        {
            var typeKeywordKind = PeekTypeKeyword(this);

            if (typeKeywordKind is SyntaxKind.ClassKeyword or SyntaxKind.StructKeyword or SyntaxKind.InterfaceKeyword or SyntaxKind.RecordKeyword)
            {
                memberDeclarationCheckpoint.Rewind();
                return new TypeDeclarationParser(this).Parse();
            }

            if (typeKeywordKind == SyntaxKind.EnumKeyword)
            {
                memberDeclarationCheckpoint.Rewind();
                return new EnumDeclarationParser(this).Parse();
            }

            if (typeKeywordKind == SyntaxKind.UnionKeyword)
            {
                memberDeclarationCheckpoint.Rewind();
                return new UnionDeclarationParser(this).Parse();
            }

            if (typeKeywordKind == SyntaxKind.DelegateKeyword)
            {
                return ParseDelegateDeclaration(attributeLists, modifiers);
            }
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.ClassKeyword) ||
            keywordOrIdentifier.IsKind(SyntaxKind.StructKeyword) ||
            keywordOrIdentifier.IsKind(SyntaxKind.RecordKeyword) ||
            keywordOrIdentifier.IsKind(SyntaxKind.InterfaceKeyword) ||
            (hasRecordModifier && CanTokenBeIdentifier(keywordOrIdentifier)))
        {
            memberDeclarationCheckpoint.Rewind();
            return new TypeDeclarationParser(this).Parse();
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.EnumKeyword))
        {
            memberDeclarationCheckpoint.Rewind();
            return new EnumDeclarationParser(this).Parse();
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.UnionKeyword))
        {
            memberDeclarationCheckpoint.Rewind();
            return new UnionDeclarationParser(this).Parse();
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.DelegateKeyword))
        {
            return ParseDelegateDeclaration(attributeLists, modifiers);
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.CaseKeyword))
        {
            return ParseCaseDeclaration(attributeLists, modifiers);
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.FinallyKeyword))
            return ParseFinallyDeclaration(attributeLists, modifiers);

        if (keywordOrIdentifier.IsKind(SyntaxKind.EventKeyword))
        {
            return ParseEventDeclaration(attributeLists, modifiers);
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.ValKeyword) || keywordOrIdentifier.IsKind(SyntaxKind.VarKeyword))
        {
            return ParsePropertyBindingDeclaration(attributeLists, modifiers);
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.ConstKeyword))
        {
            return ParseConstDeclaration(attributeLists, modifiers);
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.FieldKeyword))
        {
            return ParseFieldDeclarationSyntax(attributeLists, modifiers);
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.InitKeyword))
        {
            if (PeekToken(1).IsKind(SyntaxKind.OpenParenToken))
                return ParseConstructorDeclaration(attributeLists, modifiers, keywordOrIdentifier);

            return ParseInitDeclaration(attributeLists, modifiers);
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.OpenBraceToken))
        {
            return ParsePrimaryInitializerDeclaration(attributeLists, modifiers);
        }

        if (keywordOrIdentifier.IsKind(SyntaxKind.FuncKeyword))
        {
            var funcKeyword = ReadToken();
            if (PeekToken().IsKind(SyntaxKind.CheckedKeyword) &&
                (SyntaxFacts.IsOverloadableOperatorToken(PeekToken(1).Kind) ||
                 PeekToken(1).Kind is SyntaxKind.ExplicitKeyword or SyntaxKind.ImplicitKeyword))
            {
                var checkedKeyword = ReadToken();
                return PeekToken().Kind is SyntaxKind.ExplicitKeyword or SyntaxKind.ImplicitKeyword
                    ? ParseConversionOperatorDeclarationFromFunc(attributeLists, modifiers, funcKeyword, checkedKeyword)
                    : ParseOperatorDeclarationFromFunc(attributeLists, modifiers, funcKeyword, checkedKeyword);
            }

            if ((PeekToken().IsKind(SyntaxKind.ImplicitKeyword) || PeekToken().IsKind(SyntaxKind.ExplicitKeyword)) &&
                PeekToken(1).IsKind(SyntaxKind.OpenParenToken))
                return ParseConversionOperatorDeclarationFromFunc(attributeLists, modifiers, funcKeyword);

            if (SyntaxFacts.IsOverloadableOperatorToken(PeekToken().Kind))
                return ParseOperatorDeclarationFromFunc(attributeLists, modifiers, funcKeyword);

            return ParseMethodOrIndexerDeclaration(attributeLists, modifiers, funcKeyword);
        }

        var skippedMember = ParseIncompleteTypeMemberTokens();
        TryConsumeTerminator(out var skippedTerminator);
        return IncompleteMemberDeclaration(attributeLists, modifiers, skippedMember, skippedTerminator);
    }

    private CaseDeclarationSyntax ParseCaseDeclaration(SyntaxList attributeLists, SyntaxList modifiers)
    {
        var caseKeyword = ExpectToken(SyntaxKind.CaseKeyword);

        SyntaxToken identifier;
        if (CanTokenBeIdentifier(PeekToken()))
        {
            identifier = ReadIdentifierToken();
        }
        else
        {
            identifier = ExpectToken(SyntaxKind.IdentifierToken);
        }

        ParameterListSyntax? parameterList = null;
        if (PeekToken().IsKind(SyntaxKind.OpenParenToken))
            parameterList = ParseParameterList(allowUnnamedTypes: true);

        CaseFieldClauseSyntax? fieldClause = null;
        if (parameterList is null && PeekToken().IsKind(SyntaxKind.OpenBraceToken))
            fieldClause = ParseCaseFieldClause();

        var terminatorToken = ConsumeOptionalCaseTerminator();
        return CaseDeclaration(attributeLists, modifiers, caseKeyword, identifier, parameterList, fieldClause, terminatorToken);
    }

    private CaseFieldClauseSyntax ParseCaseFieldClause()
    {
        var openBraceToken = ExpectToken(SyntaxKind.OpenBraceToken);
        var fields = new List<GreenNode>();

        while (true)
        {
            var current = PeekToken();

            if (current.IsKind(SyntaxKind.CloseBraceToken) || current.IsKind(SyntaxKind.EndOfFileToken))
                break;

            var fieldStart = Position;
            fields.Add(ParseCaseField());

            if (Position == fieldStart)
            {
                var skippedToken = ParseIncompleteTypeMemberTokens();
                TryConsumeTerminator(out _);
                fields.Add(CaseField(
                    skippedToken,
                    CreateMissingTypeAnnotationClause(),
                    null,
                    Token(SyntaxKind.None)));
            }
        }

        ConsumeTokenOrMissing(SyntaxKind.CloseBraceToken, out var closeBraceToken);
        return CaseFieldClause(openBraceToken, List(fields), closeBraceToken);
    }

    private CaseFieldSyntax ParseCaseField()
    {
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

        EqualsValueClauseSyntax? initializer = null;
        if (PeekToken().IsKind(SyntaxKind.EqualsToken))
        {
            var equalsToken = ReadToken();
            var value = new ExpressionSyntaxParser(this).ParseExpression();
            initializer = EqualsValueClause(equalsToken, value);
        }

        TryConsumeCaseFieldTerminator(out var terminatorToken);
        return CaseField(identifier, typeAnnotation, initializer, terminatorToken);
    }

    private void TryConsumeCaseFieldTerminator(out SyntaxToken terminatorToken)
    {
        if (PeekToken().IsKind(SyntaxKind.CommaToken))
        {
            terminatorToken = ReadToken();
            return;
        }

        TryConsumeTerminator(out terminatorToken);
    }

    private SyntaxToken ConsumeOptionalCaseTerminator()
    {
        if (PeekToken().IsKind(SyntaxKind.CommaToken))
            return ReadToken();

        TryConsumeTerminator(out var terminatorToken);

        var current = PeekToken();

        if (terminatorToken.IsKind(SyntaxKind.SemicolonToken))
            return terminatorToken;

        if (HasLineBreakBeforePeekToken() || current.Kind is SyntaxKind.CloseBraceToken or SyntaxKind.EndOfFileToken)
            return terminatorToken.Kind == SyntaxKind.None ? Token(SyntaxKind.None) : terminatorToken;

        return terminatorToken;
    }

    private MemberDeclarationSyntax ParseOperatorDeclarationFromFunc(SyntaxList attributeLists, SyntaxList modifiers, SyntaxToken declarationKeyword, SyntaxToken? checkedKeyword = null)
    {
        var operatorToken = ParseOverloadableOperatorToken();

        ConsumeTokenOrMissing(SyntaxKind.OpenParenToken, out var openParenToken);
        var parameterList = ParseParameterList(openParenToken);

        var returnType = new TypeAnnotationClauseSyntaxParser(this).ParseReturnTypeAnnotation();

        var token = PeekToken();

        BlockStatementSyntax? body = null;
        ArrowExpressionClauseSyntax? expressionBody = null;

        if (token.IsKind(SyntaxKind.OpenBraceToken))
        {
            body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        }
        else if (token.IsKind(SyntaxKind.FatArrowToken))
        {
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();
        }

        var terminatorToken = ConsumeMemberTerminator();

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

    private MemberDeclarationSyntax ParseConversionOperatorDeclarationFromFunc(SyntaxList attributeLists, SyntaxList modifiers, SyntaxToken funcKeyword, SyntaxToken? checkedKeyword = null)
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
        var parameterList = ParseParameterList(openParenToken);

        var returnType = new TypeAnnotationClauseSyntaxParser(this).ParseReturnTypeAnnotation();

        var token = PeekToken();

        BlockStatementSyntax? body = null;
        ArrowExpressionClauseSyntax? expressionBody = null;

        if (token.IsKind(SyntaxKind.OpenBraceToken))
        {
            body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        }
        else if (token.IsKind(SyntaxKind.FatArrowToken))
        {
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();
        }

        var terminatorToken = ConsumeMemberTerminator();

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

    private MemberDeclarationSyntax ParseConstructorDeclaration(SyntaxList attributeLists, SyntaxList modifiers, SyntaxToken initKeyword)
    {
        ReadToken();

        var parameterList = ParseParameterList();

        ConstructorInitializerSyntax? initializer = null;
        if (PeekToken().IsKind(SyntaxKind.ColonToken))
        {
            var colonToken = ReadToken();
            if (ConsumeToken(SyntaxKind.SelfKeyword, out var selfKeyword))
            {
                var argumentList = new ExpressionSyntaxParser(this).ParseArgumentListSyntax();
                initializer = SelfConstructorInitializer(colonToken, selfKeyword, argumentList);
            }
            else
            {
                ConsumeTokenOrMissing(SyntaxKind.BaseKeyword, out var baseKeyword);
                var argumentList = new ExpressionSyntaxParser(this).ParseArgumentListSyntax();
                initializer = BaseConstructorInitializer(colonToken, baseKeyword, argumentList);
            }
        }

        var token = PeekToken();

        BlockStatementSyntax? body = null;
        ArrowExpressionClauseSyntax? expressionBody = null;

        if (token.IsKind(SyntaxKind.OpenBraceToken))
        {
            body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        }
        else if (token.IsKind(SyntaxKind.FatArrowToken))
        {
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();
        }

        if (body is null && expressionBody is null)
        {
            body = CreateMissingConstructorBody();
        }

        var terminatorToken = ConsumeMemberTerminator();

        return ConstructorDeclaration(
            attributeLists,
            modifiers,
            initKeyword,
            parameterList,
            initializer,
            body,
            expressionBody,
            terminatorToken);
    }

    private MemberDeclarationSyntax ParseInitDeclaration(SyntaxList attributeLists, SyntaxList modifiers)
    {
        var initKeyword = ReadToken();
        var token = PeekToken();

        BlockStatementSyntax? body = null;
        ArrowExpressionClauseSyntax? expressionBody = null;

        if (token.IsKind(SyntaxKind.OpenBraceToken))
            body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        else if (token.IsKind(SyntaxKind.FatArrowToken))
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();

        if (body is null && expressionBody is null)
        {
            body = CreateMissingConstructorBody();
        }

        var terminatorToken = ConsumeMemberTerminator();
        return ParameterlessConstructorDeclaration(attributeLists, modifiers, initKeyword, body, expressionBody, terminatorToken);
    }

    private BlockStatementSyntax CreateMissingConstructorBody()
    {
        AddDiagnostic(
            DiagnosticInfo.Create(
                CompilerDiagnostics.ConstructorBodyExpected,
                GetInsertionSpanBeforePeekedToken()));

        return BlockStatement(
            MissingToken(SyntaxKind.OpenBraceToken),
            SyntaxList.Empty,
            MissingToken(SyntaxKind.CloseBraceToken));
    }

    private MemberDeclarationSyntax ParsePrimaryInitializerDeclaration(SyntaxList attributeLists, SyntaxList modifiers)
    {
        var body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        var terminatorToken = ConsumeMemberTerminator();
        return InitializerBlockDeclaration(attributeLists, modifiers, body, terminatorToken);
    }

    private MemberDeclarationSyntax ParseFinallyDeclaration(SyntaxList attributeLists, SyntaxList modifiers)
    {
        var finallyKeyword = ReadToken();
        var body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        var terminatorToken = ConsumeMemberTerminator();
        return FinallyDeclaration(attributeLists, modifiers, finallyKeyword, body, terminatorToken);
    }

    private MemberDeclarationSyntax ParseMethodOrIndexerDeclaration(SyntaxList attributeLists, SyntaxList modifiers, SyntaxToken funcKeyword)
    {
        var (explicitInterfaceSpecifier, identifier) = ParseMemberNameWithExplicitInterface();
        return ParseMethodDeclaration(attributeLists, modifiers, funcKeyword, explicitInterfaceSpecifier, identifier);
    }

    private MemberDeclarationSyntax ParseMethodDeclaration(
        SyntaxList attributeLists,
        SyntaxList modifiers,
        SyntaxToken funcKeyword,
        ExplicitInterfaceSpecifierSyntax? explicitInterfaceSpecifier,
        SyntaxToken identifier)
    {

        var potentialOpenParenToken = PeekToken();

        if (potentialOpenParenToken.IsKind(SyntaxKind.OpenParenToken))
        {
            return ParseMethodOrConstructorDeclaration(attributeLists, modifiers, funcKeyword, explicitInterfaceSpecifier, identifier);
        }

        if (potentialOpenParenToken.IsKind(SyntaxKind.LessThanToken))
        {
            var typeParameterCheckpoint = CreateCheckpoint();
            _ = ParseTypeParameterList();
            var tokenAfterTypeParameters = PeekToken();
            typeParameterCheckpoint.Rewind();

            if (tokenAfterTypeParameters.IsKind(SyntaxKind.OpenParenToken))
            {
                return ParseMethodOrConstructorDeclaration(attributeLists, modifiers, funcKeyword, explicitInterfaceSpecifier, identifier);
            }
        }

        // Recover by parsing a method with a missing parameter list instead of throwing.
        return ParseMethodOrConstructorDeclaration(attributeLists, modifiers, funcKeyword, explicitInterfaceSpecifier, identifier);
    }

    private MemberDeclarationSyntax ParseMethodOrConstructorDeclaration(
        SyntaxList attributeLists,
        SyntaxList modifiers,
        SyntaxToken funcKeyword,
        ExplicitInterfaceSpecifierSyntax? explicitInterfaceSpecifier,
        SyntaxToken identifier)
    {
        TypeParameterListSyntax? typeParameterList = null;
        if (PeekToken().IsKind(SyntaxKind.LessThanToken))
        {
            typeParameterList = ParseTypeParameterList();
        }

        var functionType = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation();
        var parameterList = functionType is not null
            ? ParameterList(Token(SyntaxKind.None), List(Array.Empty<GreenNode>()), Token(SyntaxKind.None))
            : identifier.IsKind(SyntaxKind.InitKeyword)
            ? ParseParameterList(allowDiscardParameters: true)
            : new StatementSyntaxParser(this).ParseParameterList(allowDestructuringPatterns: true, allowDiscardParameters: true);

        var returnParameterAnnotation = new TypeAnnotationClauseSyntaxParser(this).ParseReturnTypeAnnotation();

        if (identifier.IsKind(SyntaxKind.InitKeyword))
        {
            // Report type annotation
            // ConstructorDeclaration
        }

        FunctionArgumentsClauseSyntax? argumentsBinding = null;
        if (functionType is not null && ConsumeToken(SyntaxKind.WithKeyword, out var withKeyword))
        {
            ConsumeTokenOrMissing(SyntaxKind.IdentifierToken, out var argumentName);
            argumentsBinding = FunctionArgumentsClause(withKeyword, argumentName);
        }

        var constraintClauses = new ConstrainClauseListParser(this).ParseConstraintClauseList();
        var clauses = new MacroInvocationSyntaxParser(this).ParseMethodClauses();

        var token = PeekToken();

        BlockStatementSyntax? body = null;
        ArrowExpressionClauseSyntax? expressionBody = null;

        if (token.IsKind(SyntaxKind.OpenBraceToken))
        {
            body = new StatementSyntaxParser(this).ParseBlockStatementSyntax();
        }
        else if (token.IsKind(SyntaxKind.FatArrowToken))
        {
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();
        }

        var terminatorToken = ConsumeMemberTerminator();

        if (expressionBody is not null)
        {
            return MethodDeclaration(attributeLists, modifiers, funcKeyword, explicitInterfaceSpecifier, identifier, typeParameterList, functionType, parameterList, returnParameterAnnotation, argumentsBinding, constraintClauses, clauses, null, expressionBody, terminatorToken);
        }
        else if (body is not null)
        {
            return MethodDeclaration(attributeLists, modifiers, funcKeyword, explicitInterfaceSpecifier, identifier, typeParameterList, functionType, parameterList, returnParameterAnnotation, argumentsBinding, constraintClauses, clauses, body, null, terminatorToken);
        }

        return MethodDeclaration(attributeLists, modifiers, funcKeyword, explicitInterfaceSpecifier, identifier, typeParameterList, functionType, parameterList, returnParameterAnnotation, argumentsBinding, constraintClauses, clauses, null, null, terminatorToken);
    }

    private (ExplicitInterfaceSpecifierSyntax? ExplicitInterfaceSpecifier, SyntaxToken Identifier) ParseMemberNameWithExplicitInterface()
    {
        if (ConsumeToken(SyntaxKind.SelfKeyword, out var selfToken))
            return (null, selfToken);

        if (PeekToken(1).Kind is SyntaxKind.DotToken or SyntaxKind.LessThanToken)
        {
            var checkpoint = CreateCheckpoint();
            var names = new NameSyntaxParser(this);
            NameSyntax qualifier = names.ParseUnqualifiedName();
            while (ConsumeToken(SyntaxKind.DotToken, out var dot))
            {
                // A generic segment belongs to the interface only if another dot follows.
                // Leave the final type parameter list for the method declaration parser.
                if (PeekToken(1).Kind is SyntaxKind.DotToken or SyntaxKind.LessThanToken)
                {
                    var segment = CreateCheckpoint();
                    var next = names.ParseUnqualifiedName();
                    if (PeekToken().IsKind(SyntaxKind.DotToken))
                    {
                        qualifier = QualifiedName(qualifier, dot, next);
                        continue;
                    }
                    segment.Rewind();
                }

                SyntaxToken member;
                if (ConsumeToken(SyntaxKind.SelfKeyword, out var qualifiedSelf))
                {
                    member = ToIdentifierToken(qualifiedSelf);
                    UpdateLastToken(member);
                }
                else
                {
                    member = CanTokenBeIdentifier(PeekToken()) ? ReadIdentifierToken() : MissingToken(SyntaxKind.IdentifierToken);
                }

                return (ExplicitInterfaceSpecifier(qualifier, dot, member), Token(SyntaxKind.None));
            }
            checkpoint.Rewind();
        }

        SyntaxToken identifier;
        if (CanTokenBeIdentifier(PeekToken()))
        {
            identifier = ReadIdentifierToken();
        }
        else if (!ConsumeToken(SyntaxKind.SelfKeyword, out identifier))
        {
            identifier = MissingToken(SyntaxKind.IdentifierToken);
        }

        return (null, identifier);
    }

    private EventDeclarationSyntax ParseEventDeclaration(SyntaxList attributeLists, SyntaxList modifiers)
    {
        var eventKeyword = ReadToken();
        var (explicitInterfaceSpecifier, identifier) = ParseMemberNameWithExplicitInterface();

        var typeAnnotation = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation()
            ?? CreateMissingTypeAnnotationClause();

        AccessorListSyntax? accessorList = null;
        if (PeekToken().IsKind(SyntaxKind.OpenBraceToken))
        {
            accessorList = ParseAccessorList();
        }

        var terminatorToken = ConsumeMemberTerminator();

        return EventDeclaration(
            attributeLists,
            modifiers,
            eventKeyword,
            explicitInterfaceSpecifier,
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

    private IndexerDeclarationSyntax ParseIndexerDeclaration(
        SyntaxList attributeLists,
        SyntaxList modifiers,
        SyntaxToken funcKeyword,
        ExplicitInterfaceSpecifierSyntax? explicitInterfaceSpecifier,
        SyntaxToken identifier)
    {
        var parameterList = ParseBracketedParameterList();

        var typeAnnotation = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation()
            ?? CreateMissingTypeAnnotationClause();

        var token = PeekToken();

        AccessorListSyntax? accessorList = null;
        if (token.IsKind(SyntaxKind.OpenBraceToken))
        {
            accessorList = ParseAccessorList();
        }
        else
        {
            // Handle skipped trivia

            //var lastToken = typeAnnotation.GetLastToken();
            //var newToken = token.WithTrailingTrivia();
            //typeAnnotation = (ArrowTypeClauseSyntax)typeAnnotation.ReplaceNode(lastToken, newToken);
        }

        ArrowExpressionClauseSyntax? expressionBody = null;
        if (PeekToken().IsKind(SyntaxKind.FatArrowToken))
            expressionBody = new ExpressionSyntaxParser(this).ParseArrowExpressionClause();

        var terminatorToken = ConsumeMemberTerminator();

        return IndexerDeclaration(attributeLists, modifiers, funcKeyword, explicitInterfaceSpecifier, identifier, parameterList, typeAnnotation, accessorList, expressionBody, null, terminatorToken);
    }

    private AccessorListSyntax ParseAccessorList()
    {
        var openBraceToken = ReadToken();

        List<GreenNode> accessorList = new List<GreenNode>();

        var restoreNewlinesAsTokens = TreatNewlinesAsTokens;
        SetTreatNewlinesAsTokens(false);

        while (true)
        {
            var t = PeekToken();

            if (t.IsKind(SyntaxKind.CloseBraceToken))
                break;

            if (t.IsKind(SyntaxKind.EndOfFileToken))
                break;

            var accessorStart = Position;

            var attributeLists = AttributeDeclarationParser.ParseAttributeLists(this);
            SyntaxList modifiers = SyntaxList.Empty;
            SyntaxToken modifier;

            while (true)
            {
                if (ConsumeToken(SyntaxKind.AsyncKeyword, out modifier) ||
                    ConsumeToken(SyntaxKind.PublicKeyword, out modifier) ||
                    ConsumeToken(SyntaxKind.PrivateKeyword, out modifier) ||
                    ConsumeToken(SyntaxKind.ProtectedKeyword, out modifier) ||
                    ConsumeToken(SyntaxKind.InternalKeyword, out modifier) ||
                    ConsumeToken(SyntaxKind.RefKeyword, out modifier) ||
                    ConsumeToken(SyntaxKind.OutKeyword, out modifier) ||
                    ConsumeToken(SyntaxKind.InKeyword, out modifier))
                {
                    modifiers = modifiers.Add(modifier);
                    continue;
                }

                break;
            }

            SyntaxToken name;

            if (!ConsumeToken(SyntaxKind.GetKeyword, out name) &&
                !ConsumeToken(SyntaxKind.SetKeyword, out name) &&
                !ConsumeToken(SyntaxKind.InitKeyword, out name) &&
                !ConsumeToken(SyntaxKind.AddKeyword, out name) &&
                !ConsumeToken(SyntaxKind.RemoveKeyword, out name))
            {
                name = MissingToken(SyntaxKind.GetKeyword);
            }

            var token = PeekToken();

            BlockStatementSyntax? body = null;
            ArrowExpressionClauseSyntax? expressionBody = null;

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
                terminatorToken = ConsumeMemberTerminator();
            }

            SetTreatNewlinesAsTokens(false);

            var accessorKind = name.Kind switch
            {
                SyntaxKind.GetKeyword => SyntaxKind.GetAccessorDeclaration,
                SyntaxKind.SetKeyword => SyntaxKind.SetAccessorDeclaration,
                SyntaxKind.InitKeyword => SyntaxKind.InitAccessorDeclaration,
                SyntaxKind.AddKeyword => SyntaxKind.AddAccessorDeclaration,
                SyntaxKind.RemoveKeyword => SyntaxKind.RemoveAccessorDeclaration,
                _ => SyntaxKind.GetAccessorDeclaration,
            };

            if (expressionBody is not null)
            {
                accessorList.Add(AccessorDeclaration(accessorKind, attributeLists, modifiers, name, null, expressionBody, terminatorToken));
            }
            else if (body is not null)
            {
                accessorList.Add(AccessorDeclaration(accessorKind, attributeLists, modifiers, name, body, null, terminatorToken));
            }
            else
            {
                accessorList.Add(AccessorDeclaration(accessorKind, attributeLists, modifiers, name, null, null, terminatorToken));
            }

            if (Position == accessorStart)
            {
                var current = PeekToken();

                if (current.IsKind(SyntaxKind.CloseBraceToken) || current.IsKind(SyntaxKind.EndOfFileToken))
                    break;

                var span = GetSpanOfPeekedToken();
                var skipped = CreateSkippedToken([ReadToken()], span);
                var accessor = (AccessorDeclarationSyntax)accessorList[accessorList.Count - 1];
                var keyword = accessor.Keyword.WithLeadingTrivia(
                    skipped.LeadingTrivia.AddRange(accessor.Keyword.LeadingTrivia));
                accessorList[accessorList.Count - 1] = accessor.Update(accessor.Kind,
                    accessor.AttributeLists, accessor.Modifiers, keyword, accessor.Body,
                    accessor.ExpressionBody, accessor.TerminatorToken);
            }
        }

        ConsumeTokenOrMissing(SyntaxKind.CloseBraceToken, out var closeBraceToken);

        SetTreatNewlinesAsTokens(restoreNewlinesAsTokens);

        return AccessorList(openBraceToken, List(accessorList.ToArray()), closeBraceToken);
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
            or SyntaxKind.InitKeyword
            or SyntaxKind.AddKeyword
            or SyntaxKind.RemoveKeyword;
    }

    public ParameterListSyntax ParseParameterList(
        SyntaxToken? openParenToken = null,
        bool allowAccessModifiers = false,
        bool allowUnnamedTypes = false,
        bool allowDiscardParameters = false)
    {
        var openParenTokenValue = openParenToken ?? ReadToken();

        List<GreenNode> parameterList = new List<GreenNode>();

        var parsedParameters = 0;
        var restoreNewlinesAsTokens = TreatNewlinesAsTokens;
        SetTreatNewlinesAsTokens(false);

        SyntaxToken closeParenToken;

        try
        {
            while (true)
            {
                var t = PeekToken();

                if (parsedParameters > 0)
                {
                    if (TryConsumeImplicitSeparator(SyntaxKind.CloseParenToken, out var separatorToken))
                    {
                        parameterList.Add(separatorToken);
                    }
                    else if (!PeekToken().IsKind(SyntaxKind.CloseParenToken) &&
                             !PeekToken().IsKind(SyntaxKind.EndOfFileToken))
                    {
                        parameterList.Add(MissingToken(SyntaxKind.CommaToken));
                        AddDiagnostic(
                            DiagnosticInfo.Create(
                                CompilerDiagnostics.CharacterExpected,
                                GetSpanOfPeekedToken(),
                                ","));
                    }

                    t = PeekToken();
                }

                while (IsNewLineLike(t))
                {
                    ReadToken();
                    t = PeekToken();
                }

                if (t.IsKind(SyntaxKind.EndOfFileToken) ||
                    t.IsKind(SyntaxKind.CloseParenToken) ||
                    IsParameterListRecoveryBoundary(t))
                {
                    break;
                }

                var parameterStart = Position;
                var attributeLists = AttributeDeclarationParser.ParseAttributeLists(this);

                var accessibilityKeyword = Token(SyntaxKind.None);
                if (allowAccessModifiers &&
                    PeekToken().Kind is SyntaxKind.PublicKeyword or SyntaxKind.PrivateKeyword or SyntaxKind.ProtectedKeyword or SyntaxKind.InternalKeyword)
                {
                    accessibilityKeyword = ReadToken();
                }

                var scopedKeyword = Token(SyntaxKind.None);
                if (PeekToken().Kind == SyntaxKind.ScopedKeyword)
                    scopedKeyword = ReadToken();

                var refKindKeyword = Token(SyntaxKind.None);
                if (PeekToken().Kind is SyntaxKind.RefKeyword or SyntaxKind.OutKeyword or SyntaxKind.InKeyword)
                    refKindKeyword = ReadToken();

                var varParamsKeyword = Token(SyntaxKind.None);
                if (PeekToken().Kind == SyntaxKind.ParamsKeyword)
                    varParamsKeyword = ReadToken();

                var bindingKeyword = Token(SyntaxKind.None);
                if (PeekToken().Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword or SyntaxKind.ConstKeyword)
                    bindingKeyword = ReadToken();

                SyntaxToken name;
                TypeAnnotationClauseSyntax? typeAnnotation;
                var hasExplicitName = CanTokenBeIdentifier(PeekToken()) &&
                    PeekToken(1).IsKind(SyntaxKind.ColonToken);

                if (allowDiscardParameters && PeekToken().IsKind(SyntaxKind.UnderscoreToken))
                {
                    name = ReadToken();
                    typeAnnotation = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation();
                }
                else if (allowUnnamedTypes && !hasExplicitName)
                {
                    name = MissingToken(SyntaxKind.IdentifierToken);
                    var type = new NameSyntaxParser(this).ParseTypeName();
                    typeAnnotation = TypeAnnotationClause(MissingToken(SyntaxKind.ColonToken), type);
                }
                else if (CanTokenBeIdentifier(PeekToken()))
                {
                    name = ReadIdentifierToken();
                    typeAnnotation = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation();
                }
                else
                {
                    name = ExpectToken(SyntaxKind.IdentifierToken);
                    typeAnnotation = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation();
                }
                var dotDotDotToken = Token(SyntaxKind.None);
                if (PeekToken().Kind is SyntaxKind.DotDotDotToken)
                    dotDotDotToken = ReadToken();

                EqualsValueClauseSyntax? defaultValue = null;
                if (IsNextToken(SyntaxKind.EqualsToken, out _))
                {
                    defaultValue = new EqualsValueClauseSyntaxParser(this).Parse();
                }

                if (Position == parameterStart)
                {
                    var current = PeekToken();
                    var tokenText = string.IsNullOrEmpty(current.Text)
                        ? current.Kind.ToString()
                        : current.Text;

                    AddDiagnostic(
                        DiagnosticInfo.Create(
                            CompilerDiagnostics.UnexpectedTokenInIncompleteSyntax,
                            GetSpanOfPeekedToken(),
                            tokenText));

                    if (current.IsKind(SyntaxKind.CloseParenToken) || current.IsKind(SyntaxKind.EndOfFileToken))
                        break;

                    // Preserve the parameter slot after its separator, including skipped text.
                    var skipped = new SyntaxTrivia(new SkippedTokensTrivia(new SyntaxList([ReadToken()])));
                    name = name.WithLeadingTrivia(name.LeadingTrivia.Add(skipped));
                }

                parameterList.Add(Parameter(attributeLists, Token(SyntaxKind.None), accessibilityKeyword, scopedKeyword, refKindKeyword, varParamsKeyword, bindingKeyword, name, null, typeAnnotation, dotDotDotToken, defaultValue));
                parsedParameters++;
            }

            ConsumeTokenOrMissing(SyntaxKind.CloseParenToken, out closeParenToken);
        }
        finally
        {
            SetTreatNewlinesAsTokens(restoreNewlinesAsTokens);
        }

        if (closeParenToken.IsMissing)
        {
            AddDiagnostic(
                DiagnosticInfo.Create(
                    CompilerDiagnostics.CharacterExpected,
                    GetSpanOfLastToken(),
                    ")"));
        }

        return ParameterList(openParenTokenValue, List(parameterList.ToArray()), closeParenToken);
    }

    private FieldDeclarationSyntax ParseFieldDeclarationSyntax(SyntaxList attributeLists, SyntaxList modifiers)
    {
        var fieldKeyword = ReadToken();
        var declaration = ParseFieldLikeVariableDeclaration(MissingToken(fieldKeyword.Kind));

        SetTreatNewlinesAsTokens(true);

        var terminatorToken = ConsumeMemberTerminator();

        return FieldDeclaration(attributeLists, modifiers, fieldKeyword, declaration, terminatorToken);
    }

    public ConstDeclarationSyntax ParseConstDeclaration(SyntaxList attributeLists, SyntaxList modifiers)
    {
        var constKeyword = ReadToken();
        var declaration = ParseFieldLikeVariableDeclaration(MissingToken(constKeyword.Kind));

        SetTreatNewlinesAsTokens(true);

        var terminatorToken = ConsumeMemberTerminator();

        return ConstDeclaration(attributeLists, modifiers, constKeyword, declaration, terminatorToken);
    }

    private VariableDeclarationSyntax ParseFieldLikeVariableDeclaration(SyntaxToken bindingKeyword)
    {
        SyntaxToken identifier;

        if (CanTokenBeIdentifier(PeekToken()))
        {
            identifier = ReadIdentifierToken();
        }
        else
        {
            identifier = ExpectToken(SyntaxKind.IdentifierToken);
        }

        EqualsValueClauseSyntax? initializer = null;

        var typeAnnotation = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation();

        if (IsNextToken(SyntaxKind.EqualsToken, out var _))
        {
            initializer = new EqualsValueClauseSyntaxParser(this).Parse();
        }

        var declarators = new SyntaxList(
            [VariableDeclarator(identifier, typeAnnotation, initializer)]);

        return new VariableDeclarationSyntax(Token(SyntaxKind.None), bindingKeyword, declarators);
    }

    private BasePropertyDeclarationSyntax ParsePropertyBindingDeclaration(SyntaxList attributeLists, SyntaxList modifiers)
    {
        var bindingKeyword = ReadToken();

        // Support explicit interface specifiers and indexers written as:
        //   val IFoo.Bar: int { get; }
        //   var IFoo.self[...]: int { get; set; }
        //   val self[...]: int { get; }
        // ParseMemberNameWithExplicitInterface handles both identifiers and the `self` keyword.
        var (explicitInterfaceSpecifier, identifier) = ParseMemberNameWithExplicitInterface();

        var potentialOpenBracketToken = PeekToken();

        if (potentialOpenBracketToken.IsKind(SyntaxKind.OpenBracketToken))
        {
            return ParseIndexerDeclaration(attributeLists, modifiers, bindingKeyword, explicitInterfaceSpecifier, identifier);
        }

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

        var terminatorToken = ConsumeMemberTerminator();
        return PropertyDeclaration(attributeLists, modifiers, bindingKeyword, explicitInterfaceSpecifier, identifier, typeAnnotation, accessorList, expressionBody, initializer, terminatorToken);
    }

    public DelegateDeclarationSyntax ParseDelegateDeclaration(SyntaxList attributeLists, SyntaxList modifiers)
    {
        var delegateKeyword = ReadToken();

        if (!ConsumeTokenOrMissing(SyntaxKind.IdentifierToken, out var identifier))
        {
            AddDiagnostic(
                DiagnosticInfo.Create(
                    CompilerDiagnostics.IdentifierExpected,
                    GetEndOfLastToken()));
        }

        TypeParameterListSyntax? typeParameterList = null;
        if (PeekToken().IsKind(SyntaxKind.LessThanToken))
        {
            typeParameterList = ParseTypeParameterList();
        }

        var parameterList = ParseParameterList();

        ArrowTypeClauseSyntax? returnType = null;
        if (PeekToken().IsKind(SyntaxKind.ArrowToken))
        {
            returnType = new TypeAnnotationClauseSyntaxParser(this).ParseReturnTypeAnnotation();
        }

        SyntaxList constraintClauses = SyntaxList.Empty;
        while (PeekToken().IsKind(SyntaxKind.WhereKeyword))
        {
            constraintClauses = new ConstrainClauseListParser(this).ParseConstraintClauseList();
        }

        var terminatorToken = ConsumeMemberTerminator();

        return DelegateDeclaration(
            attributeLists,
            modifiers,
            delegateKeyword,
            identifier,
            typeParameterList,
            parameterList,
            returnType,
            constraintClauses,
            terminatorToken);
    }

    public BracketedParameterListSyntax ParseBracketedParameterList()
    {
        var openBracketToken = ReadToken();

        List<GreenNode> parameterList = new List<GreenNode>();

        var parsedParameters = 0;
        var restoreNewlinesAsTokens = TreatNewlinesAsTokens;
        SetTreatNewlinesAsTokens(false);

        SyntaxToken closeBracketToken;

        try
        {
            while (true)
            {
                var t = PeekToken();

                if (parsedParameters > 0)
                {
                    if (TryConsumeImplicitSeparator(SyntaxKind.CloseBracketToken, out var separatorToken))
                    {
                        parameterList.Add(separatorToken);
                    }
                    else if (!PeekToken().IsKind(SyntaxKind.CloseBracketToken) &&
                             !PeekToken().IsKind(SyntaxKind.EndOfFileToken))
                    {
                        parameterList.Add(MissingToken(SyntaxKind.CommaToken));
                        AddDiagnostic(
                            DiagnosticInfo.Create(
                                CompilerDiagnostics.CharacterExpected,
                                GetSpanOfPeekedToken(),
                                ","));
                    }

                    t = PeekToken();
                }

                while (IsNewLineLike(t))
                {
                    ReadToken();
                    t = PeekToken();
                }

                if (t.IsKind(SyntaxKind.EndOfFileToken) ||
                    t.IsKind(SyntaxKind.CloseBracketToken))
                {
                    break;
                }

                var parameterStart = Position;
                var attributeLists = AttributeDeclarationParser.ParseAttributeLists(this);

                var scopedKeyword = Token(SyntaxKind.None);
                if (PeekToken().Kind == SyntaxKind.ScopedKeyword)
                    scopedKeyword = ReadToken();

                var refKindKeyword = Token(SyntaxKind.None);
                if (PeekToken().Kind is SyntaxKind.RefKeyword or SyntaxKind.OutKeyword or SyntaxKind.InKeyword)
                    refKindKeyword = ReadToken();

                var varParamsKeyword = Token(SyntaxKind.None);
                if (PeekToken().Kind == SyntaxKind.ParamsKeyword)
                    varParamsKeyword = ReadToken();

                var bindingKeyword = Token(SyntaxKind.None);
                if (PeekToken().Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword or SyntaxKind.ConstKeyword)
                    bindingKeyword = ReadToken();

                SyntaxToken name;
                if (CanTokenBeIdentifier(PeekToken()))
                {
                    name = ReadIdentifierToken();
                }
                else
                {
                    name = ExpectToken(SyntaxKind.IdentifierToken);
                }

                var typeAnnotation = new TypeAnnotationClauseSyntaxParser(this).ParseTypeAnnotation();
                var dotDotDotToken = Token(SyntaxKind.None);
                if (PeekToken().Kind is SyntaxKind.DotDotDotToken)
                    dotDotDotToken = ReadToken();

                EqualsValueClauseSyntax? defaultValue = null;
                if (IsNextToken(SyntaxKind.EqualsToken, out _))
                {
                    defaultValue = new EqualsValueClauseSyntaxParser(this).Parse();
                }

                if (Position == parameterStart)
                {
                    var current = PeekToken();
                    var tokenText = string.IsNullOrEmpty(current.Text)
                        ? current.Kind.ToString()
                        : current.Text;

                    AddDiagnostic(
                        DiagnosticInfo.Create(
                            CompilerDiagnostics.UnexpectedTokenInIncompleteSyntax,
                            GetSpanOfPeekedToken(),
                            tokenText));

                    if (current.IsKind(SyntaxKind.CloseBracketToken) || current.IsKind(SyntaxKind.EndOfFileToken))
                        break;

                    // Preserve the parameter slot after its separator, including skipped text.
                    var skipped = new SyntaxTrivia(new SkippedTokensTrivia(new SyntaxList([ReadToken()])));
                    name = name.WithLeadingTrivia(name.LeadingTrivia.Add(skipped));
                }

                parameterList.Add(Parameter(attributeLists, Token(SyntaxKind.None), Token(SyntaxKind.None), scopedKeyword, refKindKeyword, varParamsKeyword, bindingKeyword, name, null, typeAnnotation, dotDotDotToken, defaultValue));
                parsedParameters++;
            }

            ConsumeTokenOrMissing(SyntaxKind.CloseBracketToken, out closeBracketToken);
        }
        finally
        {
            SetTreatNewlinesAsTokens(restoreNewlinesAsTokens);
        }

        if (closeBracketToken.IsMissing)
        {
            AddDiagnostic(
                DiagnosticInfo.Create(
                    CompilerDiagnostics.CharacterExpected,
                    GetSpanOfLastToken(),
                    "]"));
        }

        return BracketedParameterList(openBracketToken, List(parameterList.ToArray()), closeBracketToken);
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

    private SyntaxToken ConsumeMemberTerminator()
    {
        TryConsumeTerminator(out var terminatorToken);

        var current = PeekToken();

        if (terminatorToken.IsKind(SyntaxKind.SemicolonToken))
        {
            return terminatorToken;
        }

        if (!terminatorToken.IsKind(SyntaxKind.None))
            return terminatorToken;

        if (current.IsKind(SyntaxKind.EndOfFileToken) || current.IsKind(SyntaxKind.CloseBraceToken))
            return terminatorToken;

        if (IsPossibleTypeMemberStart(current) && !HasLineBreakBeforePeekToken())
        {
            AddDiagnostic(
                DiagnosticInfo.Create(
                    CompilerDiagnostics.ExpectedNewLineBetweenDeclarations,
                    GetInsertionSpanBeforePeekedToken()));
        }

        return terminatorToken;
    }

    private static bool IsNewLineLike(SyntaxToken token)
    {
        return token.Kind is SyntaxKind.LineFeedToken or
            SyntaxKind.CarriageReturnToken or
            SyntaxKind.CarriageReturnLineFeedToken;
    }

    private bool TryConsumeImplicitSeparator(SyntaxKind closingKind, out SyntaxToken separatorToken)
    {
        var current = PeekToken();

        if (current.IsKind(SyntaxKind.CommaToken))
        {
            separatorToken = ReadToken();
            return true;
        }

        if (HasLineBreakBeforePeekToken())
        {
            separatorToken = Token(SyntaxKind.None);
            return true;
        }

        if (current.IsKind(closingKind) || current.IsKind(SyntaxKind.EndOfFileToken))
        {
            separatorToken = Token(SyntaxKind.None);
            return false;
        }

        separatorToken = Token(SyntaxKind.None);
        return false;
    }
}
