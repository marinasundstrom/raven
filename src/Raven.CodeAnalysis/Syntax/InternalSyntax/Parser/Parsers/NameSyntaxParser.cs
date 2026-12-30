namespace Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using System;
using System.Collections.Generic;

using static Raven.CodeAnalysis.Syntax.InternalSyntax.SyntaxFactory;

internal class NameSyntaxParser : SyntaxParser
{
    private readonly bool _allowOmittedTypeArguments;

    public NameSyntaxParser(ParseContext parent, bool allowOmittedTypeArguments = false) : base(parent)
    {
        _allowOmittedTypeArguments = allowOmittedTypeArguments;
    }


    public NameSyntax ParseName()
    {
        NameSyntax left = ParseUnqualifiedName();

        while (ConsumeToken(SyntaxKind.DotToken, out var dotToken))
        {
            left = QualifiedName(left, dotToken, ParseUnqualifiedName());
        }

        return left;
    }

    public TypeSyntax ParseTypeName()
    {
        var first = ParseIntersectionType();

        if (!PeekToken().IsKind(SyntaxKind.BarToken))
            return first;

        SyntaxList types = SyntaxList.Empty;
        types = types.Add(first);

        while (ConsumeToken(SyntaxKind.BarToken, out var barToken))
        {
            types = types.Add(barToken);
            types = types.Add(ParseIntersectionType());
        }

        return UnionType(types);
    }

    private TypeSyntax ParseIntersectionType()
    {
        var first = ParseTypeNameElement(allowImplicitFunctionTypeRecovery: true);
        if (!PeekToken().IsKind(SyntaxKind.AmpersandToken))
            return first;

        var types = SyntaxList.Empty.Add(first);
        while (ConsumeToken(SyntaxKind.AmpersandToken, out var ampersandToken))
        {
            types = types.Add(ampersandToken);
            var type = ParseTypeNameElement(allowImplicitFunctionTypeRecovery: true);
            if (type.IsMissing)
            {
                AddDiagnostic(DiagnosticInfo.Create(
                    CompilerDiagnostics.IdentifierExpected, GetSpanOfPeekedToken()));
            }

            types = types.Add(type);
        }

        return IntersectionType(types);
    }

    public TypeSyntax ParseTypeNameWithoutFunctionRecovery()
    {
        return ParseTypeNameElement(allowImplicitFunctionTypeRecovery: false);
    }

    public TypeSyntax ParseStackAllocElementType()
    {
        return ParseTypeNameElement(allowImplicitFunctionTypeRecovery: false, parseArraySuffix: false);
    }

    private TypeSyntax ParseTypeNameElement(bool allowImplicitFunctionTypeRecovery)
        => ParseTypeNameElement(allowImplicitFunctionTypeRecovery, parseArraySuffix: true);

    private TypeSyntax ParseTypeNameElement(bool allowImplicitFunctionTypeRecovery, bool parseArraySuffix)
    {
        if (ConsumeToken(SyntaxKind.AmpersandToken, out var ampToken))
        {
            var elementType = ParseTypeName();
            return ByRefType(ampToken, elementType);
        }

        if (ConsumeToken(SyntaxKind.StarToken, out var starToken))
        {
            var elementType = ParseTypeName();
            return PointerType(starToken, elementType);
        }

        var parameterStart = Position;
        TypeSyntax name;

        if (PeekToken().IsKind(SyntaxKind.OpenParenToken))
        {
            if (PeekToken(1).IsKind(SyntaxKind.CloseParenToken))
            {
                var open = ReadToken();
                var close = ReadToken();
                name = UnitType(open, close);
            }
            else
            {
                name = ParseTupleType();
            }
        }
        else if (PeekToken().Kind == SyntaxKind.LessThanToken && PeekToken(2).Kind == SyntaxKind.AsKeyword)
        {
            var open = ReadToken();
            ConsumeTokenOrMissing(SyntaxKind.IdentifierToken, out var receiver);
            var asKeyword = ReadToken();
            var owner = ParseName();
            ConsumeTokenOrMissing(SyntaxKind.GreaterThanToken, out var close);
            name = QualifiedProjectionReceiver(open, IdentifierName(receiver), asKeyword, owner, close);
        }
        else
        {
            name = ParseNameCore();
        }

        if (PeekToken().Kind == SyntaxKind.ColonToken && PeekToken(1).Kind == SyntaxKind.ColonToken)
        {
            var first = ReadToken();
            var second = ReadToken();
            ConsumeTokenOrMissing(SyntaxKind.IdentifierToken, out var member);
            name = AssociatedType(name, first, second, member);
        }

        while (true)
        {
            var startPosition = Position;

            if (parseArraySuffix && CanParseArraySuffix())
                name = ParseArrayTypeSuffix(name);

            if (ConsumeToken(SyntaxKind.QuestionToken, out var questionToken))
                name = NullableType(name, questionToken);

            if (Position == startPosition)
                break;
        }

        if (allowImplicitFunctionTypeRecovery && ConsumeToken(SyntaxKind.ArrowToken, out var arrowToken))
        {
            var returnType = new NameSyntaxParser(this).ParseTypeName();
            name = CreateImplicitFunctionType(name, arrowToken, returnType, parameterStart);
        }

        return name;
    }

    private FunctionTypeSyntax CreateImplicitFunctionType(TypeSyntax candidateParameter, SyntaxToken arrowToken, TypeSyntax returnType, int parameterStart)
    {
        if (candidateParameter is UnitTypeSyntax unitType)
        {
            var parameterList = FunctionTypeParameterList(unitType.OpenParenToken, SyntaxList.Empty, unitType.CloseParenToken);
            return FunctionType(null, parameterList, arrowToken, returnType);
        }

        if (candidateParameter is TupleTypeSyntax tupleType)
        {
            var parameters = new List<GreenNode>();
            var openParen = tupleType.OpenParenToken;
            var elementStart = parameterStart + openParen.FullWidth;

            for (var i = 0; i < tupleType.Elements.SlotCount; i++)
            {
                var element = tupleType.Elements[i];
                switch (element)
                {
                    case TupleElementSyntax tupleElement:
                        if (tupleElement.NameColon is { } nameColon)
                        {
                            var identifier = nameColon.Name.GetFirstToken()!;
                            AddDiagnostic(DiagnosticInfo.Create(CompilerDiagnostics.UnexpectedTokenInIncompleteSyntax,
                                GetActualTextSpan(elementStart, nameColon), identifier.Text));
                            var skipped = new SyntaxTrivia(new SkippedTokensTrivia(new SyntaxList([identifier, nameColon.ColonToken])));
                            if (parameters.Count == 0)
                                openParen = openParen.WithTrailingTrivia(openParen.TrailingTrivia.Add(skipped));
                            else if (parameters[^1] is SyntaxToken separator)
                                parameters[^1] = separator.WithTrailingTrivia(separator.TrailingTrivia.Add(skipped));
                        }
                        parameters.Add(tupleElement.Type);
                        break;
                    case SyntaxToken commaToken when commaToken.Kind == SyntaxKind.CommaToken:
                        parameters.Add(commaToken);
                        break;
                }
                elementStart += element?.FullWidth ?? 0;
            }

            var parameterList = FunctionTypeParameterList(openParen, List(parameters.ToArray()), tupleType.CloseParenToken);
            return FunctionType(null, parameterList, arrowToken, returnType);
        }

        return FunctionType(candidateParameter, null, arrowToken, returnType);
    }

    private TypeSyntax ParseNameCore()
    {
        var peek = PeekToken();
        if (peek.IsKind(SyntaxKind.NullKeyword))
        {
            ReadToken();
            return NullType(peek);
        }

        if (IsPredefinedTypeKeyword(peek))
        {
            ReadToken();

            TypeSyntax type = PredefinedType(peek);

            if (ConsumeToken(SyntaxKind.QuestionToken, out var qToken))
            {
                type = NullableType(type, qToken);
            }

            return type;
        }

        TypeSyntax left = ParseUnqualifiedName();

        while (ConsumeToken(SyntaxKind.DotToken, out var dotToken))
        {
            left = QualifiedName((NameSyntax)left, dotToken, ParseUnqualifiedName());
        }

        return left;
    }

    private bool CanParseArraySuffix()
        => PeekToken().IsKind(SyntaxKind.OpenBracketToken) &&
            (!HasLineBreakBeforePeekToken() || PeekToken(1).Kind is
                SyntaxKind.CloseBracketToken or SyntaxKind.CommaToken or SyntaxKind.NumericLiteralToken);

    private TypeSyntax ParseArrayTypeSuffix(TypeSyntax elementType)
    {
        if (!PeekToken().IsKind(SyntaxKind.OpenBracketToken))
        {
            return elementType;
        }

        var rankSpecifiers = new List<GreenNode>();

        while (CanParseArraySuffix())
        {
            var rankSpecifier = ParseArrayRankSpecifier();

            rankSpecifiers.Add(rankSpecifier);

            if (rankSpecifier.CloseBracketToken.IsMissing)
            {
                // Recovery: keep the consumed '[' and missing ']' so the parser
                // makes forward progress on malformed inputs.
                break;
            }
        }

        if (rankSpecifiers.Count == 0)
            return elementType;

        return ArrayType(elementType, List(rankSpecifiers.ToArray()));
    }

    private ArrayRankSpecifierSyntax ParseArrayRankSpecifier()
    {
        var openBracket = ReadToken();
        SyntaxToken sizeToken = MissingToken(SyntaxKind.NumericLiteralToken);
        SyntaxList commas = SyntaxList.Empty;

        if (PeekToken().IsKind(SyntaxKind.NumericLiteralToken))
            sizeToken = ReadToken();

        while (ConsumeToken(SyntaxKind.CommaToken, out var commaToken))
        {
            commas = commas.Add(commaToken);
        }

        ConsumeTokenOrMissing(SyntaxKind.CloseBracketToken, out var closeBracket);

        return ArrayRankSpecifier(openBracket, sizeToken, commas, closeBracket);
    }

    public UnqualifiedNameSyntax ParseUnqualifiedName()
    {
        var name = PeekToken();

        if (name.IsKind(SyntaxKind.StarToken))
        {
            ReadToken();
            return WildcardName(name);
        }

        if (!IsIdentifierToken(name)
            && HasLeadingEndOfLineTrivia(name))
        {
            AddDiagnostic(DiagnosticInfo.Create(CompilerDiagnostics.IdentifierExpected, GetInsertionSpanBeforePeekedToken()));
            return IdentifierName(
                MissingToken(SyntaxKind.IdentifierToken));
        }

        if (CanTokenBeIdentifier(name))
        {
            name = ReadToken();
            if (name.Kind != SyntaxKind.IdentifierToken)
            {
                name = ToIdentifierToken(name);
                UpdateLastToken(name);
            }

            // In Box<<T as Contract>::Item> the two opening brackets
            // belong to different type constructs.
            if (PeekToken().Kind == SyntaxKind.LessThanLessThanToken && PeekToken(2).Kind == SyntaxKind.AsKeyword)
                TrySplitLeadingLookaheadToken(SyntaxKind.LessThanLessThanToken, SyntaxKind.LessThanToken, "<",
                    SyntaxKind.LessThanToken, "<");

            if (
                PeekToken().IsKind(SyntaxKind.LessThanToken) &&
                LooksLikeTypeArgumentList())
            {
                var typeArgList = ParseTypeArgumentList();
                return GenericName(name, typeArgList);
            }
        }
        else
        {
            name = MissingToken(SyntaxKind.IdentifierToken);
        }

        return IdentifierName(name);
    }

    public SimpleNameSyntax ParseSimpleName()
    {
        var name = ParseUnqualifiedName();
        if (name is WildcardNameSyntax)
        {
            return IdentifierName(MissingToken(SyntaxKind.IdentifierToken));
        }

        return (SimpleNameSyntax)name;
    }

    private TypeArgumentListSyntax ParseTypeArgumentList()
    {
        var lessThanToken = ReadToken();

        List<GreenNode> argumentList = new List<GreenNode>();

        var parsedArguments = 0;
        var restoreNewlinesAsTokens = TreatNewlinesAsTokens;
        SetTreatNewlinesAsTokens(false);

        SyntaxToken greaterThanToken;

        try
        {
            while (true)
            {
                var argumentStart = Position;
                var t = PeekToken();

                if (_allowOmittedTypeArguments &&
                    parsedArguments == 0 &&
                    t.IsKind(SyntaxKind.CommaToken))
                {
                    argumentList.Add(TypeArgument(IdentifierName(MissingToken(SyntaxKind.IdentifierToken))));
                    parsedArguments++;
                    continue;
                }

                if (parsedArguments > 0)
                {
                    if (TryConsumeTypeArgumentSeparator(out var separatorToken, out var hadExplicitComma))
                    {
                        argumentList.Add(separatorToken);
                        t = PeekToken();

                        while (IsNewLineLike(t))
                        {
                            ReadToken();
                            t = PeekToken();
                        }

                        if (hadExplicitComma &&
                            _allowOmittedTypeArguments &&
                            (t.IsKind(SyntaxKind.CommaToken) ||
                             SyntaxFacts.LeadingGreaterThanCount(t.Kind) > 0 ||
                             t.IsKind(SyntaxKind.EndOfFileToken)))
                        {
                            argumentList.Add(TypeArgument(IdentifierName(MissingToken(SyntaxKind.IdentifierToken))));
                            parsedArguments++;
                            continue;
                        }
                    }
                    else if (SyntaxFacts.LeadingGreaterThanCount(PeekToken().Kind) == 0 &&
                             !PeekToken().IsKind(SyntaxKind.EndOfFileToken))
                    {
                        argumentList.Add(MissingToken(SyntaxKind.CommaToken));
                        AddDiagnostic(
                            DiagnosticInfo.Create(
                                CompilerDiagnostics.CharacterExpected,
                                GetSpanOfPeekedToken(),
                                ","));
                    }
                }

                while (IsNewLineLike(t))
                {
                    ReadToken();
                    t = PeekToken();
                }

                if (t.IsKind(SyntaxKind.EndOfFileToken) ||
                    SyntaxFacts.LeadingGreaterThanCount(t.Kind) > 0)
                {
                    break;
                }

                var typeName = new NameSyntaxParser(this).ParseTypeName();
                if (typeName is null or { IsMissing: true })
                {
                    AddDiagnostic(
                        DiagnosticInfo.Create(
                            CompilerDiagnostics.IdentifierExpected,
                            GetSpanOfPeekedToken()));
                    typeName = IdentifierName(MissingToken(SyntaxKind.IdentifierToken));
                }

                if (Position == argumentStart)
                {
                    var token = PeekToken();
                    var tokenText = string.IsNullOrEmpty(token.Text)
                        ? token.Kind.ToString()
                        : token.Text;

                    AddDiagnostic(
                        DiagnosticInfo.Create(
                            CompilerDiagnostics.UnexpectedTokenInIncompleteSyntax,
                            GetSpanOfPeekedToken(),
                            tokenText));

                    if (SyntaxFacts.LeadingGreaterThanCount(token.Kind) > 0 ||
                        token.IsKind(SyntaxKind.EndOfFileToken))
                        break;

                    ReadToken();
                    continue;
                }

                argumentList.Add(TypeArgument(typeName));
                parsedArguments++;
            }

            if (!ConsumeToken(SyntaxKind.GreaterThanToken, out greaterThanToken))
            {
                var remainder = PeekToken().Kind switch
                {
                    SyntaxKind.GreaterThanOrEqualsToken => SyntaxKind.EqualsToken,
                    SyntaxKind.GreaterThanGreaterThanToken => SyntaxKind.GreaterThanToken,
                    SyntaxKind.GreaterThanGreaterThanEqualsToken => SyntaxKind.GreaterThanOrEqualsToken,
                    SyntaxKind.GreaterThanGreaterThanGreaterThanToken => SyntaxKind.GreaterThanGreaterThanToken,
                    SyntaxKind.GreaterThanGreaterThanGreaterThanEqualsToken => SyntaxKind.GreaterThanGreaterThanEqualsToken,
                    _ => SyntaxKind.None,
                };
                if (remainder != SyntaxKind.None && TrySplitLeadingLookaheadToken(
                    PeekToken().Kind, SyntaxKind.GreaterThanToken, ">",
                    remainder, SyntaxFacts.GetSyntaxTokenText(remainder)!))
                {
                    ConsumeTokenOrMissing(SyntaxKind.GreaterThanToken, out greaterThanToken);
                }
                else
                {
                    greaterThanToken = MissingToken(SyntaxKind.GreaterThanToken);
                }
            }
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

        return TypeArgumentList(lessThanToken, List(argumentList.ToArray()), greaterThanToken);
    }

    private static bool IsNewLineLike(SyntaxToken token)
    {
        return token.Kind is SyntaxKind.LineFeedToken or
            SyntaxKind.CarriageReturnToken or
            SyntaxKind.CarriageReturnLineFeedToken;
    }

    private bool TryConsumeTypeArgumentSeparator(out SyntaxToken separatorToken, out bool hadExplicitComma)
    {
        var current = PeekToken();

        if (current.IsKind(SyntaxKind.CommaToken))
        {
            hadExplicitComma = true;
            separatorToken = ReadToken();
            return true;
        }

        hadExplicitComma = false;

        if (HasLineBreakBeforePeekToken())
        {
            separatorToken = Token(SyntaxKind.None);
            return true;
        }

        if (SyntaxFacts.LeadingGreaterThanCount(current.Kind) > 0 ||
            current.IsKind(SyntaxKind.EndOfFileToken))
        {
            separatorToken = Token(SyntaxKind.None);
            return false;
        }

        separatorToken = Token(SyntaxKind.None);
        return false;
    }

    private TypeSyntax ParseTupleType()
    {
        var openParenToken = ReadToken();

        List<GreenNode> elements = new List<GreenNode>();
        var tupleElementCount = 0;
        var hasNamedElement = false;
        var hasTrailingComma = false;
        TypeSyntax? singleElementType = null;

        while (true)
        {
            var t = PeekToken();

            if (t.IsKind(SyntaxKind.CloseParenToken))
                break;

            NameColonSyntax? nameColon = null;

            if (PeekToken(1).IsKind(SyntaxKind.ColonToken) && !PeekToken(2).IsKind(SyntaxKind.ColonToken) && CanTokenBeIdentifier(PeekToken()))
            {
                hasNamedElement = true;
                var name = ReadToken();
                if (name.Kind != SyntaxKind.IdentifierToken)
                {
                    name = ToIdentifierToken(name);
                    UpdateLastToken(name);
                }
                var colon = ReadToken();
                nameColon = NameColon(IdentifierName(name), colon);
            }

            var startPosition = Position;
            var type = ParseTypeName();
            if (type is null || type.IsMissing || Position == startPosition)
                break;

            elements.Add(TupleElement(nameColon, type));
            tupleElementCount++;
            if (tupleElementCount == 1)
            {
                singleElementType = type;
            }

            var commaToken = PeekToken();
            if (commaToken.IsKind(SyntaxKind.CommaToken))
            {
                ReadToken();
                elements.Add(commaToken);
                hasTrailingComma = PeekToken().IsKind(SyntaxKind.CloseParenToken);
            }
            else if (!commaToken.IsKind(SyntaxKind.CloseParenToken))
            {
                // Keep separated-list slots alternating even when a separator is missing.
                ConsumeTokenOrMissing(SyntaxKind.CommaToken, out var missingComma);
                elements.Add(missingComma);
                AddDiagnostic(DiagnosticInfo.Create(CompilerDiagnostics.CharacterExpected,
                    GetSpanOfPeekedToken(), ","));
            }
        }

        ConsumeTokenOrMissing(SyntaxKind.CloseParenToken, out var closeParenToken);

        if (tupleElementCount == 1 && !hasNamedElement && !hasTrailingComma && singleElementType is not null)
        {
            // Single parenthesized types are grouping, e.g. (() -> ())?
            return ParenthesizedType(openParenToken, singleElementType, closeParenToken);
        }

        if (tupleElementCount == 1 && !PeekToken().IsKind(SyntaxKind.ArrowToken))
        {
            AddDiagnostic(
                DiagnosticInfo.Create(
                    CompilerDiagnostics.SingleElementTupleTypeNotAllowed,
                    GetSpanOfLastToken()));
        }

        return TupleType(openParenToken, List(elements.ToArray()), closeParenToken);
    }

    private bool LooksLikeTypeArgumentList()
    {
        int depth = 0;
        int i = 0;

        while (true)
        {
            var token = PeekToken(i++);

            if (token.IsKind(SyntaxKind.LessThanToken))
            {
                depth++;
            }
            else if (token.IsKind(SyntaxKind.GreaterThanToken))
            {
                depth--;
                if (depth == 0)
                    return true;
            }
            else if (SyntaxFacts.LeadingGreaterThanCount(token.Kind) > 0)
            {
                depth -= SyntaxFacts.LeadingGreaterThanCount(token.Kind);
                if (depth <= 0)
                    return true;
            }
            else if (token.Kind is SyntaxKind.AmpersandAmpersandToken or SyntaxKind.BarBarToken or
                     SyntaxKind.AndToken or SyntaxKind.OrToken or SyntaxKind.EqualsEqualsToken or
                     SyntaxKind.NotEqualsToken or SyntaxKind.LessThanOrEqualsToken ||
                     token.IsKind(SyntaxKind.EndOfFileToken) ||
                     token.IsKind(SyntaxKind.SemicolonToken) ||
                     token.IsKind(SyntaxKind.OpenBraceToken) ||
                     token.IsKind(SyntaxKind.CloseBraceToken))
            {
                return false;
            }
            else if (token.IsMissing)
            {
                return false;
            }
            else if (depth == 0)
            {
                return false; // Not inside <...>
            }
        }
    }

    private bool IsPredefinedTypeKeyword(SyntaxToken token)
    {
        switch (token.Kind)
        {
            case SyntaxKind.StringKeyword:
            case SyntaxKind.BoolKeyword:
            case SyntaxKind.CharKeyword:
            case SyntaxKind.SByteKeyword:
            case SyntaxKind.ShortKeyword:
            case SyntaxKind.UShortKeyword:
            case SyntaxKind.IntKeyword:
            case SyntaxKind.UIntKeyword:
            case SyntaxKind.LongKeyword:
            case SyntaxKind.ULongKeyword:
            case SyntaxKind.ByteKeyword:
            case SyntaxKind.FloatKeyword:
            case SyntaxKind.DoubleKeyword:
            case SyntaxKind.DecimalKeyword:
            case SyntaxKind.NIntKeyword:
            case SyntaxKind.NUIntKeyword:
            case SyntaxKind.ObjectKeyword:
            case SyntaxKind.ExclamationToken:
            case SyntaxKind.UnitKeyword:
                return true;
        }

        return false;
    }
}
