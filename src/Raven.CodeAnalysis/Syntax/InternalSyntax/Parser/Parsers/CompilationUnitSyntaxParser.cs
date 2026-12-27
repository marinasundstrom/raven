namespace Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using System;
using System.Collections.Generic;
using System.Linq;

using static Raven.CodeAnalysis.Syntax.InternalSyntax.SyntaxFactory;

using GreenNode = Raven.CodeAnalysis.Syntax.GreenNode;

internal class CompilationUnitSyntaxParser : SyntaxParser
{
    public CompilationUnitSyntaxParser(ParseContext parent) : base(parent)
    {

    }

    private enum MemberOrder
    {
        Imports,
        Aliases,
        Members
    }

    public CompilationUnitSyntax Parse()
    {
        _stopwatch.Reset();
        _stopwatch.Start();

        SetTreatNewlinesAsTokens(false);

        List<GreenNode> compilationAttributeLists = [];
        while (TryParseCompilationAttributeList(out var attributeList))
        {
            compilationAttributeLists.Add(attributeList);
        }

        List<ImportDirectiveSyntax> importDirectives = [];
        List<AliasDirectiveSyntax> aliasDirectives = [];
        List<MemberDeclarationSyntax> memberDeclarations = [];

        SyntaxToken nextToken;

        var order = MemberOrder.Imports;

        while (!ConsumeToken(SyntaxKind.EndOfFileToken, out nextToken))
        {
            var start = Position;
            var importCount = importDirectives.Count;
            var aliasCount = aliasDirectives.Count;
            var memberCount = memberDeclarations.Count;

            // Allow compilation-level attributes (e.g. [assembly: ...] or [module: ...]) to appear after imports/aliases,
            // before any other members/statements.
            if (order != MemberOrder.Members &&
                AttributeDeclarationParser.IsAttributeListStart(this) &&
                TryParseCompilationAttributeList(out var compilationAttributeList))
            {
                compilationAttributeLists.Add(compilationAttributeList);
                continue;
            }

            ParseNamespaceMemberDeclarations(nextToken, importDirectives, aliasDirectives, memberDeclarations, ref order);

            if (Position == start &&
                importDirectives.Count == importCount &&
                aliasDirectives.Count == aliasCount &&
                memberDeclarations.Count == memberCount &&
                !PeekToken().IsKind(SyntaxKind.EndOfFileToken))
            {
                ReadToken();
            }

            SetTreatNewlinesAsTokens(false);
        }

        var attributeLists = List(compilationAttributeLists);

        var cu = CompilationUnit(List(importDirectives), List(aliasDirectives), attributeLists, List(memberDeclarations), nextToken);

        _stopwatch.Stop();

        return cu;
    }

    public MemberDeclarationSyntax? ParseMemberDeclaration()
    {
        if (PeekToken().IsKind(SyntaxKind.EndOfFileToken))
            return null;

        List<ImportDirectiveSyntax> imports = [];
        List<AliasDirectiveSyntax> aliases = [];
        List<MemberDeclarationSyntax> members = [];
        var order = MemberOrder.Imports;
        ParseNamespaceMemberDeclarations(PeekToken(), imports, aliases, members, ref order);

        return imports.Count == 0 && aliases.Count == 0 && members.Count == 1
            ? members[0]
            : null;
    }

    private bool TryParseCompilationAttributeList(out AttributeListSyntax attributeList)
    {
        attributeList = default!;

        if (!AttributeDeclarationParser.IsAttributeListStart(this))
            return false;

        var checkpoint = CreateCheckpoint();
        var parsedAttributeList = AttributeDeclarationParser.ParseAttributeList(this);

        if (IsCompilationAttributeList(parsedAttributeList))
        {
            attributeList = parsedAttributeList;
            return true;
        }

        checkpoint.Rewind();
        return false;
    }

    private static bool IsCompilationAttributeList(AttributeListSyntax attributeList)
    {
        if (attributeList.Target is not AttributeTargetSpecifierSyntax target)
            return false;

        var targetName = target.Identifier.GetValueText();
        return string.Equals(targetName, "assembly", StringComparison.Ordinal) ||
            string.Equals(targetName, "module", StringComparison.Ordinal);
    }

    private static bool IsPossibleCompilationUnitMemberStart(SyntaxToken token)
    {
        return MacroDeclarationParser.IsMacroKeyword(token) ||
            token.Kind is SyntaxKind.ImportKeyword or SyntaxKind.GlobalKeyword or SyntaxKind.AliasKeyword or SyntaxKind.NamespaceKeyword or SyntaxKind.ModuleKeyword or
            SyntaxKind.ConstKeyword or SyntaxKind.EnumKeyword or SyntaxKind.UnionKeyword or SyntaxKind.DelegateKeyword or SyntaxKind.StructKeyword or SyntaxKind.ClassKeyword or
            SyntaxKind.InterfaceKeyword or SyntaxKind.ExtensionKeyword or SyntaxKind.OpenBracketToken or SyntaxKind.HashToken or
            SyntaxKind.PublicKeyword or SyntaxKind.PrivateKeyword or SyntaxKind.InternalKeyword or SyntaxKind.ProtectedKeyword or SyntaxKind.FileprivateKeyword or
            SyntaxKind.StaticKeyword or SyntaxKind.RefKeyword or SyntaxKind.ReadonlyKeyword or SyntaxKind.AbstractKeyword or SyntaxKind.FinalKeyword or SyntaxKind.SealedKeyword or
            SyntaxKind.OpenKeyword or SyntaxKind.RecordKeyword or
            SyntaxKind.PartialKeyword or SyntaxKind.OverrideKeyword or SyntaxKind.AsyncKeyword or SyntaxKind.ExternKeyword;
    }

    private void ParseNamespaceMemberDeclarations(
        SyntaxToken nextToken,
        List<ImportDirectiveSyntax> importDirectives,
        List<AliasDirectiveSyntax> aliasDirectives,
        List<MemberDeclarationSyntax> memberDeclarations,
        ref MemberOrder order)
    {
        if (nextToken.IsKind(SyntaxKind.ImportKeyword))
        {
            var start = Position;
            var importDirective = new ImportDirectiveSyntaxParser(this).ParseImportDirective();

            if (order > MemberOrder.Imports)
            {
                AddDiagnostic(
                    DiagnosticInfo.Create(
                        CompilerDiagnostics.ImportDirectiveOutOfOrder,
                        GetActualTextSpan(start, importDirective)));
                memberDeclarations.Add(PreserveMisplacedDirective(importDirective));
                order = MemberOrder.Members;
                return;
            }

            importDirectives.Add(importDirective);
            order = MemberOrder.Imports;
        }
        else if (nextToken.IsKind(SyntaxKind.GlobalKeyword) &&
                 PeekToken(1).IsKind(SyntaxKind.OpenBraceToken))
        {
            var start = Position;
            var globalImportBlock = ParseGlobalImportBlock();

            if (order > MemberOrder.Imports)
            {
                AddDiagnostic(
                    DiagnosticInfo.Create(
                        CompilerDiagnostics.ImportDirectiveOutOfOrder,
                        GetActualTextSpan(start, globalImportBlock)));
            }

            AddMemberDeclaration(memberDeclarations, globalImportBlock);
            order = MemberOrder.Imports;
        }
        else if (nextToken.IsKind(Raven.CodeAnalysis.Syntax.SyntaxKind.AliasKeyword))
        {
            var start = Position;
            var aliasDirective = new AliasDirectiveSyntaxParser(this).ParseAliasDirective();

            if (order > MemberOrder.Aliases)
            {
                AddDiagnostic(
                    DiagnosticInfo.Create(
                        CompilerDiagnostics.AliasDirectiveOutOfOrder,
                        GetActualTextSpan(start, aliasDirective)));
                memberDeclarations.Add(PreserveMisplacedDirective(aliasDirective));
                order = MemberOrder.Members;
                return;
            }

            aliasDirectives.Add(aliasDirective);
            order = MemberOrder.Aliases;
        }
        else if (nextToken.Kind is SyntaxKind.NamespaceKeyword or SyntaxKind.ModuleKeyword)
        {
            var namespaceDeclaration = new NamespaceDeclarationParser(this).ParseNamespaceDeclaration();

            AddMemberDeclaration(memberDeclarations, namespaceDeclaration);
            order = MemberOrder.Members;
        }
        else if (new MacroDeclarationParser(this).IsDeclarationStart())
        {
            var macroDeclaration = new MacroDeclarationParser(this).Parse(
                SyntaxList.Empty,
                SyntaxList.Empty);

            AddMemberDeclaration(memberDeclarations, macroDeclaration);
            order = MemberOrder.Members;
        }
        else if (new MacroInvocationSyntaxParser(this).IsDeclarationInvocationStart())
        {
            var declaration = new MacroInvocationSyntaxParser(this).ParseDeclaration(
                SyntaxList.Empty,
                SyntaxList.Empty);

            AddMemberDeclaration(memberDeclarations, declaration);
            order = MemberOrder.Members;
        }
        else if (nextToken.IsKind(SyntaxKind.ConstKeyword) ||
                 nextToken.IsKind(SyntaxKind.EnumKeyword) ||
                 nextToken.IsKind(SyntaxKind.UnionKeyword) ||
                 nextToken.IsKind(SyntaxKind.DelegateKeyword) ||
                 nextToken.IsKind(SyntaxKind.StructKeyword) || nextToken.IsKind(SyntaxKind.ClassKeyword) || nextToken.IsKind(SyntaxKind.InterfaceKeyword) || nextToken.IsKind(SyntaxKind.ExtensionKeyword) ||
                 nextToken.IsKind(SyntaxKind.PublicKeyword) || nextToken.IsKind(SyntaxKind.PrivateKeyword) ||
                 nextToken.IsKind(SyntaxKind.InternalKeyword) || nextToken.IsKind(SyntaxKind.ProtectedKeyword) ||
                 nextToken.IsKind(SyntaxKind.FileprivateKeyword) ||
                 nextToken.IsKind(SyntaxKind.StaticKeyword) || nextToken.IsKind(SyntaxKind.RefKeyword) || nextToken.IsKind(SyntaxKind.ReadonlyKeyword) || nextToken.IsKind(SyntaxKind.AbstractKeyword) ||
                 nextToken.IsKind(SyntaxKind.FinalKeyword) || nextToken.IsKind(SyntaxKind.SealedKeyword) ||
                 nextToken.IsKind(SyntaxKind.OpenKeyword) || nextToken.IsKind(SyntaxKind.RecordKeyword) ||
                 nextToken.IsKind(SyntaxKind.PartialKeyword) ||
                 nextToken.IsKind(SyntaxKind.OverrideKeyword) ||
                 (nextToken.IsKind(SyntaxKind.AsyncKeyword) &&
                  new MacroDeclarationParser(this).IsDeclarationStartAfterModifiers()) ||
                 nextToken.IsKind(SyntaxKind.ExternKeyword) ||
                 nextToken.IsKind(SyntaxKind.OpenBracketToken) ||
                 nextToken.IsKind(SyntaxKind.HashToken))
        {
            var checkpoint = CreateCheckpoint();
            var attributeLists = AttributeDeclarationParser.ParseAttributeLists(this);
            var modifiers = ParseModifiers();
            var hasRecordModifier = modifiers.GetChildren().Any(x => x.IsKind(SyntaxKind.RecordKeyword));

            var tokenAfterModifiers = PeekToken();

            var macroParser = new MacroDeclarationParser(this);
            if (macroParser.IsDeclarationStart())
            {
                var macroDeclaration = macroParser.Parse(attributeLists, modifiers);

                AddMemberDeclaration(memberDeclarations, macroDeclaration);
                order = MemberOrder.Members;
                return;
            }

            var declarationMacroParser = new MacroInvocationSyntaxParser(this);
            if (declarationMacroParser.IsDeclarationInvocationStart())
            {
                var declaration = declarationMacroParser.ParseDeclaration(attributeLists, modifiers);

                AddMemberDeclaration(memberDeclarations, declaration);
                order = MemberOrder.Members;
                return;
            }

            // [a, b] is a valid attribute list until the assignment token identifies a pattern.
            if ((nextToken.IsKind(SyntaxKind.OpenBracketToken) && tokenAfterModifiers.IsKind(SyntaxKind.EqualsToken)) ||
                attributeLists.GetChildren()
                    .OfType<AttributeListSyntax>()
                    .Any(attributeList => attributeList.CloseBracketToken.IsMissing))
            {
                checkpoint.Rewind();

                var bracketStatement = new StatementSyntaxParser(this).ParseStatement();
                if (bracketStatement is not null)
                {
                    AddGlobalMember(memberDeclarations, SyntaxList.Empty, SyntaxList.Empty, bracketStatement);
                    order = MemberOrder.Members;
                    return;
                }
            }

            if (tokenAfterModifiers.Kind is SyntaxKind.NamespaceKeyword or SyntaxKind.ModuleKeyword)
            {
                checkpoint.Rewind();

                var namespaceDeclaration = new NamespaceDeclarationParser(this).ParseNamespaceDeclaration();

                AddMemberDeclaration(memberDeclarations, namespaceDeclaration);
                order = MemberOrder.Members;
                return;
            }

            if (tokenAfterModifiers.Kind == SyntaxKind.IdentifierToken && tokenAfterModifiers.GetValueText() == "type" &&
                CanTokenBeIdentifier(PeekToken(1)) && (PeekToken(2).Kind == SyntaxKind.LessThanToken ||
                PeekToken(2).Kind == SyntaxKind.EqualsToken && PeekToken(3).Kind == SyntaxKind.OpenParenToken))
            {
                var declaration = new TypeDeclarationParser(this).ParseNominalCallable(attributeLists, modifiers);
                AddMemberDeclaration(memberDeclarations, declaration);
                order = MemberOrder.Members;
                return;
            }

            var typeKeywordKind = tokenAfterModifiers.Kind;

            if (typeKeywordKind == SyntaxKind.EnumKeyword)
            {
                checkpoint.Rewind();

                var enumDeclaration = new EnumDeclarationParser(this).Parse();

                AddMemberDeclaration(memberDeclarations, enumDeclaration);
                order = MemberOrder.Members;
                return;
            }

            if (typeKeywordKind == SyntaxKind.UnionKeyword)
            {
                checkpoint.Rewind();

                var unionDeclaration = new UnionDeclarationParser(this).Parse();

                AddMemberDeclaration(memberDeclarations, unionDeclaration);
                order = MemberOrder.Members;
                return;
            }

            if (typeKeywordKind == SyntaxKind.DelegateKeyword)
            {
                var delegateDeclaration = new TypeDeclarationParser(this).ParseDelegateDeclaration(attributeLists, modifiers);

                AddMemberDeclaration(memberDeclarations, delegateDeclaration);
                order = MemberOrder.Members;
                return;
            }

            if (typeKeywordKind == SyntaxKind.ConstKeyword)
            {
                var constDeclaration = new TypeDeclarationParser(this).ParseConstDeclaration(attributeLists, modifiers);

                AddMemberDeclaration(memberDeclarations, constDeclaration);
                order = MemberOrder.Members;
                return;
            }

            if (typeKeywordKind == SyntaxKind.ExtensionKeyword)
            {
                var extensionDeclaration = new ExtensionDeclarationParser(this).Parse(attributeLists, modifiers);

                AddMemberDeclaration(memberDeclarations, extensionDeclaration);
                order = MemberOrder.Members;
                return;
            }

            if (typeKeywordKind is SyntaxKind.ClassKeyword or SyntaxKind.InterfaceKeyword or SyntaxKind.StructKeyword ||
                (hasRecordModifier && CanTokenBeIdentifier(tokenAfterModifiers)))
            {
                checkpoint.Rewind();

                var typeDeclaration = new TypeDeclarationParser(this).Parse();

                AddMemberDeclaration(memberDeclarations, typeDeclaration);
                order = MemberOrder.Members;
                return;
            }

            var statementStartAfterModifiers = StatementSyntaxParser.IsTokenPotentialStatementStart(tokenAfterModifiers);

            if (!statementStartAfterModifiers)
            {
                // If this started with '[', we may have parsed a collection expression as
                // attributes. Rewind and parse it as a normal statement.
                if (nextToken.IsKind(SyntaxKind.OpenBracketToken))
                {
                    checkpoint.Rewind();

                    var bracketStatement = new StatementSyntaxParser(this).ParseStatement();
                    if (bracketStatement is not null)
                    {
                        AddGlobalMember(memberDeclarations, SyntaxList.Empty, SyntaxList.Empty, bracketStatement);
                        order = MemberOrder.Members;
                        return;
                    }
                }

                var skippedToken = ParseIncompleteMemberTokens();
                TryConsumeTerminator(out var terminatorToken);
                var incompleteMember = IncompleteMemberDeclaration(attributeLists, modifiers, skippedToken, terminatorToken);

                AddMemberDeclaration(memberDeclarations, incompleteMember);
                order = MemberOrder.Members;
                return;
            }

            var statement = new StatementSyntaxParser(this).ParseStatement();

            if (statement is null)
                return;

            AddGlobalMember(memberDeclarations, attributeLists, modifiers, statement);
            order = MemberOrder.Members;
        }
        else
        {
            var statementStart = StatementSyntaxParser.IsTokenPotentialStatementStart(nextToken);

            if (!statementStart)
            {
                var skippedToken = ParseIncompleteMemberTokens();
                TryConsumeTerminator(out var terminatorToken);
                var incompleteMember = IncompleteMemberDeclaration(SyntaxList.Empty, SyntaxList.Empty, skippedToken, terminatorToken);

                AddMemberDeclaration(memberDeclarations, incompleteMember);
                order = MemberOrder.Members;
                return;
            }

            var statement = new StatementSyntaxParser(this).ParseStatement();

            if (statement is null)
                return;

            AddGlobalMember(memberDeclarations, SyntaxList.Empty, SyntaxList.Empty, statement);
            order = MemberOrder.Members;
        }
    }

    private void AddGlobalMember(
        List<MemberDeclarationSyntax> memberDeclarations,
        SyntaxList attributeLists,
        SyntaxList modifiers,
        StatementSyntax statement)
    {
        if (statement is FunctionStatementSyntax functionStatement)
        {
            var mergedAttributes = ConcatenateSyntaxLists(attributeLists, functionStatement.AttributeLists);
            var mergedModifiers = ConcatenateSyntaxLists(modifiers, functionStatement.Modifiers);

            statement = functionStatement.Update(
                mergedAttributes,
                mergedModifiers,
                functionStatement.FuncKeyword,
                functionStatement.Identifier,
                functionStatement.TypeParameterList,
                functionStatement.ParameterList,
                functionStatement.ReturnType,
                functionStatement.ConstraintClauses,
                functionStatement.Body,
                functionStatement.ExpressionBody,
                functionStatement.TerminatorToken);

            attributeLists = SyntaxList.Empty;
            modifiers = SyntaxList.Empty;
        }

        var globalStatement = GlobalStatement(attributeLists, modifiers, statement, Token(SyntaxKind.None));

        memberDeclarations.Add(globalStatement);
    }

    private GlobalImportBlockSyntax ParseGlobalImportBlock()
    {
        var globalKeyword = ReadToken();
        ConsumeTokenOrMissing(SyntaxKind.OpenBraceToken, out var openBraceToken);

        List<ImportDirectiveSyntax> imports = [];
        var skippedTrivia = SyntaxTriviaList.Empty;
        while (!IsNextToken(SyntaxKind.EndOfFileToken, out var nextToken) &&
               !nextToken.IsKind(SyntaxKind.CloseBraceToken))
        {
            if (nextToken.IsKind(SyntaxKind.ImportKeyword))
            {
                var import = new ImportDirectiveSyntaxParser(this).ParseImportDirective();
                if (skippedTrivia.Count > 0)
                {
                    import = import.Update(import.ImportKeyword.WithLeadingTrivia(skippedTrivia.AddRange(import.ImportKeyword.LeadingTrivia)),
                        import.Name, import.TerminatorToken);
                    skippedTrivia = SyntaxTriviaList.Empty;
                }
                imports.Add(import);
                continue;
            }

            var span = GetSpanOfPeekedToken();
            var skippedToken = CreateSkippedToken([ReadToken()], span);
            skippedTrivia = skippedTrivia.AddRange(skippedToken.LeadingTrivia);
        }

        if (!ConsumeTokenOrMissing(SyntaxKind.CloseBraceToken, out var closeBraceToken))
        {
            AddDiagnostic(
                DiagnosticInfo.Create(
                    CompilerDiagnostics.CharacterExpected,
                    GetEndOfLastToken(),
                    ['}']));
        }

        if (skippedTrivia.Count > 0)
            closeBraceToken = closeBraceToken.WithLeadingTrivia(skippedTrivia.AddRange(closeBraceToken.LeadingTrivia));

        TryConsumeTerminator(out var terminatorToken);

        return GlobalImportBlock(
            SyntaxList.Empty,
            SyntaxList.Empty,
            globalKeyword,
            openBraceToken,
            List(imports),
            closeBraceToken,
            terminatorToken);
    }

    private static SyntaxList ConcatenateSyntaxLists(SyntaxList first, SyntaxList second)
    {
        if (!first.GetChildren().Any())
            return second;

        if (!second.GetChildren().Any())
            return first;

        var nodes = new List<GreenNode>();
        nodes.AddRange(first.GetChildren());
        nodes.AddRange(second.GetChildren());
        return List(nodes);
    }

    private void AddMemberDeclaration(List<MemberDeclarationSyntax> memberDeclarations, MemberDeclarationSyntax declaration)
    {
        memberDeclarations.Add(declaration);
        ValidateDeclarationSeparator(declaration);
    }

    private void ValidateDeclarationSeparator(MemberDeclarationSyntax member)
    {
        if (member is GlobalStatementSyntax or IncompleteMemberDeclarationSyntax)
            return;

        var next = PeekToken();
        if (!IsPossibleCompilationUnitMemberStart(next))
            return;

        if (HasLineBreakBeforePeekToken())
            return;

        if (!TryGetDeclarationTerminatorKind(member, out var terminatorKind))
            return;

        if (terminatorKind == SyntaxKind.None)
        {
            AddDiagnostic(
                DiagnosticInfo.Create(
                    CompilerDiagnostics.ExpectedNewLineBetweenDeclarations,
                    GetInsertionSpanBeforePeekedToken()));
        }
    }

    private static bool TryGetDeclarationTerminatorKind(MemberDeclarationSyntax member, out SyntaxKind terminatorKind)
    {
        switch (member)
        {
            case BaseTypeDeclarationSyntax typeDeclaration:
                terminatorKind = typeDeclaration.TerminatorToken.Kind;
                return true;
            case DelegateDeclarationSyntax delegateDeclaration:
                terminatorKind = delegateDeclaration.TerminatorToken.Kind;
                return true;
            case NamespaceDeclarationSyntax namespaceDeclaration:
                terminatorKind = namespaceDeclaration.TerminatorToken.Kind;
                return true;
            case FileScopedNamespaceDeclarationSyntax fileScopedNamespaceDeclaration:
                terminatorKind = fileScopedNamespaceDeclaration.TerminatorToken.Kind;
                return true;
            case MacroDeclarationSyntax macroDeclaration:
                terminatorKind = macroDeclaration.TerminatorToken.Kind;
                return true;
            default:
                terminatorKind = SyntaxKind.None;
                return false;
        }
    }

    private SyntaxToken ParseIncompleteMemberTokens()
    {
        var span = GetSpanOfPeekedToken();

        var skippedTokens = ConsumeSkippedTokensUntil(token =>
            token.Kind is SyntaxKind.CloseBraceToken or SyntaxKind.EndOfFileToken ||
            IsPossibleCompilationUnitMemberStart(token) ||
            StatementSyntaxParser.IsTokenPotentialStatementStart(token),
            stopAtImplicitLineBreak: true);

        return CreateSkippedToken(skippedTokens, span);
    }

    private SyntaxList ParseModifiers()
    {
        SyntaxList modifiers = SyntaxList.Empty;

        while (true)
        {
            var kind = PeekToken().Kind;

            if (kind is SyntaxKind.PublicKeyword or
                     SyntaxKind.PrivateKeyword or
                     SyntaxKind.InternalKeyword or
                     SyntaxKind.ProtectedKeyword or
                     SyntaxKind.FileprivateKeyword or
                     SyntaxKind.StaticKeyword or
                     SyntaxKind.RefKeyword or
                     SyntaxKind.ReadonlyKeyword or
                     SyntaxKind.AbstractKeyword or
                     SyntaxKind.FinalKeyword or
                     SyntaxKind.SealedKeyword or
                     SyntaxKind.PartialKeyword or
                     SyntaxKind.VirtualKeyword or
                     SyntaxKind.AsyncKeyword or
                     SyntaxKind.OpenKeyword or
                     SyntaxKind.RecordKeyword or
                     SyntaxKind.OverrideKeyword ||
                (kind == SyntaxKind.ExternKeyword &&
                 (IsExternConstDeclarationStart() || new MacroDeclarationParser(this).IsDeclarationStartAfterModifiers())))
            {
                modifiers = modifiers.Add(ReadToken());
            }
            else
            {
                break;
            }
        }

        return modifiers;
    }

    private bool IsExternConstDeclarationStart()
    {
        for (var offset = 1; ; offset++)
        {
            var kind = PeekToken(offset).Kind;
            if (kind == SyntaxKind.ConstKeyword)
                return true;

            if (kind is not (SyntaxKind.PublicKeyword or SyntaxKind.PrivateKeyword or
                SyntaxKind.InternalKeyword or SyntaxKind.ProtectedKeyword or SyntaxKind.FileprivateKeyword or
                SyntaxKind.StaticKeyword or SyntaxKind.ReadonlyKeyword))
            {
                return false;
            }
        }
    }

}
