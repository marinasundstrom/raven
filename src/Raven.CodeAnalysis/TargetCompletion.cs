using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal readonly record struct TargetCompletion(CompletionNameLookup Names, int Position, bool HasArgumentList)
{
    private TypeSymbol? AnnotatedTarget(TypeSyntax annotation)
    {
        var model = Names.Context.Model;
        if (ValueCompletion.HasNullAlternative(annotation))
            return model.Compilation.NullTypeSymbol;
        if (annotation.SyntaxTree is { } tree && !ReferenceEquals(tree, model.SyntaxTree))
            return model.Compilation.GetSemanticModel(tree).GetTypeInfo(annotation).Type;

        return model.GetTypeInfo(annotation).Type ?? Names.Context.PreferredSymbol(annotation)?.UnderlyingSymbol as TypeSymbol;
    }

    private TypeSymbol? ValueTarget(SyntaxToken token)
    {
        if (token.GetAncestor<EqualsValueClauseSyntax>() is { } clause)
        {
            if (Position < clause.EqualsToken.Span.End || clause.Parent is not { } declaration)
                return null;
            if (ValueCompletion.GetAnnotation(declaration) is { } annotation)
                return AnnotatedTarget(annotation);

            return declaration is VariableDeclaratorSyntax or PropertyDeclarationSyntax or EventDeclarationSyntax
                or IndexerDeclarationSyntax or ParameterSyntax or EnumMemberDeclarationSyntax
                ? SymbolTypeFacts.GetTypeFromSymbol(Names.Context.Model.GetDeclaredSymbol(declaration))
                : null;
        }

        if (ValueCompletion.GetAssignmentLeft(token, Position) is not { } left)
            return null;

        var symbol = Names.Context.PreferredSymbol(left)?.UnderlyingSymbol;
        if (symbol is null && left is IdentifierNameSyntax identifier)
            symbol = Names.Context.LookupValue(identifier);
        if (symbol is not null)
        {
            foreach (var reference in symbol.DeclaringSyntaxReferences)
            {
                if (ValueCompletion.GetAnnotation(reference.GetSyntax()) is { } annotation &&
                    AnnotatedTarget(annotation) is { } target)
                    return target;
            }
        }

        return SymbolTypeFacts.GetTypeFromSymbol(symbol) ?? Names.Context.ContextualType(left);
    }

    private TypeSymbol? AttributeTarget(MemberBindingExpressionSyntax binding)
    {
        if (binding.GetAncestor<ArgumentSyntax>() is not { } argument ||
            argument.GetAncestor<AttributeSyntax>() is not { } attribute)
            return null;

        var index = AttributeArgumentTargets.GetPosition(attribute, argument);
        if (index < 0 || AttributeType(attribute) is not { } owner)
            return null;

        var targets = AttributeArgumentTargets.Resolve(owner, index);
        return targets.Target ?? targets.EnumTarget;
    }

    private NamedTypeSymbol? AttributeType(AttributeSyntax attribute)
    {
        if (attribute.Name is NameSyntax name && Names.Resolve(name) is NamedTypeSymbol type &&
            AttributeCompletion.IsAttributeType(type))
            return type;

        var text = attribute.Name.ToString();
        if (!text.EndsWith("Attribute", StringComparison.Ordinal))
            text += "Attribute";

        return Names.Context.Scope.LookupType(text) as NamedTypeSymbol ??
            Names.Context.Model.Compilation.GetTypeByMetadataName(text);
    }

    private bool Readable(Symbol member)
    {
        var scope = Names.Context.Scope;
        if (!MemberAccessCompletion.IsAccessible(scope, member))
            return false;
        if (member is PropertySymbol { GetMethod: { } getter })
            return MemberAccessCompletion.IsAccessible(scope, getter);
        return true;
    }

    private static IEnumerable<Symbol> PatternMembers(TypeSymbol type)
        => CompletionMembers.GetInstanceMembersIncludingBase(CompletionMembers.UnwrapAliases(type).GetNonNullableType(), forPattern: true);

    private TypeSymbol? MemberType(TypeSymbol receiver, string name)
    {
        foreach (var member in PatternMembers(receiver))
        {
            if (member.Name == name && Readable(member))
                return SymbolTypeFacts.GetTypeFromSymbol(member);
        }
        return null;
    }

    private TypeSymbol? PatternInput(PropertyPatternSyntax pattern)
    {
        var model = Names.Context.Model;
        if (pattern.Type is { } explicitType)
            return model.GetTypeInfo(explicitType).Type;

        if (pattern.Parent is PropertySubpatternSyntax nested &&
            nested.GetAncestor<PropertyPatternSyntax>() is { } outer)
        {
            if (PatternInput(outer) is not { } receiver)
                return null;

            foreach (var segment in nested.MemberPath)
            {
                if (MemberType(receiver, segment.Identifier.ValueText) is not { } next)
                    return null;
                receiver = next;
            }

            return MemberType(receiver, nested.NameColon.Name.Identifier.ValueText);
        }

        foreach (var ancestor in pattern.Ancestors())
        {
            var input = ancestor switch
            {
                IsPatternExpressionSyntax test => test.Expression,
                IfPatternStatementSyntax statement => statement.Expression,
                IfPatternExpressionSyntax conditional => conditional.Value,
                WhilePatternStatementSyntax statement => statement.Expression,
                MatchExpressionSyntax expression => expression.Expression,
                PostfixMatchExpressionSyntax expression => expression.Expression,
                MatchStatementSyntax statement => statement.Expression,
                _ => null
            };
            if (input is not null)
                return model.GetTypeInfo(input).Type;
        }
        return null;
    }

    private bool TryPattern(PropertyPatternSyntax pattern, HashSet<string> seen, List<CompletionItem> items)
    {
        var clause = pattern.PropertyPatternClause;
        if (Position < clause.OpenBraceToken.Span.End || Position > clause.CloseBraceToken.Span.Start)
            return false;
        if (PatternInput(pattern) is not { TypeKind: not TypeKind.Error } receiver)
            return false;

        var prefix = string.Empty;
        var span = new TextSpan(Position, 0);
        foreach (var property in clause.Properties)
        {
            if (Position < property.Span.Start ||
                Position > Math.Max(property.Pattern.Span.Start, property.NameColon.ColonToken.Span.End))
                continue;

            var active = property.NameColon.Name.Identifier;
            foreach (var segment in property.MemberPath)
            {
                var identifier = segment.Identifier;
                if (identifier.IsMissing || Position <= identifier.Span.End)
                {
                    active = identifier;
                    break;
                }

                if (MemberType(receiver, identifier.ValueText) is not { TypeKind: not TypeKind.Error } next)
                    return true;
                receiver = next;
            }
            if (!active.IsMissing)
            {
                prefix = CompletionText.GetPrefix(active, Position);
                span = active.Span;
            }
            break;
        }

        var site = new ValueCompletion(prefix, span, Names.Context.Model.SyntaxTree.Options.EnableCharKeyword, HasArgumentList);
        foreach (var member in PatternMembers(receiver))
        {
            if (Readable(member))
                site.AddSymbol(member, seen, items);
        }
        return true;
    }

    internal bool TryAdd(SyntaxToken token, bool forceInsertion, HashSet<string> seen, List<CompletionItem> items)
    {
        if (token.GetAncestor<PropertyPatternSyntax>() is { } pattern && TryPattern(pattern, seen, items))
            return true;

        var tokenTarget = ValueTarget(token);
        var valueTarget = tokenTarget;
        if (valueTarget is null && token.SyntaxTree is { } tree && token.Span.Start > 0)
        {
            var previous = tree.GetRoot().FindToken(token.Span.Start - 1);
            if (previous != token)
                valueTarget = ValueTarget(previous);
        }
        if (ValueCompletion.GetLiteralItem(valueTarget, Position) is { } literal && seen.Add(literal.DisplayText))
        {
            items.Add(literal);
            return true;
        }

        if (token.GetAncestor<MemberBindingExpressionSyntax>() is not { } binding)
            return false;

        var identifier = binding.Name.Identifier;
        if ((forceInsertion && !identifier.IsMissing) || binding.Parent is ConditionalAccessExpressionSyntax ||
            Position < binding.OperatorToken.Span.End)
            return false;

        var target = identifier == token ? tokenTarget : ValueTarget(identifier);
        if ((target ?? AttributeTarget(binding)) is not NamedTypeSymbol { TypeKind: TypeKind.Enum } owner)
            return false;

        var editing = !identifier.IsMissing && Position > identifier.Span.Start;
        var prefix = editing ? CompletionText.GetPrefix(identifier, Position) : string.Empty;
        var span = editing ? identifier.Span : new TextSpan(Position, 0);
        var site = new ValueCompletion(prefix, span, Names.Context.Model.SyntaxTree.Options.EnableCharKeyword, HasArgumentList);
        foreach (var member in owner.GetMembers())
        {
            if (member is FieldSymbol { IsConst: true })
                site.AddSymbol(member, seen, items);
        }
        return true;
    }
}
