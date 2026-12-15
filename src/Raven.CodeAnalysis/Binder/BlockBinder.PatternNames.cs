using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : PatternNameServices
{
    DeclarationPatternServices PatternNameServices.Declarations => this;

    SyntaxKind PatternNameServices.AmbientKeyword => _ambientPatternDeclarationBindingKeyword;

    BoundExpression PatternNameServices.BindName(ExpressionSyntax syntax, TypeSymbol input)
        => syntax is MemberBindingExpressionSyntax binding ? BindMemberBindingExpression(binding, input) : BindExpression(syntax);

    BoundExpression? PatternNameServices.TryBindMember(TypeSyntax syntax)
        => TryBindTypeSyntaxAsMemberAccessExpression(syntax, out var expression) ? expression : null;

    PatternTypeArguments? PatternNameServices.BindArguments(GenericNameSyntax syntax)
        => TryBindTypeArguments(syntax, out var arguments, out var arity) ? new PatternTypeArguments(arguments, arity) : null;

    bool PatternNameServices.ValidateArguments(NamedTypeSymbol definition, GenericNameSyntax syntax, ImmutableArray<TypeSymbol> arguments)
        => ValidateTypeArgumentConstraints(definition, arguments,
            i => GetTypeArgumentLocation(syntax.TypeArgumentList.Arguments, syntax.GetLocation(), i));

    TypeSymbol? PatternNameServices.Construct(NamedTypeSymbol definition, ImmutableArray<TypeSymbol> arguments, int arity)
        => TryConstructGeneric(definition, arguments, arity);
}
