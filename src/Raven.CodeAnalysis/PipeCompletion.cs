using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct PipeCompletion(InfixOperatorExpressionSyntax Pipe, string Prefix, TextSpan ReplacementSpan)
{
    internal static PipeCompletion? Create(SyntaxToken token, int position)
    {
        if (token.Kind == SyntaxKind.PipeToken && token.Parent is InfixOperatorExpressionSyntax pipe &&
            pipe.OperatorToken == token && position >= token.Span.End)
            return new PipeCompletion(pipe, string.Empty, new TextSpan(position, 0));

        if (token.Parent is not IdentifierNameSyntax name)
            return null;

        // Only the callee can name a stage. Arguments belong to the call.
        SyntaxNode stage = name;
        if (name.Parent is InvocationExpressionSyntax invocation && invocation.Expression.Span == name.Span)
            stage = invocation;

        if (stage.Parent is not InfixOperatorExpressionSyntax candidate ||
            candidate.OperatorToken.Kind != SyntaxKind.PipeToken ||
            position < candidate.OperatorToken.Span.End || candidate.Right.Span != stage.Span)
            return null;

        return new PipeCompletion(candidate, CompletionText.GetPrefix(token, position), token.Span);
    }

    private TypeSymbol? GetInputType(Symbol symbol)
    {
        if (symbol is MethodSymbol method)
        {
            if (method.IsExtensionMethod || CompletionMembers.IsSuppressedCompletionMethod(method))
                return null;

            var parameters = method.Parameters;
            if (parameters.IsDefaultOrEmpty || parameters[0].RefKind is RefKind.Ref or RefKind.Out)
                return null;

            return parameters[0].Type;
        }

        return symbol is PropertySymbol { IsMutable: true, IsIndexer: false } property &&
               Pipe.Right is not InvocationExpressionSyntax
            ? NullableMetadataFacts.GetInputType(property, property.Type)
            : null;
    }

    internal bool Accepts(Compilation compilation, TypeSymbol receiver, Symbol symbol)
    {
        if (GetInputType(symbol) is not { } target)
            return false;

        target = target.UnwrapLiteralType() ?? target;
        if (receiver.TypeKind == TypeKind.Error || target.TypeKind == TypeKind.Error)
            return false;

        // Binding performs full inference after the user supplies the remaining arguments.
        var conversion = compilation.ClassifyConversion(receiver, target);
        return (conversion.Exists && conversion.IsImplicit) || ContainsTypeParameter(target);
    }

    private static bool ContainsTypeParameter(TypeSymbol type)
    {
        type = type.UnwrapLiteralType() ?? type;
        if (type is NamedTypeSymbol named)
        {
            var arguments = TypeSubstitution.GetShallowTypeArguments(named);
            return !arguments.IsDefaultOrEmpty && arguments.Any(ContainsTypeParameter);
        }

        return type switch
        {
            TypeParameterSymbol => true,
            ArrayTypeSymbol array => ContainsTypeParameter(array.ElementType),
            PointerTypeSymbol pointer => ContainsTypeParameter(pointer.PointedAtType),
            AddressTypeSymbol address => ContainsTypeParameter(address.ReferencedType),
            NullableTypeSymbol nullable => ContainsTypeParameter(nullable.UnderlyingType),
            _ => false
        };
    }
}
