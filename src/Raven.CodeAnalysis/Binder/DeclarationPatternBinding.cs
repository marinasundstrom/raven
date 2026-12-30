using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface DeclarationPatternServices
{
    TypeSymbol ObjectType { get; }
    TypeSymbol ErrorType { get; }
    IEnumerable<NamedTypeSymbol> Candidates(string name);
    BoundExpression BindType(TypeSyntax syntax);
    TypeSymbol AccessibleType(TypeSymbol type, Location location);
    BoundDesignator Capture(SyntaxNode syntax, string name, bool mutable, TypeSymbol type);
}

internal static class DeclarationPatternBinding
{
    internal static BoundPattern Bind(DeclarationPatternServices services, DeclarationPatternSyntax syntax,
        TypeSymbol? input, SyntaxKind keyword)
    {
        var receiver = (input ?? services.ObjectType).GetNonNullableType();
        var single = syntax.Designation as SingleVariableDesignationSyntax;
        if (BlockDeclarationSyntax.IsDeclarationBindingKeyword(keyword) &&
            syntax.Type is IdentifierNameSyntax identifier &&
            (syntax.Designation is null || single is not null && (single.Identifier.IsMissing || single.Identifier.Kind == SyntaxKind.None)))
        {
            var name = identifier.Identifier.ValueText;
            if (string.IsNullOrEmpty(name))
                return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.TypeMismatch);
            if (name == "_")
                return new BoundDiscardPattern(receiver.TypeKind == TypeKind.Error ? services.ErrorType : receiver);

            var type = services.AccessibleType(receiver, identifier.GetLocation());
            return new BoundDeclarationPattern(type, services.Capture(identifier, name, keyword == SyntaxKind.VarKeyword, type));
        }

        var declared = Resolve(services, syntax.Type, receiver);
        if (single is null || single.Identifier.IsMissing || single.Identifier.Kind == SyntaxKind.None ||
            string.IsNullOrEmpty(single.Identifier.ValueText) || single.Identifier.Text == "_")
            return new BoundDeclarationPattern(declared, new BoundDiscardDesignator(declared));

        var mutable = !single.BindingKeyword.IsMissing && single.BindingKeyword.Kind == SyntaxKind.VarKeyword;
        var localType = services.AccessibleType(declared, single.Identifier.GetLocation());
        return new BoundDeclarationPattern(declared, services.Capture(single, single.Identifier.ValueText, mutable, localType));
    }

    internal static TypeSymbol Resolve(DeclarationPatternServices services, TypeSyntax syntax, TypeSymbol input)
    {
        // Resolve a bare name before ordinary binding can diagnose missing type arguments.
        if (syntax is IdentifierNameSyntax identifier && input is NamedTypeSymbol named)
        {
            var definition = named.OriginalDefinition as NamedTypeSymbol ?? named;
            if (definition.Arity > 0 && !named.TypeArguments.IsDefaultOrEmpty && named.TypeArguments.Length == definition.Arity)
            {
                foreach (var candidate in services.Candidates(identifier.Identifier.ValueText))
                {
                    if (SymbolEqualityComparer.Default.Equals(candidate, definition))
                        return services.AccessibleType(named, syntax.GetLocation());
                }
            }
        }

        var declared = services.BindType(syntax).Type ?? services.ErrorType;
        return ResolveBound(services, syntax, declared, input);
    }

    internal static TypeSymbol ResolveBound(DeclarationPatternServices services, ExpressionSyntax syntax,
        TypeSymbol declared, TypeSymbol input)
    {
        // An explicitly written type parameter belongs to the enclosing scope.
        if (syntax is not (GenericNameSyntax or QualifiedNameSyntax { Right: GenericNameSyntax } or
            MemberAccessExpressionSyntax { Name: GenericNameSyntax }) &&
            declared is NamedTypeSymbol target && input is NamedTypeSymbol source)
        {
            var definition = target.OriginalDefinition as NamedTypeSymbol ?? target;
            var arity = definition.Arity;
            if (arity > 0 && !source.TypeArguments.IsDefaultOrEmpty && source.TypeArguments.Length == arity &&
                SymbolEqualityComparer.Default.Equals(definition, source.OriginalDefinition ?? source) &&
                IsOpen(target, arity))
                declared = source;
        }

        return services.AccessibleType(declared, syntax.GetLocation());
    }

    private static bool IsOpen(NamedTypeSymbol target, int arity)
    {
        var arguments = target.TypeArguments;
        if (arguments.IsDefaultOrEmpty)
            return true;
        if (arguments.Length != arity)
            return false;
        foreach (var argument in arguments)
        {
            if (argument is not TypeParameterSymbol)
                return false;
        }
        return true;
    }
}
