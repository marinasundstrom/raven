using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct PatternTypeArguments(ImmutableArray<TypeSymbol> Types, int Arity);

internal interface PatternNameServices : ConstantPatternServices
{
    DeclarationPatternServices Declarations { get; }
    SyntaxKind AmbientKeyword { get; }
    BoundExpression BindName(ExpressionSyntax syntax, TypeSymbol input);
    BoundExpression? TryBindMember(TypeSyntax syntax);
    PatternTypeArguments? BindArguments(GenericNameSyntax syntax);
    bool ValidateArguments(NamedTypeSymbol definition, GenericNameSyntax syntax, ImmutableArray<TypeSymbol> arguments);
    TypeSymbol? Construct(NamedTypeSymbol definition, ImmutableArray<TypeSymbol> arguments, int arity);
}

internal static class PatternNameBinding
{
    internal static BoundPattern BindDeclaration(PatternNameServices services, DiagnosticBag diagnostics,
        DeclarationPatternSyntax syntax, TypeSymbol? input)
    {
        var single = syntax.Designation as SingleVariableDesignationSyntax;
        if (syntax.Type is IdentifierNameSyntax identifier && single?.Identifier.Kind == SyntaxKind.None)
        {
            var location = identifier.GetLocation();
            var variant = UnionCasePatternBinding.TryBind(services.UnionCases, diagnostics, identifier.Identifier.ValueText,
                null, input, [], null, location, location, bareIdentifier: true);
            if (variant is not null)
                return variant;

            var expected = input ?? services.ObjectType;
            var value = services.BindName(identifier, expected);
            if (value is not BoundTypeExpression && value.Symbol is not null && value.Type is { TypeKind: not TypeKind.Error })
                return ConstantPatternBinding.BindValue(services, diagnostics, value, identifier, expected);
        }

        if ((syntax.Designation is null || single is not null && (single.Identifier.IsMissing || single.Identifier.Kind == SyntaxKind.None)) &&
            services.TryBindMember(syntax.Type) is { } member && member is not BoundTypeExpression)
            return ConstantPatternBinding.BindValue(services, diagnostics, member, syntax.Type, input ?? services.ObjectType);

        return DeclarationPatternBinding.Bind(services.Declarations, syntax, input, services.AmbientKeyword);
    }

    internal static BoundPattern BindConstant(PatternNameServices services, DiagnosticBag diagnostics,
        ConstantPatternSyntax syntax, TypeSymbol? input)
    {
        var expected = input ?? services.ObjectType;
        var name = syntax.Expression;
        if (name is IdentifierNameSyntax identifier &&
            UnionPatternTargets.IsContainingCase(services.ContainingSymbol, expected, identifier.Identifier.ValueText))
        {
            var variant = UnionCasePatternBinding.TryBind(services.UnionCases, diagnostics, identifier.Identifier.ValueText,
                null, expected, [], null, identifier.Identifier.GetLocation(), identifier.GetLocation(), bareIdentifier: false);
            if (variant is not null)
                return variant;
        }

        // Resolve values first. Only a type or case name can infer arguments from the non-null input.
        var expression = services.BindName(name, expected);
        if (expression is BoundTypeExpression type)
        {
            var receiver = expected.GetNonNullableType();
            var declared = name is TypeSyntax typeSyntax
                ? DeclarationPatternBinding.Resolve(services.Declarations, typeSyntax, receiver)
                : DeclarationPatternBinding.ResolveBound(services.Declarations, name, type.TypeSymbol, receiver);
            return Declare(declared);
        }

        if (expression is BoundUnionCaseExpression unionCase && name is TypeSyntax or MemberAccessExpressionSyntax)
            return BindCase(services, diagnostics, name, unionCase.CaseType, expected.GetNonNullableType());

        if (expression is BoundErrorExpression && name is IdentifierNameSyntax missing)
            diagnostics.ReportUndeclaredConstantPatternHint(missing.Identifier.ValueText, missing.GetLocation());

        return ConstantPatternBinding.BindValue(services, diagnostics, expression, name, expected);
    }

    private static BoundPattern BindCase(PatternNameServices services, DiagnosticBag diagnostics,
        ExpressionSyntax name, NamedTypeSymbol definition, TypeSymbol input)
    {
        var generic = name switch
        {
            GenericNameSyntax simple => simple,
            MemberAccessExpressionSyntax { Name: GenericNameSyntax member } => member,
            QualifiedNameSyntax { Right: GenericNameSyntax right } => right,
            _ => null
        };
        TypeSymbol target = definition;
        if (generic is not null)
        {
            if (services.BindArguments(generic) is not { } arguments)
                return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.TypeMismatch);
            if (arguments.Arity != definition.Arity)
            {
                diagnostics.ReportTypeRequiresTypeArguments(definition.Name, definition.Arity, generic.GetLocation());
                return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.TypeMismatch);
            }
            if (!services.ValidateArguments(definition, generic, arguments.Types))
                return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.TypeMismatch);
            target = services.Construct(definition, arguments.Types, arguments.Arity) ?? services.ErrorType;
        }
        else if (input.TryGetUnion() is NamedTypeSymbol carrier)
        {
            target = UnionCasePatternBinding.Project(definition, carrier);
        }

        return Declare(DeclarationPatternBinding.ResolveBound(services.Declarations, name, target, input));
    }

    private static BoundDeclarationPattern Declare(TypeSymbol type)
        => new(type, new BoundDiscardDesignator(type));
}
