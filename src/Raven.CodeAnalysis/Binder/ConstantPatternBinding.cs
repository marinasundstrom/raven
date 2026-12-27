using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ConstantPatternServices : NominalPatternDispatchServices
{
    TypeSymbol NullType { get; }
    bool HasConversion(TypeSymbol source, TypeSymbol target);
    TypeSymbol ResolveQualifier(TypeSyntax syntax);
    BoundExpression ResolveValue(MemberPatternPathSyntax path, TypeSymbol target);
}

internal static class ConstantPatternBinding
{
    internal static BoundPattern BindMember(ConstantPatternServices services, DiagnosticBag diagnostics,
        MemberPatternSyntax syntax, TypeSymbol? input)
    {
        var path = syntax.Path;
        var qualifier = path.Qualifier is { } type ? services.ResolveQualifier(type) : null;
        var name = path.Identifier.ValueText;
        var location = path.Identifier.GetLocation();
        var list = syntax.ArgumentList;
        var arguments = list is null ? ImmutableArray<PatternSyntax>.Empty : list.Arguments.ToImmutableArray();
        var argumentLocation = list?.GetLocation() ?? path.GetLocation();
        var variant = UnionCasePatternBinding.TryBind(services.UnionCases, diagnostics, name, qualifier,
            input, arguments, syntax.Designation, location, argumentLocation, bareIdentifier: false);
        if (variant is not null)
            return variant;

        if (qualifier is null && input is not null &&
            UnionMemberPatternBinding.TryBindMember(services, diagnostics, syntax, input, arguments) is { } member)
            return member;

        var subtype = SealedCasePatternBinding.TryBind(services, diagnostics, name, qualifier, input,
            location, argumentLocation, syntax.Designation, arguments, null);
        if (subtype is not null)
            return subtype;

        if (list is not null)
        {
            diagnostics.ReportCasePatternRequiresUnion(name, syntax.GetLocation());
            return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.TypeMismatch);
        }

        var target = qualifier ?? input;
        if (target is null)
        {
            diagnostics.ReportMemberAccessRequiresTargetType(name, location);
            return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.MissingType);
        }

        var expression = services.ResolveValue(path, target);
        var expected = input ?? target;
        return BindValue(services, diagnostics, expression, path, expected, services.BindDesignation(syntax.Designation, expected));
    }

    internal static BoundPattern BindValue(ConstantPatternServices services, DiagnosticBag diagnostics,
        BoundExpression expression, SyntaxNode syntax, TypeSymbol input, BoundDesignator? designator = null)
    {
        // A qualified readonly member is read at match time and cannot prove exhaustiveness.
        var symbol = expression.Symbol;
        var runtimeMember = syntax is MemberAccessExpressionSyntax or MemberPatternPathSyntax or MemberBindingExpressionSyntax &&
            symbol is PropertySymbol { IsStatic: true, SetMethod: null } or
                FieldSymbol { IsStatic: true, IsReadOnly: true, IsConst: false };
        if (!runtimeMember && symbol is LocalSymbol or ParameterSymbol or PropertySymbol or FieldSymbol { IsConst: false })
            diagnostics.ReportImplicitRuntimeValuePatternNotAllowed(syntax.ToString(), syntax.GetLocation());

        if (expression is BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral } or
            BoundTypeExpression { Type: NullTypeSymbol })
        {
            var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, services.NullType);
            return new BoundConstantPattern(literal, designator);
        }

        var type = expression.Type;
        if (type is null)
        {
            diagnostics.ReportMatchExpressionArmPatternInvalid("unknown", Display(input), syntax.GetLocation());
            return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.MissingType);
        }

        if (type.TypeKind == TypeKind.Error || input.TypeKind == TypeKind.Error)
            return new BoundConstantPattern(expression, designator, BoundExpressionReason.TypeMismatch);

        var constant = expression switch
        {
            BoundLiteralExpression literal => literal.Value,
            _ when !ReferenceEquals(type, input) && symbol is FieldSymbol { IsConst: true } field => field.GetConstantValue(),
            _ => null
        };
        if (!services.HasConversion(type, input) || !ConstantValueEvaluator.FitsIntegralPattern(input, constant))
        {
            diagnostics.ReportMatchExpressionArmPatternInvalid(Display(type), Display(input), syntax.GetLocation());
            return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.TypeMismatch);
        }

        return runtimeMember && designator is null
            ? new BoundComparisonPattern(input, BoundComparisonPatternOperator.Equals, expression)
            : new BoundConstantPattern(expression, designator);
    }

    private static string Display(TypeSymbol type)
        => type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
}
