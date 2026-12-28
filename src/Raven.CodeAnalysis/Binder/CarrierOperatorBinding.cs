using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface CarrierOperatorServices
{
    TypeSymbol ErrorType { get; }
    TypeSymbol UnitType { get; }
    NamedTypeSymbol? EnclosingCarrier { get; }
    PropagationInfo? Resolve(NamedTypeSymbol carrier);
    Conversion Classify(TypeSymbol source, TypeSymbol target);
    LocalSymbol Temp(string name, TypeSymbol type, SyntaxNode syntax);
    BoundExpression UnwrapFailure();
}

internal static class CarrierOperatorBinding
{
    internal static NamedTypeSymbol? EnclosingCarrier(Binder scope)
    {
        if (AwaitExpressionBinding.EnclosingMethod(scope) is not { ReturnType: { } declared } method)
            return null;

        var type = Unalias(declared);
        if (method.IsAsync)
            type = AsyncReturnTypeUtilities.ExtractAsyncResultType(scope.Compilation, type) ?? type;
        return type as NamedTypeSymbol;
    }

    internal static BoundExpression UnwrapFailure(Compilation compilation)
    {
        if (compilation.GetTypeByMetadataName("System.InvalidOperationException") is { } exception)
        {
            foreach (var constructor in exception.Constructors)
            {
                if (!constructor.IsStatic && constructor.Parameters.IsEmpty)
                    return new BoundObjectCreationExpression(constructor, []);
            }
        }

        return new BoundDefaultValueExpression(compilation.GetSpecialType(SpecialType.System_Exception));
    }

    internal static TypeSymbol Unalias(TypeSymbol type)
    {
        while (type.IsAlias && type.UnderlyingSymbol is TypeSymbol alias)
            type = alias;
        return type;
    }

    internal static BoundExpression Propagate(CarrierOperatorServices services, DiagnosticBag diagnostics,
        BoundExpression operand, SyntaxToken token, PropagationInfo? known = null)
    {
        if (operand is BoundErrorExpression)
            return operand;

        var type = Unalias(operand.Type ?? services.ErrorType);
        if (type.TypeKind == TypeKind.Error)
            return new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.TypeMismatch);

        var source = known ?? (type is NamedTypeSymbol named ? services.Resolve(named) : null);
        if (source is null)
        {
            diagnostics.ReportOperatorCannotBeAppliedToOperandOfType("?", Display(type), token.GetLocation());
            return new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.TypeMismatch);
        }

        var enclosing = services.EnclosingCarrier;
        var target = ReferenceEquals(enclosing, source.UnionType) ? source :
            enclosing is null ? null : services.Resolve(enclosing);
        if (target is null || !PropagationBinding.Compatible(source, target))
        {
            diagnostics.ReportOperatorCannotBeAppliedToOperandOfType("?", Display(type), token.GetLocation());
            if (enclosing is not null)
                diagnostics.ReportCannotConvertFromTypeToType(Display(source.UnionType), Display(enclosing), token.GetLocation());
            return new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.UnsupportedOperation);
        }

        var factory = ResidualFactory(target);
        if (factory is null)
            return new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.UnsupportedOperation);

        var conversion = source.ErrorPayloadType is { } from && target.ErrorPayloadType is { } to
            ? ResidualConversion(services, diagnostics, from, to, token) : default;
        return new BoundPropagateExpression(operand, source.OkPayloadType, source.ErrorPayloadType, target.UnionType,
            factory, source.OkCaseName, source.ErrorCaseName, source.ErrorCaseHasPayload, source.OkCaseType,
            source.ErrorCase, ValueProperty(source), null, conversion,
            tryGetOutputMethod: source.TryGetOutputMethod, tryGetResidualMethod: source.TryGetResidualMethod);
    }

    private static MethodSymbol? ResidualFactory(PropagationInfo target)
    {
        if (target.ResidualFactoryMethod is { } factory)
            return factory;
        if (target.ErrorCase is not { } failure)
            return null;
        var arity = failure.ConstructorParameters.Length;
        foreach (var constructor in failure.Constructors)
            if (constructor.Parameters.Length == arity)
                return constructor;
        return null;
    }

    private static PropertySymbol? ValueProperty(PropagationInfo source)
    {
        if (source.OkCaseType is NamedTypeSymbol variant)
            foreach (var member in variant.GetMembers("Value"))
                if (member is PropertySymbol property)
                    return property;
        return null;
    }

    private static string Display(TypeSymbol type)
        => type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);

    internal static Conversion ResidualConversion(CarrierOperatorServices services, DiagnosticBag diagnostics,
        TypeSymbol source, TypeSymbol target, SyntaxToken token)
    {
        var conversion = services.Classify(source, target);
        if (!conversion.Exists || !conversion.IsImplicit)
        {
            diagnostics.ReportCannotConvertFromTypeToType(Display(source), Display(target), token.GetLocation());
            return default;
        }
        if (!conversion.IsIdentity && conversion.IsUserDefined && conversion.MethodSymbol is { } method)
            diagnostics.ReportResultPropagationImplicitErrorConversion(Display(source), Display(target),
                method.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), token.GetLocation());
        return conversion;
    }

    internal static BoundExpression Unwrap(CarrierOperatorServices services, DiagnosticBag diagnostics,
        PostfixOperatorExpressionSyntax syntax, BoundExpression operand, PropagationInfo source)
    {
        var extractedType = source.OkCaseType ?? source.OkPayloadType;
        var extraction = source.TryGetOutputMethod ??
            PropagationBinding.Extraction(source.UnionType, "TryGetValue", extractedType, false);
        var type = operand.Type ?? source.UnionType;
        if (extraction is null)
        {
            diagnostics.ReportOperatorCannotBeAppliedToOperandOfType("!", type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat),
                syntax.OperatorToken.GetLocation());
            return new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.UnsupportedOperation);
        }

        // Capture the receiver once, including mutable value-type carriers.
        var receiver = services.Temp("unwrapOperand", type, syntax);
        var output = services.Temp("unwrapOutput", extractedType, syntax);
        var access = new BoundLocalAccess(output);
        var condition = new BoundInvocationExpression(extraction, [new BoundAddressOfExpression(access)],
            new BoundLocalAccess(receiver), requiresReceiverAddress: type.IsValueType);
        BoundExpression value = access;
        if (source.OkCaseType is NamedTypeSymbol)
        {
            if (ValueProperty(source) is not { } property)
                return new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.UnsupportedOperation);
            value = new BoundMemberAccessExpression(access, property);
        }

        var failure = new BoundThrowStatement(services.UnwrapFailure(), compilerFailure: "Carrier unwrap failed");
        return new BoundBlockExpression([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(receiver, operand)]),
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(output, null)]),
            new BoundIfStatement(condition, new BoundBlockStatement([]), new BoundBlockStatement([failure])),
            new BoundExpressionStatement(value)
        ], services.UnitType);
    }
}
