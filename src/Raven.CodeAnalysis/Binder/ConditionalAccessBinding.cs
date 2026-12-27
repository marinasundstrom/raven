using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ConditionalAccessServices : CarrierOperatorServices
{
    NamedTypeSymbol? CommonResultError(NamedTypeSymbol carrier, TypeSymbol left, TypeSymbol right);
    BoundExpression BindContinuation(ExpressionSyntax syntax, BoundExpression receiver, TypeSymbol? lookup);
    BoundExpression EventReceiver(EventSymbol symbol, BoundMemberAccessExpression access, ExpressionSyntax syntax);
}

internal static class ConditionalAccessBinding
{
    private static BoundCarrierKind Kind(TypeSymbol type) => type switch
    {
        NamedTypeSymbol { Name: OptionalFacts.TypeName, Arity: 1, TypeArguments.Length: 1 } => BoundCarrierKind.Optional,
        NamedTypeSymbol { Name: "Result", Arity: 2, TypeArguments.Length: 2 } => BoundCarrierKind.Result,
        _ => BoundCarrierKind.Nullable
    };

    internal static TypeSymbol? LookupType(TypeSymbol? type)
    {
        if (type is null)
            return null;
        type = type.UnwrapLiteralType() ?? type;
        if (type is NamedTypeSymbol named && Kind(named) != BoundCarrierKind.Nullable)
            return named.TypeArguments[0].GetNonNullableType();
        return type.GetNonNullableType();
    }

    internal static BoundExpression Bind(ConditionalAccessServices services, DiagnosticBag diagnostics,
        ConditionalAccessExpressionSyntax syntax, BoundExpression receiver)
    {
        if (receiver is BoundErrorExpression)
            return receiver;

        var type = receiver.Type ?? services.ErrorType;
        while (type.IsAlias && type.UnderlyingSymbol is TypeSymbol alias)
            type = alias;
        if ((type.UnwrapLiteralType() ?? type) is NamedTypeSymbol carrier)
        {
            var kind = Kind(carrier);
            if (kind != BoundCarrierKind.Nullable)
            {
                if (syntax.WhenNotNull is ConditionalAccessExpressionSyntax nested)
                {
                    var prefix = Map(services, diagnostics, syntax, nested.Expression, receiver, carrier, kind);
                    return Bind(services, diagnostics, nested, prefix);
                }
                return Map(services, diagnostics, syntax, syntax.WhenNotNull, receiver, carrier, kind);
            }
            if (services.Resolve(carrier) is { Kind: PropagationKind.Contract } protocol)
            {
                var value = CarrierOperatorBinding.Propagate(services, diagnostics, receiver, syntax.OperatorToken, protocol);
                return value is BoundErrorExpression ? value :
                    services.BindContinuation(syntax.WhenNotNull, value, value.Type ?? services.ErrorType);
            }
        }

        if (receiver is BoundMemberAccessExpression { Member: EventSymbol symbol } access)
        {
            receiver = services.EventReceiver(symbol, access, syntax.Expression);
            if (receiver is BoundErrorExpression)
                return receiver;
        }
        if (receiver.Type is { TypeKind: not TypeKind.Error, IsNullable: false, IsReferenceType: false } invalid)
            diagnostics.ReportConditionalAccessRequiresNullableReceiver(
                invalid.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.OperatorToken.GetLocation());

        var lookup = LookupType(receiver.Type);
        var placeholder = new BoundConditionalReceiverExpression(lookup ?? services.ErrorType);
        var branch = services.BindContinuation(syntax.WhenNotNull, placeholder, lookup);
        return new BoundConditionalAccessExpression(receiver, branch, (branch.Type ?? services.ErrorType).GetNullableType());
    }

    private static BoundExpression Map(ConditionalAccessServices services, DiagnosticBag diagnostics,
        ConditionalAccessExpressionSyntax syntax, ExpressionSyntax operation, BoundExpression receiver, NamedTypeSymbol carrier, BoundCarrierKind kind)
    {
        if (!UnionFacts.UsesCarrierRepresentation(carrier))
            return new BoundErrorExpression(services.ErrorType, null, BoundExpressionReason.UnsupportedOperation);

        var arguments = carrier.TypeArguments;
        var payload = arguments[0];
        var local = services.Temp("payload", payload, syntax);
        var branch = services.BindContinuation(operation, new BoundLocalAccess(local), payload);
        var access = branch.Type ?? services.ErrorType;
        var member = operation is MemberBindingExpressionSyntax or InvocationExpressionSyntax { Expression: MemberBindingExpressionSyntax };
        var output = access.UnwrapLiteralType() ?? access;
        if (!member)
            output = output.GetNonNullableType();
        var error = kind == BoundCarrierKind.Result ? arguments[1] : null;
        var compose = member && output is NamedTypeSymbol returned && Kind(returned) == kind &&
            SymbolEqualityComparer.Default.Equals(returned.OriginalDefinition ?? returned, carrier.OriginalDefinition ?? carrier) &&
            (error is null || SymbolEqualityComparer.Default.Equals(returned.TypeArguments[1], error));
        var result = compose ? output : error is null ? carrier.Construct(output) : carrier.Construct(output, error);
        if (!compose && member && error is not null && output is NamedTypeSymbol nested &&
            SymbolEqualityComparer.Default.Equals(nested.OriginalDefinition, carrier.OriginalDefinition) &&
            services.CommonResultError(carrier, error, nested.TypeArguments[1]) is { } common)
        {
            result = carrier.Construct(nested.TypeArguments[0], common);
            error = common;
        }
        ValidateReturn(services, diagnostics, syntax, kind, result, error);
        if (result is not NamedTypeSymbol mapped)
            return new BoundCarrierConditionalAccessExpression(receiver, kind, payload, local, branch, result);

        var same = ReferenceEquals(carrier, mapped);
        if (kind == BoundCarrierKind.Optional)
        {
            var input = FindCase(carrier, OptionalFacts.SomeCaseName);
            var some = same ? input.Type : FindCase(mapped, OptionalFacts.SomeCaseName).Type;
            var none = FindCase(mapped, OptionalFacts.NoneCaseName).Type;
            return new BoundCarrierConditionalAccessExpression(receiver, kind, payload, local, branch, mapped, mapped,
                optionSomeCaseType: some, optionNoneCaseType: none, optionTryGetValueMethod: input.Extractor,
                optionSomeValueGetter: Getter(input.Type, "Value") ?? Getter(input.Type, "Item") ?? Getter(input.Type, "Payload"),
                optionSomeCtor: Constructor(some, 1), optionNoneCtorOrFactory: Constructor(none, 0),
                optionImplicitFromSome: Conversion(mapped, some), optionImplicitFromNone: Conversion(mapped, none));
        }

        var success = FindCase(carrier, ResultFacts.OkCaseName);
        var failure = Failure(carrier);
        var ok = same ? success.Type : FindCase(mapped, ResultFacts.OkCaseName).Type;
        var failed = same ? failure.Type : Failure(mapped).Type;
        var value = Getter(success.Type, "Value");
        var data = ErrorGetter(failure.Type);
        return new BoundCarrierConditionalAccessExpression(receiver, kind, payload, local, branch, mapped, mapped,
            success.Type, failure.Type, value, data, ok, failed, success.Extractor, failure.Extractor,
            same ? value : Getter(ok, "Value"), same ? data : ErrorGetter(failed),
            Constructor(ok, 1), Constructor(failed, 1) ?? Constructor(failed, 0),
            Conversion(mapped, ok), Conversion(mapped, failed));
    }

    private static void ValidateReturn(ConditionalAccessServices services, DiagnosticBag diagnostics,
        ConditionalAccessExpressionSyntax syntax, BoundCarrierKind kind, TypeSymbol result, TypeSymbol? error)
    {
        if (syntax.Parent is not (ReturnStatementSyntax or ArrowExpressionClauseSyntax) ||
            services.EnclosingCarrier is not { TypeKind: not TypeKind.Error } enclosing)
            return;
        var expected = kind == BoundCarrierKind.Result ? PropagationKind.Result : PropagationKind.Optional;
        var target = services.Resolve(enclosing);
        if (target?.Kind != expected)
        {
            diagnostics.ReportCannotConvertFromTypeToType(
                result.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                enclosing.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.OperatorToken.GetLocation());
            return;
        }
        if (error is not null && target.ErrorPayloadType is { } residual)
            CarrierOperatorBinding.ResidualConversion(services, diagnostics, error, residual, syntax.OperatorToken);
    }

    internal readonly record struct Case(NamedTypeSymbol? Type, MethodSymbol? Extractor);

    private static Case Failure(NamedTypeSymbol carrier)
    {
        var failure = FindCase(carrier, ResultFacts.FailureCaseName);
        return failure.Type is null ? FindCase(carrier, ResultFacts.LegacyErrorCaseName) : failure;
    }

    internal static Case FindCase(NamedTypeSymbol carrier, string name)
    {
        foreach (var member in carrier.GetMembers("TryGetValue"))
        {
            if (member is not MethodSymbol { IsStatic: false } method)
                continue;
            var parameters = method.Parameters;
            if (parameters.Length != 1 || parameters[0].RefKind is not (RefKind.Out or RefKind.Ref) ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean)
                continue;
            if (parameters[0].GetByRefElementType().GetNonNullableType() is NamedTypeSymbol output && Matches(carrier, output, name))
                return new Case(output, method);
        }
        foreach (var ctor in carrier.Constructors)
        {
            if (ctor.IsStatic)
                continue;
            var parameters = ctor.Parameters;
            if (parameters.Length == 1 && parameters[0].Type.GetNonNullableType() is NamedTypeSymbol input && Matches(carrier, input, name))
                return new Case(input, null);
        }
        foreach (var nested in carrier.GetTypeMembers(name))
            return new Case(nested, null);
        foreach (var nested in carrier.GetTypeMembers())
            if (Matches(carrier, nested, name))
                return new Case(nested, null);
        if (carrier.TryGetUnion() is { } union)
            foreach (var variant in union.Variants)
                if (variant is NamedTypeSymbol named && named.Name == name)
                    return new Case(named, null);
        return default;
    }

    private static bool Matches(NamedTypeSymbol carrier, NamedTypeSymbol variant, string name)
    {
        if (variant.Name == name)
            return true;
        var metadata = (variant.OriginalDefinition as NamedTypeSymbol ?? variant).MetadataName;
        // The out value also strips generic arity from unprefixed metadata names.
        UnionFacts.TryGetLogicalCaseNameFromMetadata(carrier.Name, metadata, out var logical);
        if (logical == name)
            return true;
        return carrier.OriginalDefinition is NamedTypeSymbol definition && definition.Name != carrier.Name &&
            UnionFacts.TryGetLogicalCaseNameFromMetadata(definition.Name, metadata, out logical) && logical == name;
    }

    private static MethodSymbol? ErrorGetter(NamedTypeSymbol? type) => Getter(type, "Data") ?? Getter(type, "Value");

    private static MethodSymbol? Getter(NamedTypeSymbol? type, string name)
    {
        if (type is not null)
            foreach (var member in type.GetMembers(name))
                if (member is PropertySymbol { GetMethod: { } getter })
                    return getter;
        return null;
    }

    private static MethodSymbol? Constructor(NamedTypeSymbol? type, int count)
    {
        if (type is not null)
            foreach (var ctor in type.Constructors)
                if (!ctor.IsStatic && ctor.Parameters.Length == count)
                    return ctor;
        return null;
    }

    private static MethodSymbol? Conversion(NamedTypeSymbol carrier, NamedTypeSymbol? from)
    {
        if (from is not null)
            foreach (var member in carrier.GetMembers("op_Implicit"))
                if (member is MethodSymbol { IsStatic: true } method && method.ReturnType.MetadataIdentityEquals(carrier) &&
                    method.Parameters is [var input] && input.Type.MetadataIdentityEquals(from))
                    return method;
        return null;
    }
}
