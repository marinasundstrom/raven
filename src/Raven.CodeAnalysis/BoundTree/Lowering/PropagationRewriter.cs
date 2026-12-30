using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface PropagationServices
{
    LocalSymbol CreateLocal(string name, TypeSymbol type, bool isMutable);
    Conversion Classify(TypeSymbol source, TypeSymbol target, bool includeUserDefined);
    BoundExpression ConvertIfNeeded(BoundExpression expression, TypeSymbol target);
}

internal sealed record PropagateLowering(List<BoundStatement> Statements, BoundExpression SuccessExpression)
{
    internal PropagateLowering WithConversion(BoundConversionExpression conversion)
        => new(Statements, conversion.Update(SuccessExpression, conversion.Type!, conversion.Conversion,
            conversion.IsNullableSuppression, conversion.IsChecked));
}

internal readonly struct PropagationRewriter(BoundTreeRewriter visitor, PropagationServices services,
    TypeSymbol unitType, TypeSymbol exceptionType, bool captureExceptions)
{
    internal PropagateLowering? Rewrite(BoundPropagateExpression node)
    {
        if (node.Operand.Type is not { TypeKind: not TypeKind.Error } type ||
            type.GetNonNullableType() is not NamedTypeSymbol carrier)
            return null;

        var method = node.TryGetOutputMethod;
        if (method is null)
        {
            if (!UnionFacts.UsesCarrierRepresentation(carrier))
                return null;

            method = PropagationAccessors.Find(carrier, node.OkCaseType, node.OkCaseName, node.OkType);
            if (method is null)
                return null;
        }

        var output = Temporary("propagateOk", method.Parameters[0].GetByRefElementType());
        var operand = Temporary("propagateOperand", type);
        var initializer = visitor.VisitExpression(node.Operand) ?? node.Operand;
        var handler = captureExceptions ? Catch(node) : null;
        var failure = Failure(node, operand, carrier);
        if (failure is null || Success(node, output) is not { Type.TypeKind: not TypeKind.Error } success)
            return null;

        var statements = PropagationLowering.Build(operand, initializer, output, method, failure, unitType, handler);
        return new PropagateLowering(statements, success);
    }

    private BoundLocalAccess Temporary(string name, TypeSymbol type)
        => new(services.CreateLocal(name, type, true));

    private BoundCatchClause? Catch(BoundPropagateExpression node)
    {
        var parameters = node.EnclosingErrorConstructor.Parameters;
        if (parameters.Length > 1)
            return null;

        BoundExpression? payload = null;
        LocalSymbol? local = null;
        if (parameters.Length == 1)
        {
            var target = parameters[0].Type;
            var conversion = services.Classify(exceptionType, target, true);
            if (!conversion.Exists)
                return null;

            local = services.CreateLocal("propagateException", exceptionType, false);
            payload = ConvertError(new BoundLocalAccess(local), target, conversion);
        }

        return new BoundCatchClause(exceptionType, local, null, null, Return(Error(node, payload)));
    }

    private BoundBlockStatement? Failure(BoundPropagateExpression node, BoundLocalAccess operand, NamedTypeSymbol carrier)
    {
        var parameters = node.EnclosingErrorConstructor.Parameters;
        var method = node.TryGetResidualMethod;
        if (method is null && parameters.Length == 0)
            return Return(Error(node, null));
        if (parameters.Length != 1)
            return null;

        PropertySymbol? property = null;
        if (method is null)
        {
            if (node.ErrorCaseType is not NamedTypeSymbol variant)
                return null;
            method = PropagationAccessors.Find(carrier, variant, node.ErrorCaseName, null);
            if (method is null)
                return null;
            property = Property(variant, "Data") ?? Property(variant, "Error") ?? Property(variant, "Value");
            if (property is null)
                return null;
        }

        var storage = Temporary(property is null ? "propagateResidual" : "propagateError", method.Parameters[0].GetByRefElementType());
        BoundExpression source = property is null ? storage : new BoundMemberAccessExpression(storage, property);
        var payload = ConvertError(source, parameters[0].Type, node.ErrorConversion);
        return PropagationLowering.Failure(operand, storage, method, Error(node, payload), exceptionType);
    }

    private static PropertySymbol? Property(NamedTypeSymbol type, string name)
    {
        foreach (var member in type.GetMembers(name))
        {
            if (member is PropertySymbol property)
                return property;
        }

        return null;
    }

    private static BoundBlockStatement Return(BoundExpression result)
        => new(ImmutableArray.Create<BoundStatement>(new BoundReturnStatement(result)));

    private BoundExpression ConvertError(BoundExpression source, TypeSymbol target, Conversion conversion)
    {
        var converted = conversion.Exists && !conversion.IsIdentity
            ? new BoundConversionExpression(source, target, conversion)
            : services.ConvertIfNeeded(source, target);
        // Synthesized conversions need the ordinary visitor to materialize union injections.
        return visitor.VisitExpression(converted) ?? converted;
    }

    private BoundExpression Error(BoundPropagateExpression node, BoundExpression? payload)
    {
        var constructor = node.EnclosingErrorConstructor;
        BoundExpression[] arguments = payload is null ? [] : [payload];
        BoundExpression result = constructor.MethodKind == MethodKind.Constructor
            ? new BoundObjectCreationExpression(constructor, arguments)
            : new BoundInvocationExpression(constructor, arguments);
        var target = node.EnclosingResultType;
        if (result.Type is not { } source || SymbolEqualityComparer.Default.Equals(source, target))
            return result;

        if (!target.TryGetUnionCarrierConstructor(source, out var carrier))
            return services.ConvertIfNeeded(result, target);

        var parameter = carrier.Parameters[0].Type;
        if (!SymbolEqualityComparer.Default.Equals(source, parameter) &&
            services.Classify(source, parameter, false) is { Exists: true, IsIdentity: false } conversion)
            result = new BoundConversionExpression(result, parameter, conversion);

        return new BoundObjectCreationExpression(carrier, [result]);
    }

    private BoundExpression? Success(BoundPropagateExpression node, BoundLocalAccess output)
    {
        if (node.OkCaseType is null || PropagationAccessors.CarriesPayload(output.Local.Type, node.OkType))
            return services.ConvertIfNeeded(output, node.OkType);

        if (node.OkCaseType is not NamedTypeSymbol variant ||
            (node.OkValueProperty ?? Property(variant, "Value")) is not { } property)
            return null;

        var receiver = services.ConvertIfNeeded(output, variant);
        return services.ConvertIfNeeded(new BoundMemberAccessExpression(receiver, property), node.OkType);
    }
}
