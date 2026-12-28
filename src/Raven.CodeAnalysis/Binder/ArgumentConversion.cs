using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ArgumentConversionServices : ParamsArgumentServices, CallerInfoBindingServices, RefinementServices
{
    BoundExpression Optional(ParameterSymbol parameter, SyntaxNode? callSyntax);
    BoundExpression Interpolate(InterpolatedStringExpressionSyntax syntax, BoundExpression value,
        ImmutableArray<ParameterSymbol> parameters, BoundExpression[] converted, int index, out bool handler);
    BoundExpression DeclareOut(ArgumentSyntax syntax, TypeSymbol type);
    LocalSymbol Discard(TypeSymbol type, SyntaxNode? syntax);
    BoundExpression BindLambda(BoundFunctionExpression lambda, TypeSymbol type);
    BoundFunctionExpression? Replay(BoundFunctionExpression lambda, NamedTypeSymbol type);
    bool HasLambdaErrors(BoundFunctionExpression lambda);
    bool Classify(TypeSymbol type, BoundExpression value, out TypeSymbol target, out Conversion conversion);
    void RememberDelegate(SyntaxNode syntax, BoundDelegateCreationExpression value);
}

internal static class ArgumentConversion
{
    internal static BoundExpression[] Convert(ArgumentConversionServices host, DiagnosticBag diagnostics,
        ImmutableArray<ParameterSymbol> parameters, IReadOnlyList<BoundArgument> arguments,
        SyntaxNode? callSyntax, ParameterSymbol? receiverParameter, SyntaxNode? receiverSyntax)
    {
        if (parameters.IsEmpty)
            return [];

        var converted = new BoundExpression[parameters.Length];
        if (!OverloadArgumentMapper.TryMapArguments(parameters, arguments, false, out var mapped, out var expanded, out var paramsIndex))
        {
            // Recover by position without retaining any partial named mapping.
            Array.Clear(mapped);
            var limit = Math.Min(arguments.Count, parameters.Length);
            for (var i = 0; i < limit; i++)
                mapped[i] = arguments[i];
        }

        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            if (mapped[i] is not { } argument)
            {
                converted[i] = i == paramsIndex
                    ? ParamsArgumentBinding.Bind(host, diagnostics, parameter, expanded)
                    : CallerInfoBinding.Create(host, parameter, parameters, mapped, receiverParameter, receiverSyntax,
                        expanded, paramsIndex, callSyntax) ?? host.Optional(parameter, callSyntax);
                continue;
            }

            var value = argument.Expression;
            if (argument.DirectInterpolation is { } interpolation)
            {
                value = host.Interpolate(interpolation, value, parameters, converted, i, out var handler);
                if (handler)
                {
                    converted[i] = value;
                    continue;
                }
            }

            var syntax = ParamsArgumentBinding.ArgumentSyntaxNode(argument);
            if (parameter.RefKind == RefKind.Out && value is BoundAddressOfExpression address)
            {
                if (address.IsUntypedOutDeclaration && argument.Syntax is ArgumentSyntax declaration)
                {
                    converted[i] = host.DeclareOut(declaration, parameter.GetByRefElementType());
                    continue;
                }
                if (address.IsOutDiscard)
                {
                    var local = host.Discard(parameter.GetByRefElementType(), syntax ?? callSyntax);
                    converted[i] = new BoundAddressOfExpression(new BoundLocalAccess(local));
                    continue;
                }
            }

            converted[i] = Single(host, diagnostics, value, parameter, syntax, ordinary: true);
        }
        return converted;
    }

    internal static BoundExpression Single(ArgumentConversionServices host, DiagnosticBag diagnostics,
        BoundExpression value, ParameterSymbol parameter, SyntaxNode? syntax, bool ordinary)
    {
        host.CheckImportedRange(parameter, parameter.Type, value, syntax);
        ReportNullable(diagnostics, parameter, value, syntax);
        if (parameter.RefKind is RefKind.Ref or RefKind.Out or RefKind.In)
            return value;

        var type = parameter.Type;
        if (ordinary && value is BoundFunctionExpression lambda)
        {
            value = host.BindLambda(lambda, type);
            // A catch-all delegate parameter keeps the inferred concrete signature.
            if (type is NamedTypeSymbol named && OverloadSpecificity.IsSystemDelegateLike(named) &&
                value is BoundFunctionExpression { DelegateType: NamedTypeSymbol { TypeKind: TypeKind.Delegate } inferred } bound)
                value = host.Replay(bound, inferred) ?? bound;
        }

        if (!host.ShouldConvert(value) || type.TypeKind == TypeKind.Error || value.Type is not { } source)
            return value;
        if (ordinary && value is BoundFunctionExpression function && host.HasLambdaErrors(function))
            return value;

        if (!host.Classify(type, value, out var target, out var conversion))
        {
            var location = syntax?.GetLocation() ?? parameter.Locations.FirstOrDefault();
            if (location is not null)
                host.ReportMismatch(source, type, location);
            return new BoundErrorExpression(type, null, BoundExpressionReason.TypeMismatch);
        }

        if (host.MayBeDefault(parameter, type, value, syntax))
            return new BoundErrorExpression(type, null, BoundExpressionReason.ArgumentBindingFailed);

        var result = host.Apply(value, target, conversion, syntax);
        // Semantic queries on the argument must see the selected overload.
        if (ordinary && syntax is not null && value is BoundMethodGroupExpression && result is BoundDelegateCreationExpression selected)
            host.RememberDelegate(syntax, selected);
        return result;
    }

    private static void ReportNullable(DiagnosticBag diagnostics, ParameterSymbol parameter, BoundExpression value, SyntaxNode? syntax)
    {
        if (parameter.RefKind == RefKind.Out)
            return;

        var source = value is BoundAddressOfExpression { Storage: { } storage } ? storage.Type : value.Type;
        if (source is not ({ TypeKind: TypeKind.Null } or { IsNullable: true }) || NullableMetadataFacts.ParameterAllowsNullInput(parameter))
            return;

        var target = parameter.Type is RefTypeSymbol reference ? reference.ElementType : parameter.Type;
        diagnostics.ReportCannotAssignNullToType(target.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat),
            syntax?.GetLocation() ?? parameter.Locations.FirstOrDefault() ?? Location.None);
    }
}
