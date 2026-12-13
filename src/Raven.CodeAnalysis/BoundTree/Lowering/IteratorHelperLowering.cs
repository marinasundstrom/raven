using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal static class IteratorHelperLowering
{
    internal static BoundBlockStatement Current(TypeInferenceServices services, FieldSymbol current, TypeSymbol returnType) =>
        Return(ConvertIfNeeded(services, new BoundFieldAccess(current), returnType));

    internal static BoundBlockStatement Dispose(FieldSymbol state, TypeSymbol unit) =>
        new(ImmutableArray.Create<BoundStatement>(SetState(state, unit, -1), new BoundReturnStatement(null)));

    internal static BoundAssignmentStatement SetState(FieldSymbol state, TypeSymbol unit, int value)
    {
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, state.Type);
        return new BoundAssignmentStatement(new BoundFieldAssignmentExpression(null, state, literal, unit));
    }

    internal static BoundBlockStatement Reset(NamedTypeSymbol? notSupported)
    {
        if (notSupported is not null)
        {
            foreach (var constructor in notSupported.Constructors)
            {
                if (!constructor.IsStatic && constructor.Parameters.Length == 0)
                {
                    var error = new BoundObjectCreationExpression(constructor, ImmutableArray<BoundExpression>.Empty);
                    return new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(new BoundThrowStatement(error)));
                }
            }
        }

        return Return(null);
    }

    // Return self directly to preserve the enclosing generic instantiation.
    internal static BoundBlockStatement GetEnumerator(TypeInferenceMatchingServices services, TypeSymbol machine,
        FieldSymbol state, TypeSymbol returnType, IEnumerable<BoundStatement>? cancellation = null)
    {
        var start = SetState(state, services.GetSpecialType(SpecialType.System_Unit), 0);
        var result = new BoundReturnStatement(ConvertIfNeeded(services, new BoundSelfExpression(machine), returnType));
        if (cancellation is null)
            return new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(start, result));

        var statements = ImmutableArray.CreateBuilder<BoundStatement>();
        statements.Add(start);
        statements.AddRange(cancellation);
        statements.Add(result);
        return new BoundBlockStatement(statements.DrainToImmutable());
    }

    internal static BoundBlockStatement MoveNextAsync(TypeInferenceServices services, TypeSymbol machine,
        MethodSymbol moveNext, TypeSymbol returnType)
    {
        var call = new BoundInvocationExpression(moveNext, ImmutableArray<BoundExpression>.Empty,
            receiver: new BoundSelfExpression(machine));
        if (returnType is NamedTypeSymbol task)
        {
            foreach (var constructor in task.Constructors)
            {
                if (!constructor.IsStatic && constructor.Parameters is [{ Type.SpecialType: SpecialType.System_Boolean }])
                    return Return(new BoundObjectCreationExpression(constructor, [call]));
            }
        }

        return Return(ConvertIfNeeded(services, call, returnType));
    }

    private static BoundBlockStatement Return(BoundExpression? expression) =>
        new(ImmutableArray.Create<BoundStatement>(new BoundReturnStatement(expression)));

    internal static BoundExpression ConvertIfNeeded(TypeInferenceServices services, BoundExpression expression, TypeSymbol targetType)
    {
        var source = expression.Type!;
        if (SymbolEqualityComparer.Default.Equals(source, targetType))
            return expression;

        var conversion = services.ClassifyConversion(source, targetType, true);
        if (!conversion.Exists)
        {
            var isValue = source.IsValueType;
            var toReference = targetType.IsReferenceType;
            conversion = new Conversion(isImplicit: true, isReference: !isValue && toReference, isBoxing: isValue && toReference);
        }

        return new BoundConversionExpression(expression, targetType, conversion);
    }
}
