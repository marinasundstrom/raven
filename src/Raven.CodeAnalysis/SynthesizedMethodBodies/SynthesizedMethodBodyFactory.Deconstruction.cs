using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundBlockStatement CreateAutoPropertyAccessorBody(
        BinaryOperatorServices services, MethodSymbol method, SourcePropertySymbol property)
    {
        if (property.BackingField is not { } backingField)
            return CreateImplicitUnitReturnBody();

        var receiver = property.IsStatic ? null : new BoundSelfExpression(method.ContainingType!);
        if (method.MethodKind == MethodKind.PropertyGet)
            return new BoundBlockStatement([new BoundReturnStatement(new BoundFieldAccess(receiver, backingField))]);

        var parameters = method.Parameters;
        if (parameters.IsDefaultOrEmpty)
            return CreateImplicitUnitReturnBody();

        var assignment = new BoundFieldAssignmentExpression(
            receiver, backingField,
            CreateConversion(services, new BoundParameterAccess(parameters[0]), backingField.Type),
            services.GetSpecialType(SpecialType.System_Unit));
        return new BoundBlockStatement([new BoundAssignmentStatement(assignment), CreateImplicitUnitReturn()]);
    }

    internal static BoundBlockStatement CreateNominalDeconstructBody(
        BinaryOperatorServices services, MethodSymbol method, ImmutableArray<SourcePropertySymbol> properties)
    {
        var parameters = method.Parameters;
        var count = Math.Min(properties.Length, parameters.Length);
        var statements = ImmutableArray.CreateBuilder<BoundStatement>(count + 1);
        for (var index = 0; index < count; index++)
        {
            var property = ResolveNominalDeconstructProperty(method.ContainingType, properties[index]);
            if (property.GetMethod is not null)
                statements.Add(CreateDeconstructAssignment(services, method, parameters[index], property));
        }

        statements.Add(CreateImplicitUnitReturn());
        return new BoundBlockStatement(statements.DrainToImmutable());
    }

    private static PropertySymbol ResolveNominalDeconstructProperty(NamedTypeSymbol? containingType, SourcePropertySymbol property)
    {
        if (containingType is null)
            return property;

        foreach (var member in containingType.GetMembers(property.Name))
        {
            if (member is PropertySymbol candidate &&
                SymbolEqualityComparer.Default.Equals(candidate.OriginalDefinition ?? candidate, property))
                return candidate;
        }

        return property;
    }

    internal static BoundBlockStatement CreateUnionCaseDeconstructBody(
        BinaryOperatorServices services, MethodSymbol method, UnionCaseTypeSymbol caseType)
    {
        // Binding already excluded by-ref constructor inputs and named each output after its property.
        var parameters = method.Parameters;
        var statements = ImmutableArray.CreateBuilder<BoundStatement>(parameters.Length + 1);
        foreach (var parameter in parameters)
        {
            foreach (var member in caseType.GetMembers(parameter.Name))
            {
                if (member is not PropertySymbol { GetMethod: not null } property)
                    continue;

                statements.Add(CreateDeconstructAssignment(services, method, parameter, property));
                break;
            }
        }

        statements.Add(CreateImplicitUnitReturn());
        return new BoundBlockStatement(statements.DrainToImmutable());
    }

    private static BoundAssignmentStatement CreateDeconstructAssignment(
        BinaryOperatorServices services, MethodSymbol method, ParameterSymbol parameter, PropertySymbol property)
    {
        var target = parameter.GetByRefElementType();
        var value = CreateSelfPropertyGetterAccess(method, property);
        var converted = CreateConversion(services, value, target);
        return new BoundAssignmentStatement(new BoundByRefAssignmentExpression(
            new BoundParameterAccess(parameter), target, converted, method.ReturnType));
    }

    private static BoundExpression CreateConversion(BinaryOperatorServices services, BoundExpression expression, TypeSymbol targetType)
    {
        var source = expression.Type ?? throw new InvalidOperationException("Synthesized conversion requires a typed operand.");
        var conversion = services.ClassifyConversion(source, targetType, includeUserDefined: false);
        if (!conversion.Exists)
            throw new InvalidOperationException($"Failed to bind synthesized conversion from '{source}' to '{targetType}'.");

        return new BoundConversionExpression(expression, targetType, conversion);
    }

    private static BoundBlockStatement CreateImplicitUnitReturnBody()
        => new([CreateImplicitUnitReturn()]);

    private static BoundBlockStatement WithImplicitUnitReturn(List<BoundStatement> statements)
    {
        statements.Add(CreateImplicitUnitReturn());
        return new BoundBlockStatement(statements);
    }

    private static BoundReturnStatement CreateImplicitUnitReturn() => new(null);
}
