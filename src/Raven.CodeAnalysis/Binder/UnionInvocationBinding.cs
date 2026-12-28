using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface UnionInvocationServices : ConstructorServices, InvocationOperandServices
{
    BoundExpression FieldValue(ExpressionSyntax expression, TypeSymbol? target);
}

internal static class UnionInvocationBinding
{
    internal static BoundExpression Bind(UnionInvocationServices host, BoundUnionCaseExpression callee, InvocationExpressionSyntax syntax)
    {
        var target = host.Target(syntax);
        var targetUnion = Carrier(target);
        var type = callee.CaseType;
        var union = callee.UnionType;
        if (targetUnion is not null && SameFamily(union, targetUnion))
        {
            union = targetUnion;
            type = ConstructorInference.ProjectCase(type, union);
        }

        var result = BindFields(host, type, syntax, target) ??
            ConstructorBinding.Bind(host, type, syntax, syntax.Expression, null);
        if (result is not BoundObjectCreationExpression creation)
            return result;

        var constructor = creation.Constructor;
        var caseType = constructor.ContainingType as NamedTypeSymbol ?? type;
        var arguments = creation.Arguments.ToImmutableArray();
        union = ResolveCarrier(host, union, caseType, syntax, targetUnion);
        var projected = union.TryGetUnion() is null ? caseType : ConstructorInference.ProjectCase(caseType, union);
        if (!SymbolEqualityComparer.Default.Equals(projected, caseType))
        {
            foreach (var candidate in projected.Constructors)
            {
                var converted = ProjectArguments(host.Scope.Compilation, candidate, arguments);
                if (!converted.IsDefault)
                    return new BoundUnionCaseExpression(union, projected, candidate, converted);
            }

            // Preserve the inferred carrier so the normal conversion diagnostic can run.
            if (caseType.TryGetUnionCase() is { } variant)
                union = UnionCarrierInference.Project(caseType, variant) ?? variant.Union;
        }
        return new BoundUnionCaseExpression(union, caseType, constructor, arguments);
    }

    private static ImmutableArray<BoundExpression> ProjectArguments(Compilation compilation, MethodSymbol candidate,
        ImmutableArray<BoundExpression> arguments)
    {
        var parameters = candidate.Parameters;
        if (parameters.Length != arguments.Length)
            return default;

        ImmutableArray<BoundExpression>.Builder? converted = null;
        for (var i = 0; i < arguments.Length; i++)
        {
            var argument = arguments[i];
            var target = parameters[i].Type;
            var conversion = compilation.ClassifyConversion(argument.Type!, target);
            if (!conversion.Exists || !conversion.IsImplicit)
                return default;
            if (!conversion.IsIdentity)
            {
                converted ??= arguments.ToBuilder();
                converted[i] = new BoundConversionExpression(argument, target, conversion);
            }
        }
        return converted is null ? arguments : converted.MoveToImmutable();
    }

    private static BoundExpression? BindFields(UnionInvocationServices host, NamedTypeSymbol type,
        InvocationExpressionSyntax syntax, TypeSymbol? target)
    {
        if (syntax.Initializer is not { } initializer)
            return null;

        var entries = initializer.Entries;
        foreach (var entry in entries)
        {
            if (entry is not ObjectInitializerAssignmentEntrySyntax)
                return null;
        }

        var diagnostics = host.Scope.Diagnostics;
        if (ConstructorInference.IsOpen(type))
        {
            type = ConstructorInference.FromTarget(type, target) ?? type;
            if (ConstructorInference.IsOpen(type))
            {
                diagnostics.ReportTypeRequiresTypeArguments(type.Name, type.Arity, syntax.Expression.GetLocation());
                return new BoundErrorExpression(type, null, BoundExpressionReason.OtherError);
            }
        }

        var constructors = type.Constructors;
        if (constructors.IsDefaultOrEmpty)
            return null;

        var constructor = constructors[0];
        var parameters = constructor.Parameters;
        var inputs = syntax.ArgumentList.Arguments;
        var arguments = new BoundArgument[inputs.Count + entries.Count];
        var names = arguments.Length > 1 ? new HashSet<string>(StringComparer.Ordinal) : null;
        var failed = false;
        for (var i = 0; i < inputs.Count; i++)
        {
            var argument = InvocationOperandBinding.BindSelected(host, diagnostics, inputs[i], constructor, i, extension: false);
            if (ArgumentDiagnostics.HasExpressionErrors(argument.Expression))
                failed = true;
            if (argument.Name is { } name)
                names?.Add(name);
            arguments[i] = argument;
        }

        for (var i = 0; i < entries.Count; i++)
        {
            var assignment = (ObjectInitializerAssignmentEntrySyntax)entries[i];
            if (assignment.EqualsToken.Kind != SyntaxKind.EqualsToken)
            {
                host.FieldValue(assignment.Expression, null);
                return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.ArgumentBindingFailed);
            }

            var label = assignment.Name;
            var name = label.Identifier.ValueText;
            if (names is not null && !names.Add(name))
                diagnostics.ReportWithExpressionMemberAssignedMultipleTimes(name, label.GetLocation());

            var index = OverloadArgumentMapper.FindParameterIndex(parameters, name);
            var value = host.FieldValue(assignment.Expression, index < 0 ? null : parameters[index].Type);
            if (ArgumentDiagnostics.HasExpressionErrors(value))
                failed = true;
            arguments[inputs.Count + i] = new BoundArgument(value, RefKind.None, name, assignment);
        }

        if (failed)
            return new BoundErrorExpression(type, null, BoundExpressionReason.ArgumentBindingFailed);
        if (!OverloadArgumentMapper.TryMapArguments(parameters, arguments, false, out _))
        {
            diagnostics.ReportNoOverloadForMethod("constructor for type", type.Name, arguments.Length, syntax.GetLocation());
            return new BoundErrorExpression(type, null, BoundExpressionReason.OverloadResolutionFailed);
        }

        var location = syntax.Expression.GetLocation();
        if (!host.Accessible(constructor, location))
            return new BoundErrorExpression(type, null, BoundExpressionReason.Inaccessible);
        host.ReportUse(constructor, location);
        return new BoundObjectCreationExpression(constructor, host.Convert(constructor, arguments, syntax));
    }

    private static UnionSymbol? Carrier(TypeSymbol? type) => type.TryGetUnion() ?? type.TryGetUnionCase()?.Union;

    private static bool SameFamily(NamedTypeSymbol left, NamedTypeSymbol right)
        => SymbolEqualityComparer.Default.Equals(left.OriginalDefinition, right.OriginalDefinition);

    private static NamedTypeSymbol ResolveCarrier(UnionInvocationServices host, NamedTypeSymbol union,
        NamedTypeSymbol caseType, InvocationExpressionSyntax syntax, UnionSymbol? target)
    {
        if (caseType.TryGetUnionCase()?.Union is { } inferred &&
            ConstructorInference.IsOpen(union) && !ConstructorInference.IsOpen(inferred))
            union = inferred;

        // A qualified call can carry concrete arguments missing from the case itself.
        if (syntax.Expression is MemberAccessExpressionSyntax member &&
            host.BindValue(member.Expression, null) is BoundTypeExpression { Type: NamedTypeSymbol receiver } &&
            Carrier(receiver) is { } qualified &&
            (ConstructorInference.IsOpen(union) || !ConstructorInference.IsOpen(qualified)))
            union = qualified;

        return target is not null && SameFamily(union, target) && CanRefine(union, target) ? target : union;
    }

    private static bool CanRefine(NamedTypeSymbol union, NamedTypeSymbol target)
    {
        if (ConstructorInference.IsOpen(union))
            return true;

        var current = union.TypeArguments;
        var replacement = target.TypeArguments;
        if (current.Length != replacement.Length)
            return false;

        var addsConcrete = false;
        for (var i = 0; i < current.Length; i++)
        {
            if (SymbolEqualityComparer.Default.Equals(current[i], replacement[i]))
                continue;
            if (current[i] is not TypeParameterSymbol)
                return false;
            if (replacement[i] is not TypeParameterSymbol)
                addsConcrete = true;
        }
        return addsConcrete;
    }
}
