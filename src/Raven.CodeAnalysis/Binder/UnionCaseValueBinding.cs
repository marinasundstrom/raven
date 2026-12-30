using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class UnionCaseValueBinding
{
    internal static BoundExpression? Lookup(ImplicitMemberServices host, TypeSymbol? target, string name, Location location)
    {
        if (target is null || host.CarrierTarget(target.UnwrapLiteralType() ?? target) is not NamedTypeSymbol carrier ||
            !carrier.TryFindUnionCaseType(name, out var type))
            return null;

        var accessible = host.AccessibleType(type, location);
        return accessible.TypeKind == TypeKind.Error
            ? new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Inaccessible)
            : FromType(accessible, carrier);
    }

    internal static BoundExpression? FromType(TypeSymbol type, NamedTypeSymbol? carrier)
    {
        var variant = type.TryGetUnionCase();
        var containing = type is NamedTypeSymbol named ? named.ContainingType?.TryGetUnion() : null;
        if (variant is null && containing is null &&
            !type.DeclaringSyntaxReferences.Any(static r => r.GetSyntax() is CaseDeclarationSyntax))
            return null;

        if (type is not NamedTypeSymbol caseType)
            return new BoundTypeExpression(type);

        var union = carrier ?? variant?.Union ?? containing;
        var empty = caseType.InstanceConstructors.FirstOrDefault(static ctor => ctor.Parameters.IsEmpty);
        if (union is not null)
            return new BoundUnionCaseExpression(union, caseType, empty, []);
        if (empty is not null)
            return new BoundObjectCreationExpression(empty, ImmutableArray<BoundExpression>.Empty);
        return new BoundTypeExpression(type);
    }

    internal static BoundExpression Project(ImplicitMemberServices host, BoundExpression expression, SyntaxNode syntax)
    {
        if (expression is not BoundUnionCaseExpression value || host.Expected(syntax) is not { } expected)
            return expression;

        var type = host.CarrierTarget(expected);
        var target = type.TryGetUnion() ?? type.TryGetUnionCase()?.Union;
        var source = value.UnionType;
        var comparer = SymbolEqualityComparer.Default;
        if (target is null || !comparer.Equals(source.OriginalDefinition, target.OriginalDefinition) ||
            comparer.Equals(source, target) || (!ConstructorInference.IsOpen(source) && ConstructorInference.IsOpen(target)))
            return expression;

        var projected = ConstructorInference.ProjectCase(value.CaseType, target);
        var constructor = value.CaseConstructor;
        if (constructor is not null && !comparer.Equals(projected, value.CaseType))
        {
            var count = constructor.Parameters.Length;
            constructor = projected.InstanceConstructors.FirstOrDefault(candidate => candidate.Parameters.Length == count);
        }
        return new BoundUnionCaseExpression(target, projected, constructor, value.Arguments);
    }

    // Only a value needs a complete constructor. A call still has its own arguments to bind.
    internal static BoundExpression Complete(ImplicitMemberServices host, BoundUnionCaseExpression value, ExpressionSyntax syntax)
    {
        // A qualified case in a pattern tests the active variant without constructing it.
        if (syntax is MemberAccessExpressionSyntax or QualifiedNameSyntax && syntax.Parent is ConstantPatternSyntax)
            return value;
        if (syntax.Parent is InvocationExpressionSyntax invocation && ReferenceEquals(invocation.Expression, syntax))
            return value;

        var type = value.CaseType;
        var location = syntax.GetLocation();
        foreach (var constructor in type.InstanceConstructors)
        {
            var parameters = constructor.Parameters;
            if (parameters.Length != 1)
                continue;
            var payload = parameters[0].Type;
            if (payload.SpecialType != SpecialType.System_Unit &&
                !SymbolEqualityComparer.Default.Equals(payload, host.Scope.Compilation.GetSpecialType(SpecialType.System_Unit)))
                continue;

            if (!host.CheckMember(constructor, location))
                return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Inaccessible);
            host.UseMember(constructor, location);
            return new BoundUnionCaseExpression(value.UnionType, type, constructor, [new BoundUnitExpression(payload)]);
        }

        host.Scope.Diagnostics.ReportNoOverloadForMethod("constructor for type", type.Name, 0, location);
        return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.OverloadResolutionFailed);
    }
}
