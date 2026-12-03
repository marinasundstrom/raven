using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// Preserve the compiler's canonical field order and bound initializer expressions.
// Constructor drivers share the class-before-base ordering policy below.
internal static class FieldInitializationPlan
{
    internal static bool RunsBeforeBaseConstructor(MethodSymbol method) =>
        !method.IsStatic && method.MethodKind == MethodKind.Constructor &&
        method.ContainingType is { IsReferenceType: true };

    internal static IEnumerable<BoundAssignmentStatement> Create(MethodSymbol method, TypeSymbol unitType)
    {
        if (method is SourceMethodSymbol { DelegatesToSameTypeConstructor: true } source &&
            source.ConstructorInitializer!.Constructor.OriginalDefinition?.UnderlyingSymbol is not SynthesizedDefaultValueTypeConstructorSymbol)
            yield break;

        var owner = method.ContainingType!;
        foreach (var field in owner.GetMembers().OfType<SourceFieldSymbol>())
        {
            if (field.IsStatic != method.IsStatic || field.Initializer is not { } initializer) continue;
            if (initializer is BoundParameterAccess parameter &&
                method.Parameters.All(p => !SymbolEqualityComparer.Default.Equals(p, parameter.Parameter))) continue;
            yield return new BoundAssignmentStatement(new BoundFieldAssignmentExpression(
                method.IsStatic ? null : new BoundSelfExpression(owner), field,
                initializer, unitType));
        }
    }
}
