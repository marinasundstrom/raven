using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly record struct LinearBodyInitialization(
    BoundBlockStatement? BeforeBase,
    BoundBlockStatement? AfterBase)
{
    // A synthesized value constructor has no syntax reference. Its declaration
    // anchors field initialization, not an executable block.
    internal static bool IsDeclarationConstructor(MethodSymbol source, SyntaxNode syntax) =>
        source.MethodKind == MethodKind.Constructor &&
            (syntax is ClassDeclarationSyntax or StructDeclarationSyntax ||
                syntax is RecordDeclarationSyntax &&
                    (!source.DeclaringSyntaxReferences.IsEmpty || source is SynthesizedDefaultValueTypeConstructorSymbol));

    internal static LinearBodyInitialization Create(MethodSymbol source, SyntaxNode syntax, TypeSymbol unitType,
        bool requiresBaseBeforeFieldStores)
    {
        var initializers = FieldInitializationPlan.Create(source, unitType);
        if (syntax is StructDeclarationSyntax || syntax is RecordDeclarationSyntax && source.Parameters.IsEmpty)
            initializers = ZeroFields(source, unitType).Concat(initializers);

        var beforeBase = FieldInitializationPlan.RunsBeforeBaseConstructor(source);
        if (beforeBase && requiresBaseBeforeFieldStores)
        {
            var deferred = DeferredFieldStores.Create(source, initializers);
            return new(deferred.Evaluation, deferred.Stores);
        }

        var block = new BoundBlockStatement(initializers);
        return beforeBase ? new(block, null) : new(null, block);
    }

    // Both synthesized value constructors and self() initialize instance storage.
    internal static IEnumerable<BoundAssignmentStatement> ZeroFields(MethodSymbol source, TypeSymbol unitType)
    {
        var owner = source.ContainingType!;
        foreach (var member in owner.GetMembers())
            if (member is FieldSymbol { IsStatic: false } instanceField)
                yield return new BoundAssignmentStatement(new BoundFieldAssignmentExpression(
                    new BoundSelfExpression(owner), instanceField, new BoundDefaultValueExpression(instanceField.Type), unitType));
    }
}
