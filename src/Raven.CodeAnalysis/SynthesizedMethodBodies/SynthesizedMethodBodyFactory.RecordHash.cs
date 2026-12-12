using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface RecordHashServices : OperatorTypeProvider
{
    NamedTypeSymbol? RecordHashCodeType { get; }
}

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundBlockStatement CreateRecordGetHashCodeBody(
        RecordHashServices services, MethodSymbol method, SourceNamedTypeSymbol recordType)
    {
        var hashCodeType = services.RecordHashCodeType
            ?? throw new InvalidOperationException("Failed to resolve System.HashCode.");
        var add = hashCodeType.GetMembers("Add").OfType<MethodSymbol>().First(static candidate =>
            !candidate.IsStatic && candidate.TypeParameters.Length == 1 &&
            candidate.Parameters is [{ RefKind: RefKind.None, Type: var input }] &&
            SymbolEqualityComparer.Default.Equals(input.GetNonNullableType(), candidate.TypeParameters[0]));
        var finish = hashCodeType.GetMembers("ToHashCode").OfType<MethodSymbol>().First(static candidate =>
            !candidate.IsStatic && !candidate.IsGenericMethod && candidate.Parameters.IsEmpty &&
            candidate.ReturnType.SpecialType == SpecialType.System_Int32);

        var owner = method.ContainingType ?? throw new InvalidOperationException("Record hashing requires a containing type.");
        var statements = ImmutableArray.CreateBuilder<BoundStatement>();
        var hash = CreateSynthesizedLocal(method, hashCodeType, "hash");
        statements.Add(new BoundLocalDeclarationStatement([
            new BoundVariableDeclarator(hash, new BoundDefaultValueExpression(hashCodeType))
        ]));

        if (GetRecordBaseMethod(method, recordType, "GetHashCode", 0) is { } baseHash)
        {
            var value = new BoundInvocationExpression(baseHash, [], new BoundBaseExpression(owner.BaseType!));
            statements.Add(CreateHashAddition(hash, add, services.GetSpecialType(SpecialType.System_Int32), value));
        }
        else if (!recordType.IsValueType)
        {
            var contract = CreateRecordEqualityContractAccess(owner, new BoundSelfExpression(owner));
            statements.Add(CreateHashAddition(hash, add, services.GetSpecialType(SpecialType.System_Type), contract));
        }

        foreach (var field in GetRecordStorageFields(owner, recordType))
        {
            var value = new BoundFieldAccess(new BoundSelfExpression(owner), field);
            statements.Add(CreateHashAddition(hash, add, field.Type, value));
        }

        statements.Add(new BoundReturnStatement(new BoundInvocationExpression(
            finish, [], new BoundLocalAccess(hash), requiresReceiverAddress: true)));
        return new BoundBlockStatement(statements.DrainToImmutable());
    }

    private static BoundExpressionStatement CreateHashAddition(
        SourceLocalSymbol hash, MethodSymbol add, TypeSymbol type, BoundExpression value)
        => CreateExpressionStatement(new BoundInvocationExpression(
            add.Construct(type), [value], new BoundLocalAccess(hash), requiresReceiverAddress: true));

    private static BoundExpression CreateRecordEqualityContractAccess(NamedTypeSymbol type, BoundExpression receiver)
        => CreatePropertyGetterAccess(receiver, type.GetMembers("EqualityContract").OfType<PropertySymbol>().Single());

    private static SourceLocalSymbol CreateSynthesizedLocal(MethodSymbol method, TypeSymbol type, string name)
        => new(name, type, isMutable: true, method, method.ContainingType, method.ContainingNamespace,
            method.Locations.ToArray(), method.DeclaringSyntaxReferences.ToArray(), isImplicitlyDeclared: true);

    private static BoundExpressionStatement CreateExpressionStatement(BoundExpression expression)
        => new(expression);
}
