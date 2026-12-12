using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface RecordDisplayServices : BinaryOperatorServices
{
    NamedTypeSymbol RequireRecordStringBuilder();

    MethodSymbol? RecordStackCheck { get; }
}

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundBlockStatement CreateRecordToStringBody(
        RecordDisplayServices services, MethodSymbol method, SourceNamedTypeSymbol recordType)
    {
        var owner = method.ContainingType ?? throw new InvalidOperationException("Record display requires a containing type.");
        var builderType = services.RequireRecordStringBuilder();
        var builder = CreateSynthesizedLocal(method, builderType, "builder");
        var access = new BoundLocalAccess(builder);
        var constructor = builderType.Constructors.Single(static candidate => !candidate.IsStatic && candidate.Parameters.IsEmpty);
        var printMembers = ResolveInstanceMethod(owner, "PrintMembers", [builderType]);
        var toString = ResolveInstanceMethod(builderType, "ToString", []);
        var objectType = services.GetSpecialType(SpecialType.System_Object);
        var append = ResolveInstanceMethod(builderType, "Append", [objectType]);
        return new BoundBlockStatement([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(builder, new BoundObjectCreationExpression(constructor, []))]),
            CreateRecordBuilderAppend(services, objectType, append, access, CreateStringLiteral(services, recordType.Name + " { ")),
            new BoundIfStatement(new BoundInvocationExpression(printMembers, [access], new BoundSelfExpression(owner)),
                CreateRecordBuilderAppend(services, objectType, append, access, CreateStringLiteral(services, " "))),
            CreateRecordBuilderAppend(services, objectType, append, access, CreateStringLiteral(services, "}")),
            new BoundReturnStatement(new BoundInvocationExpression(toString, [], access))
        ]);
    }

    private static BoundStatement CreateRecordBuilderAppend(BinaryOperatorServices services, TypeSymbol objectType,
        MethodSymbol append, BoundExpression builder, BoundExpression value)
        => CreateExpressionStatement(new BoundInvocationExpression(append,
            [CreateConversion(services, value, objectType)], builder));

    internal static BoundBlockStatement CreateRecordPrintMembersBody(
        RecordDisplayServices services, MethodSymbol method, SourceNamedTypeSymbol recordType)
    {
        var owner = method.ContainingType ?? throw new InvalidOperationException("Record display requires a containing type.");
        if (method.Parameters[0].Type is not NamedTypeSymbol builderType)
            throw new InvalidOperationException("Expected a StringBuilder parameter.");
        var statements = ImmutableArray.CreateBuilder<BoundStatement>();
        var builder = new BoundParameterAccess(method.Parameters[0]);
        var hasMembers = CreateSynthesizedLocal(method, services.GetSpecialType(SpecialType.System_Boolean), "hasMembers");
        var access = new BoundLocalAccess(hasMembers);
        var baseType = recordType.IsValueType ? null : owner.BaseType;
        var basePrint = baseType?.GetMembers("PrintMembers").OfType<MethodSymbol>().FirstOrDefault(candidate =>
            !candidate.IsStatic && !candidate.IsGenericMethod && candidate.Parameters is [{ RefKind: RefKind.None }] &&
            SymbolEqualityComparer.Default.Equals(candidate.Parameters[0].Type, builderType));
        BoundExpression initial;
        if (basePrint is not null)
        {
            initial = new BoundInvocationExpression(basePrint, [builder], new BoundBaseExpression(baseType!));
        }
        else
        {
            if (services.RecordStackCheck is { } ensureStack)
                statements.Add(CreateExpressionStatement(new BoundInvocationExpression(ensureStack, [])));
            initial = CreateBoolLiteral(services, false);
        }
        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(hasMembers, initial)]));

        var objectType = services.GetSpecialType(SpecialType.System_Object);
        MethodSymbol? append = null;
        foreach (var member in recordType.GetDeclaredMembersWithoutEnsuring())
        {
            if (member.IsStatic || member.DeclaredAccessibility != Accessibility.Public)
                continue;
            if (GetPrintableRecordValue(owner, recordType, member) is not { } value)
                continue;
            append ??= ResolveInstanceMethod(builderType, "Append", [objectType]);
            statements.Add(new BoundIfStatement(access,
                CreateRecordBuilderAppend(services, objectType, append, builder, CreateStringLiteral(services, ", "))));
            statements.Add(CreateRecordBuilderAppend(services, objectType, append, builder, CreateStringLiteral(services, member.Name + " = ")));
            statements.Add(CreateRecordBuilderAppend(services, objectType, append, builder, value));
            statements.Add(new BoundAssignmentStatement(new BoundLocalAssignmentExpression(hasMembers, access,
                CreateBoolLiteral(services, true), services.GetSpecialType(SpecialType.System_Unit))));
        }

        statements.Add(new BoundReturnStatement(access));
        return new BoundBlockStatement(statements.DrainToImmutable());
    }

    private static BoundExpression? GetPrintableRecordValue(NamedTypeSymbol owner, SourceNamedTypeSymbol recordType,
        Symbol member)
    {
        var project = !ReferenceEquals(owner, recordType);
        return member switch
        {
            PropertySymbol property when property.GetMethod?.DeclaredAccessibility == Accessibility.Public && property.Parameters.IsEmpty =>
                CreatePropertyGetterAccess(new BoundSelfExpression(owner),
                    project ? owner.GetMembers(property.Name).OfType<PropertySymbol>().First() : property),
            FieldSymbol { IsConst: false } storage =>
                new BoundFieldAccess(new BoundSelfExpression(owner), project ? ProjectRecordField(owner, storage) : storage),
            _ => null
        };
    }

    private static BoundLiteralExpression CreateStringLiteral(OperatorTypeProvider services, string value)
        => new(BoundLiteralExpressionKind.StringLiteral, value, services.GetSpecialType(SpecialType.System_String));
}
