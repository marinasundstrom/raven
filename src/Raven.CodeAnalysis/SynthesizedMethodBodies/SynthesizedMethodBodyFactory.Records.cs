using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static partial class SynthesizedMethodBodyFactory
{
    private static BoundBlockStatement CreateRecordToStringBody(
        Compilation compilation,
        MethodSymbol method,
        SourceNamedTypeSymbol recordType)
    {
        var builderType = compilation.GetTypeByMetadataName("System.Text.StringBuilder")
            ?? throw new MissingSynthesizedRuntimeMemberException("System.Text.StringBuilder", 0);
        var builder = CreateSynthesizedLocal(method, builderType, "builder");
        var builderAccess = new BoundLocalAccess(builder);
        var constructor = builderType.Constructors.Single(candidate => !candidate.IsStatic && candidate.Parameters.IsEmpty);
        var printMembers = method.ContainingType!.GetMembers("PrintMembers").OfType<MethodSymbol>()
            .Single(candidate => !candidate.IsStatic && candidate.Parameters.Length == 1 &&
                SymbolEqualityComparer.Default.Equals(candidate.Parameters[0].Type, builderType));
        var toString = builderType.GetMembers(nameof(object.ToString)).OfType<MethodSymbol>()
            .Single(candidate => !candidate.IsStatic && candidate.Parameters.IsEmpty);
        return new BoundBlockStatement([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(builder, new BoundObjectCreationExpression(constructor, []))]),
            CreateRecordBuilderAppend(compilation, builderAccess, CreateStringLiteral(compilation, recordType.Name + " { ")),
            new BoundIfStatement(new BoundInvocationExpression(printMembers, [builderAccess], new BoundSelfExpression(method.ContainingType)),
                CreateRecordBuilderAppend(compilation, builderAccess, CreateStringLiteral(compilation, " "))),
            CreateRecordBuilderAppend(compilation, builderAccess, CreateStringLiteral(compilation, "}")),
            new BoundReturnStatement(new BoundInvocationExpression(toString, [], builderAccess))
        ]);
    }

    private static BoundStatement CreateRecordBuilderAppend(Compilation compilation, BoundExpression builder, BoundExpression value)
    {
        var objectType = compilation.GetSpecialType(SpecialType.System_Object);
        var append = builder.Type!.GetMembers("Append").OfType<MethodSymbol>()
            .Single(candidate => !candidate.IsStatic && candidate.Parameters.Length == 1 &&
                candidate.Parameters[0].Type.GetNonNullableType().SpecialType == SpecialType.System_Object);
        return CreateExpressionStatement(new BoundInvocationExpression(append,
            [CreateConversion(compilation, value, objectType)], builder));
    }

    private static BoundBlockStatement CreateRecordPrintMembersBody(
        Compilation compilation, MethodSymbol method, SourceNamedTypeSymbol recordType)
    {
        var statements = new List<BoundStatement>();
        var builder = new BoundParameterAccess(method.Parameters[0]);
        var hasMembers = CreateSynthesizedLocal(method, compilation.GetSpecialType(SpecialType.System_Boolean), "hasMembers");
        var hasMembersAccess = new BoundLocalAccess(hasMembers);
        var basePrint = recordType.IsValueType ? null : method.ContainingType!.BaseType?.GetMembers("PrintMembers")
            .OfType<MethodSymbol>().FirstOrDefault(candidate => !candidate.IsStatic && candidate.Parameters.Length == 1 &&
                SymbolEqualityComparer.Default.Equals(candidate.Parameters[0].Type, method.Parameters[0].Type));
        if (basePrint is null &&
            compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.RuntimeHelpers")?.GetMembers("EnsureSufficientExecutionStack")
                .OfType<MethodSymbol>().FirstOrDefault(candidate => candidate.IsStatic && candidate.Parameters.IsEmpty) is { } ensureStack)
        {
            statements.Add(CreateExpressionStatement(new BoundInvocationExpression(ensureStack, [])));
        }
        BoundExpression initial = basePrint is null ? CreateBoolLiteral(compilation, false)
            : new BoundInvocationExpression(basePrint, [builder], new BoundBaseExpression(method.ContainingType!.BaseType!));
        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(hasMembers, initial)]));
        foreach (var member in recordType.GetDeclaredMembersWithoutEnsuring())
        {
            if (member.IsStatic || member.DeclaredAccessibility != Accessibility.Public)
                continue;
            BoundExpression value;
            switch (member)
            {
                case PropertySymbol property when property.GetMethod?.DeclaredAccessibility == Accessibility.Public && property.Parameters.IsEmpty:
                    var resolved = method.ContainingType!.GetMembers(property.Name).OfType<PropertySymbol>().First();
                    value = CreatePropertyGetterAccess(new BoundSelfExpression(method.ContainingType!), resolved);
                    break;
                case FieldSymbol { IsConst: false } field:
                    var resolvedField = method.ContainingType!.GetMembers(field.Name).OfType<FieldSymbol>().First();
                    value = new BoundFieldAccess(new BoundSelfExpression(method.ContainingType!), resolvedField);
                    break;
                default:
                    continue;
            }
            statements.Add(new BoundIfStatement(hasMembersAccess,
                CreateRecordBuilderAppend(compilation, builder, CreateStringLiteral(compilation, ", "))));
            statements.Add(CreateRecordBuilderAppend(compilation, builder, CreateStringLiteral(compilation, member.Name + " = ")));
            statements.Add(CreateRecordBuilderAppend(compilation, builder, value));
            statements.Add(new BoundAssignmentStatement(new BoundLocalAssignmentExpression(hasMembers, hasMembersAccess, CreateBoolLiteral(compilation, true), compilation.GetSpecialType(SpecialType.System_Unit))));
        }
        statements.Add(new BoundReturnStatement(hasMembersAccess));
        return new BoundBlockStatement(statements);
    }
}
