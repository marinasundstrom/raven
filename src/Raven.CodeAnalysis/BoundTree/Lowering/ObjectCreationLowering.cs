using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ObjectCreationLoweringServices
{
    LocalSymbol Temporary(string name, TypeSymbol type, bool mutable);
    BoundExpression ConvertValue(BoundExpression value, TypeSymbol type);
    TypeSymbol UnitType { get; }
}

internal readonly struct ObjectCreationLowering(
    BoundTreeRewriter visitor, ObjectCreationLoweringServices services, BinaryOperatorServices operators)
{
    internal BoundExpression Lower(BoundObjectCreationExpression node)
    {
        var statements = Prepare(node, null, out var instance);
        if (statements is null)
            return instance;

        if (node.Initializer is { } initializer)
        {
            var local = Store("init", instance, true, statements);
            AppendEntries(local, initializer, statements);
            statements.Add(new BoundExpressionStatement(local));
        }
        else
        {
            statements.Add(new BoundExpressionStatement(instance));
        }
        return new BoundBlockExpression(statements, services.UnitType);
    }

    internal bool TryAppendLocal(BoundLocalDeclarationStatement declaration, List<BoundStatement> statements)
    {
        if (declaration.IsUsing)
            return false;

        var items = declaration.Declarators.ToImmutableArray();
        if (items.Length != 1 || items[0].Initializer is not BoundObjectCreationExpression { Initializer: { } initializer } node ||
            !SymbolEqualityComparer.Default.Equals(items[0].Local.Type, node.Type))
            return false;

        Prepare(node, statements, out var instance);
        var local = items[0].Local;
        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, instance)]));
        AppendEntries(new BoundLocalAccess(local), initializer, statements);
        return true;
    }

    private List<BoundStatement>? Prepare(BoundObjectCreationExpression node, List<BoundStatement>? statements,
        out BoundObjectCreationExpression instance)
    {
        var constructor = (MethodSymbol)visitor.VisitSymbol(node.Constructor)!;
        var receiver = visitor.VisitExpression(node.Receiver);
        // VisitList is lazy. Own the rewritten arguments before inspecting or replacing them.
        var arguments = visitor.VisitList(node.Arguments).ToArray();
        if (receiver is BoundBlockExpression || arguments.Any(static a => a is BoundBlockExpression))
        {
            statements ??= new List<BoundStatement>(arguments.Length + 3);
            if (receiver is not null)
                receiver = Store("newReceiver", receiver, false, statements);
            for (var i = 0; i < arguments.Length; i++)
                arguments[i] = Store($"newArg{i}", arguments[i], false, statements);
        }

        instance = new BoundObjectCreationExpression(constructor, arguments, receiver);
        return statements ?? (node.Initializer is null ? null : new List<BoundStatement>());
    }

    private BoundLocalAccess Store(string name, BoundExpression value, bool mutable, List<BoundStatement> statements)
    {
        var local = services.Temporary(name, value.Type ?? operators.ErrorTypeSymbol, mutable);
        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, value)]));
        return new BoundLocalAccess(local);
    }

    private void AppendEntries(BoundExpression receiver, BoundObjectInitializer initializer, List<BoundStatement> statements)
    {
        foreach (var entry in initializer.Entries)
        {
            var effect = entry switch
            {
                BoundObjectInitializerAssignmentEntry assignment => Assignment(receiver, assignment),
                BoundObjectInitializerExpressionEntry content => Content(receiver, visitor.VisitExpression(content.Expression)!),
                _ => null
            };
            if (effect is not null)
                statements.Add(new BoundExpressionStatement(effect));
        }
    }

    private BoundExpression Assignment(BoundExpression receiver, BoundObjectInitializerAssignmentEntry entry)
    {
        var value = visitor.VisitExpression(entry.Value)!;
        var kind = entry.OperatorTokenKind;
        switch (entry.Member)
        {
            case PropertySymbol property:
                return new BoundPropertyAssignmentExpression(receiver, property, receiver,
                    AssignedValue(receiver, property, property.Type, kind, value), services.UnitType);
            case FieldSymbol field:
                return new BoundFieldAssignmentExpression(receiver, field,
                    AssignedValue(receiver, field, field.Type, kind, value), services.UnitType);
            case EventSymbol evt:
                var accessor = kind == SyntaxKind.PlusEqualsToken ? evt.AddMethod : evt.RemoveMethod;
                return accessor is null ? value : new BoundInvocationExpression(accessor, [services.ConvertValue(value, evt.Type)], receiver);
            default:
                return value;
        }
    }

    private BoundExpression AssignedValue(BoundExpression receiver, Symbol member, TypeSymbol type, SyntaxKind kind, BoundExpression value)
    {
        var right = services.ConvertValue(value, type);
        if (GetBinaryOperatorFromAssignment(kind) is not { } binaryKind ||
            !BoundBinaryOperator.TryLookup(operators, binaryKind, type, right.Type!, out var op))
            return right;

        var left = new BoundMemberAccessExpression(receiver, member);
        return services.ConvertValue(new BoundBinaryExpression(left, op, right), type);
    }

    private BoundExpression Content(BoundExpression receiver, BoundExpression value)
    {
        var type = receiver.Type ?? operators.ErrorTypeSymbol;
        if (type.TypeKind == TypeKind.Error)
            return value;

        if (type is NamedTypeSymbol named)
        {
            var itemType = value.Type ?? operators.ErrorTypeSymbol;
            foreach (var member in named.GetMembers("Add"))
            {
                if (member is not MethodSymbol { IsStatic: false } method || method.Parameters.Length != 1)
                    continue;
                var target = method.Parameters[0].Type;
                if (operators.ClassifyConversion(itemType, target, true).Exists)
                    return new BoundInvocationExpression(method, [services.ConvertValue(value, target)], receiver);
            }
        }
        return new BoundErrorExpression(operators.ErrorTypeSymbol, reason: BoundExpressionReason.TypeMismatch);
    }

    private static SyntaxKind? GetBinaryOperatorFromAssignment(SyntaxKind assignmentOperatorKind)
    {
        return assignmentOperatorKind switch
        {
            SyntaxKind.PlusEqualsToken => SyntaxKind.PlusToken,
            SyntaxKind.MinusEqualsToken => SyntaxKind.MinusToken,
            SyntaxKind.StarEqualsToken => SyntaxKind.StarToken,
            SyntaxKind.SlashEqualsToken => SyntaxKind.SlashToken,
            SyntaxKind.PercentEqualsToken => SyntaxKind.PercentToken,
            SyntaxKind.LessThanLessThanEqualsToken => SyntaxKind.LessThanLessThanToken,
            SyntaxKind.GreaterThanGreaterThanEqualsToken => SyntaxKind.GreaterThanGreaterThanToken,
            SyntaxKind.GreaterThanGreaterThanGreaterThanEqualsToken => SyntaxKind.GreaterThanGreaterThanGreaterThanToken,
            SyntaxKind.AmpersandEqualsToken => SyntaxKind.AmpersandToken,
            SyntaxKind.BarEqualsToken => SyntaxKind.BarToken,
            SyntaxKind.CaretEqualsToken => SyntaxKind.CaretToken,
            SyntaxKind.QuestionQuestionEqualsToken => SyntaxKind.QuestionQuestionToken,
            _ => null
        };
    }
}
