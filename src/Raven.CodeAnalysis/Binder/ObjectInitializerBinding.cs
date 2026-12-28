using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ObjectInitializerServices : CompoundOperatorServices, RefinementServices
{
    BoundNodeFactory Factory { get; }
    ImmutableArray<Symbol> Members(NamedTypeSymbol type, string name);
    void Reference(IdentifierNameSyntax name, Symbol member);
    bool Accessible(Symbol member, Location location, string kind);
    bool CanAccess(MethodSymbol accessor);
    BoundExpression Right(ExpressionSyntax expression, TypeSymbol? target);
    BoundExpression Guard(BoundExpression store, SyntaxNode syntax);
}

internal static class ObjectInitializerBinding
{
    internal static BoundObjectInitializer Bind(ObjectInitializerServices host, DiagnosticBag diagnostics,
        NamedTypeSymbol type, ObjectInitializerExpressionSyntax syntax)
    {
        var entries = ImmutableArray.CreateBuilder<BoundObjectInitializerEntry>(syntax.Entries.Count);
        PropertySymbol? content = null;
        var seen = false;
        foreach (var entry in syntax.Entries)
        {
            if (entry is ObjectInitializerAssignmentEntrySyntax assignment)
            {
                if (Assignment(host, diagnostics, type, assignment) is { } bound)
                    entries.Add(bound);
                continue;
            }

            if (entry is not ObjectInitializerExpressionEntrySyntax item)
                continue;
            if (!seen && type.TypeKind != TypeKind.Error)
                content = Content(host, type);
            var duplicate = seen;
            seen = true;
            if (content is null)
            {
                entries.Add(new BoundObjectInitializerExpressionEntry(host.Right(item.Expression, null)));
                continue;
            }
            if (duplicate)
            {
                host.Right(item.Expression, content.Type);
                diagnostics.ReportMultipleContentEntriesNotAllowed(
                    type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), item.Expression.GetLocation());
                continue;
            }

            if (!Writable(host, diagnostics, content, item.GetLocation()))
            {
                host.Right(item.Expression, content.Type);
                continue;
            }
            var value = host.Prepare(host.Right(item.Expression, content.Type), content.Type, item.Expression);
            if (value is not BoundErrorExpression)
                entries.Add(new BoundObjectInitializerAssignmentEntry(content, value));
        }
        return new BoundObjectInitializer(entries.DrainToImmutable());
    }

    private static PropertySymbol? Content(ObjectInitializerServices host, NamedTypeSymbol type)
    {
        foreach (var member in host.Members(type, "Content"))
        {
            if (member is PropertySymbol { IsStatic: false, IsMutable: true } property)
                return property.Type.TypeKind == TypeKind.Error ? null : property;
        }
        return null;
    }

    private static bool Writable(ObjectInitializerServices host, DiagnosticBag diagnostics, PropertySymbol property, Location location)
    {
        if (!host.Accessible(property, location, "property"))
            return false;
        if (property.SetMethod is { } setter && host.CanAccess(setter))
            return true;
        diagnostics.ReportPropertyOrIndexerCannotBeAssignedIsReadOnly(property.Name, location);
        return false;
    }

    internal static Symbol? Select(ImmutableArray<Symbol> members)
    {
        // Preserve property, field, event priority without rescanning the group.
        FieldSymbol? field = null;
        EventSymbol? handler = null;
        foreach (var member in members)
        {
            if (member.IsStatic)
                continue;
            switch (member)
            {
                case PropertySymbol property:
                    return property;
                case FieldSymbol storage:
                    field ??= storage;
                    break;
                case EventSymbol subscription:
                    handler ??= subscription;
                    break;
            }
        }
        return (Symbol?)field ?? handler;
    }

    private static BoundObjectInitializerAssignmentEntry? Assignment(ObjectInitializerServices host, DiagnosticBag diagnostics,
        NamedTypeSymbol owner, ObjectInitializerAssignmentEntrySyntax syntax)
    {
        var name = syntax.Name;
        var expression = syntax.Expression;
        if (owner.TypeKind == TypeKind.Error)
        {
            host.Right(expression, null);
            return null;
        }

        var label = name.Identifier.ValueText;
        var member = Select(host.Members(owner, label));
        if (member is null)
        {
            diagnostics.ReportMemberDoesNotContainDefinition(owner.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat),
                label, name.GetLocation());
            host.Right(expression, null);
            return null;
        }

        // Initializer labels participate in semantic queries despite the implicit receiver.
        host.Reference(name, member);
        var token = syntax.EqualsToken;
        switch (member)
        {
            case PropertySymbol property:
                if (!Writable(host, diagnostics, property, name.GetLocation()))
                    return null;
                if (token.Kind != SyntaxKind.EqualsToken)
                {
                    if (property.GetMethod is not { } getter)
                    {
                        diagnostics.ReportPropertyCannotBeReadWithoutGetter(property.Name, name.GetLocation());
                        return null;
                    }
                    if (!host.Accessible(getter, name.GetLocation(), "getter"))
                        return null;
                }
                return Store(host, diagnostics, owner, property, property.Type, token, expression);
            case FieldSymbol field:
                if (!host.Accessible(field, name.GetLocation(), "field"))
                    return null;
                if (field.IsConst || field.IsReadOnly)
                {
                    diagnostics.ReportReadOnlyFieldCannotBeAssignedTo(name.GetLocation());
                    return null;
                }
                return Store(host, diagnostics, owner, field, field.Type, token, expression);
            case EventSymbol subscription:
                if (!host.Accessible(subscription, name.GetLocation(), "event"))
                    return null;
                if (token.Kind is not (SyntaxKind.PlusEqualsToken or SyntaxKind.MinusEqualsToken))
                {
                    diagnostics.ReportEventCanOnlyBeUsedWithPlusOrMinus(subscription.Name, name.GetLocation());
                    host.Right(expression, null);
                    return null;
                }
                var right = host.Right(expression, subscription.Type);
                if (right is BoundErrorExpression)
                    return null;
                var converted = host.ConvertResult(right, subscription.Type, expression);
                return converted is BoundErrorExpression ? null : new BoundObjectInitializerAssignmentEntry(subscription, token.Kind, converted);
            default:
                return null;
        }
    }

    private static BoundObjectInitializerAssignmentEntry? Store(ObjectInitializerServices host, DiagnosticBag diagnostics,
        NamedTypeSymbol owner, Symbol member, TypeSymbol type, SyntaxToken token, ExpressionSyntax syntax)
    {
        var binary = CompoundOperatorBinding.BinaryKind(token.Kind);
        var right = host.Right(syntax, binary is { } kind && CompoundOperatorBinding.IsShift(kind) ? null : type);
        if (right is BoundErrorExpression)
            return null;
        if (token.Kind == SyntaxKind.EqualsToken)
        {
            var value = host.Prepare(right, type, syntax);
            if (member is PropertySymbol && value is not BoundErrorExpression)
                host.CheckImportedRange(member, type, value, syntax);
            return value is BoundErrorExpression ? null : new BoundObjectInitializerAssignmentEntry(member, value);
        }
        if (binary is null)
        {
            diagnostics.ReportOperatorCannotBeAppliedToOperandsOfTypes(token.Text,
                type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat),
                (right.Type ?? host.ErrorType).ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
            return null;
        }

        // Lowering replaces only the marker for the newly allocated instance.
        var receiver = new BoundTypeExpression(owner);
        var left = new BoundMemberAccessExpression(receiver, member);
        var result = CompoundOperatorBinding.Bind(host, diagnostics, left, right, type, binary.Value, syntax);
        if (result is BoundErrorExpression)
            return null;
        if (member is PropertySymbol)
            host.CheckImportedRange(member, type, result, syntax.Parent);
        BoundExpression store = member is FieldSymbol field
            ? host.Factory.CreateFieldAssignmentExpression(receiver, field, result)
            : host.Factory.CreatePropertyAssignmentExpression(receiver, (PropertySymbol)member, result);
        if (binary == SyntaxKind.QuestionQuestionToken)
            store = host.Guard(store, syntax);
        return new BoundObjectInitializerAssignmentEntry(member, token.Kind, right, new InitializerOperation(receiver, right, store));
    }
}
