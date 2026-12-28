using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct WithUpdate(BoundWithAssignment BoundNode, WithAssignmentSyntax Syntax);

internal static class WithAssignmentBinding
{
    internal static ImmutableArray<WithUpdate> Bind(ObjectInitializerServices host, DiagnosticBag diagnostics,
        TypeSymbol receiver, SyntaxList<WithEntrySyntax> entries)
    {
        if (entries.Count == 0)
            return [];

        var updates = ImmutableArray.CreateBuilder<WithUpdate>(entries.Count);
        var seen = entries.Count > 1 ? new HashSet<string>(StringComparer.Ordinal) : null;
        foreach (var entry in entries)
        {
            if (entry is WithExpressionEntrySyntax expression)
            {
                diagnostics.ReportTypeDoesNotSupportWithExpression(
                    receiver.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), expression.Expression.GetLocation());
                host.Right(expression.Expression, null);
                continue;
            }

            if (entry is not WithAssignmentSyntax assignment)
                continue;
            var name = assignment.Name.Identifier.ValueText;
            if (string.IsNullOrEmpty(name))
            {
                host.Right(assignment.Expression, null);
                continue;
            }
            if (seen is not null && !seen.Add(name))
            {
                diagnostics.ReportWithExpressionMemberAssignedMultipleTimes(name, assignment.Name.GetLocation());
                host.Right(assignment.Expression, null);
                continue;
            }

            if (receiver is not NamedTypeSymbol owner)
            {
                host.Right(assignment.Expression, null);
                continue;
            }

            var member = ObjectInitializerBinding.Select(host.Members(owner, name));
            var location = assignment.Name.GetLocation();
            TypeSymbol target;
            switch (member)
            {
                case PropertySymbol property:
                    if (!host.Accessible(property, location, "property"))
                        continue;
                    target = property.Type;
                    break;
                case FieldSymbol field:
                    if (!host.Accessible(field, location, "field"))
                        continue;
                    target = field.Type;
                    break;
                default:
                    diagnostics.ReportMemberDoesNotContainDefinition(
                        receiver.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), name, location);
                    host.Right(assignment.Expression, null);
                    continue;
            }
            var value = host.Prepare(host.Right(assignment.Expression, target), target, assignment.Expression);
            if (member is PropertySymbol or FieldSymbol && value is not BoundErrorExpression)
                host.CheckImportedRange(member, target, value, assignment.Expression);
            if (value is not BoundErrorExpression)
                updates.Add(new WithUpdate(new BoundWithAssignment(member, value), assignment));
        }
        return updates.DrainToImmutable();
    }

    // Only copy strategies write to members. Convention methods receive replacement arguments.
    internal static void CheckCopy(ObjectInitializerServices host, DiagnosticBag diagnostics, ImmutableArray<WithUpdate> updates)
    {
        foreach (var update in updates)
        {
            switch (update.BoundNode.Member)
            {
                case PropertySymbol property when property.SetMethod is not { } setter || !host.CanAccess(setter):
                    diagnostics.ReportPropertyOrIndexerCannotBeAssignedIsReadOnly(property.Name, update.Syntax.Name.GetLocation());
                    break;
                case FieldSymbol { IsReadOnly: true } or FieldSymbol { IsConst: true }:
                    diagnostics.ReportReadOnlyFieldCannotBeAssignedTo(update.Syntax.Name.GetLocation());
                    break;
            }
        }
    }
}
