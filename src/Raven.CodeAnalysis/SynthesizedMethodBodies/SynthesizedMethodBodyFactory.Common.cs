using System.Collections.Generic;

namespace Raven.CodeAnalysis;

internal static partial class SynthesizedMethodBodyFactory
{
    private static void AppendFormattedMemberList(
        Compilation compilation,
        List<BoundExpression> parts,
        IReadOnlyList<(string? Name, BoundExpression Value)> members,
        string nameValueSeparator = " = ")
    {
        for (var index = 0; index < members.Count; index++)
        {
            if (index > 0)
                parts.Add(CreateStringLiteral(compilation, ", "));

            var (name, value) = members[index];
            if (!string.IsNullOrEmpty(name))
            {
                parts.Add(CreateStringLiteral(compilation, name!));
                parts.Add(CreateStringLiteral(compilation, nameValueSeparator));
            }

            parts.Add(value);
        }
    }

    private static BoundAssignmentStatement CreateAssignmentStatement(
        Compilation compilation,
        LocalSymbol local,
        BoundExpression right,
        TypeSymbol unitType)
    {
        return new BoundAssignmentStatement(
            new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), right, unitType));
    }

    private static BoundAssignmentStatement CreateAppendAssignment(
        Compilation compilation,
        LocalSymbol local,
        BoundExpression value,
        TypeSymbol unitType)
        => CreateAssignmentStatement(
            compilation,
            local,
            CreateStringConcat(compilation, new BoundLocalAccess(local), value),
            unitType);

    private static BoundLiteralExpression CreateIntLiteral(Compilation compilation, int value)
        => new(BoundLiteralExpressionKind.NumericLiteral, value, compilation.GetSpecialType(SpecialType.System_Int32)!);
}
