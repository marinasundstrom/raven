using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class NamedParameterBinding
{
    internal static ImmutableArray<BoundStatement> Bind(ParameterPatternServices services, DiagnosticBag diagnostics, MethodSymbol method)
    {
        var parameters = method.Parameters;
        ImmutableArray<BoundStatement>.Builder? statements = null;
        HashSet<string>? names = null;
        foreach (var parameter in parameters)
        {
            if (parameter.RefKind.IsByRef)
                continue;
            var references = parameter.DeclaringSyntaxReferences;
            if (references.IsDefaultOrEmpty || references[0].GetSyntax() is not ParameterSyntax { Pattern: { } pattern })
                continue;

            foreach (var node in pattern.DescendantNodesAndSelf())
            {
                if (node is not SingleVariableDesignationSyntax designation)
                    continue;
                var name = designation.Identifier.ValueText;
                if (name == "_")
                    continue;
                names ??= ExplicitNames(parameters);
                if (!names.Add(name))
                    diagnostics.ReportVariableAlreadyDefined(name, designation.GetLocation());
            }

            var assignment = PatternAssignmentBinding.BindAssignment(services.Assignments, diagnostics, pattern,
                new BoundParameterAccess(parameter), pattern, SyntaxKind.ValKeyword);
            if (assignment is BoundPatternAssignmentExpression bound)
                ParameterPatternCoverage.Validate(services, diagnostics, pattern, parameter.Type, bound.Pattern);
            statements ??= ImmutableArray.CreateBuilder<BoundStatement>();
            statements.Add(new BoundExpressionStatement(assignment));
        }
        return statements?.DrainToImmutable() ?? ImmutableArray<BoundStatement>.Empty;
    }

    private static HashSet<string> ExplicitNames(ImmutableArray<ParameterSymbol> parameters)
    {
        // A designation can also collide with a later parameter.
        var names = new HashSet<string>();
        foreach (var parameter in parameters)
            if (!parameter.HasImplicitName)
                names.Add(parameter.Name);
        return names;
    }
}
