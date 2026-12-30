using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class IdentifierContext
{
    internal static bool UsedBeforeDeclaration(IdentifierNameSyntax usage, string name)
    {
        for (var node = usage.Parent; node is not null; node = node.Parent)
        {
            if (node is FunctionStatementSyntax function && HasParameter(function.ParameterList, name))
                return false;

            // An earlier binding in the same declaration also owns the name.
            if (node is VariableDeclaratorSyntax current && current.Parent is VariableDeclarationSyntax group)
            {
                foreach (var candidate in group.Declarators)
                {
                    if (Declares(candidate, name) && candidate.Span != current.Span)
                        return candidate.Span.Start > current.Span.Start && !LambdaParameter(usage, name);
                }
            }

            if (node is not StatementSyntax statement)
                continue;

            var statements = statement.Parent switch
            {
                BlockStatementSyntax body => body.Statements,
                BlockSyntax block => block.Statements,
                _ => default
            };
            foreach (var sibling in statements)
            {
                var declaration = sibling switch
                {
                    LocalDeclarationStatementSyntax local => local.Declaration,
                    UseDeclarationStatementSyntax resource => resource.Declaration,
                    _ => null
                };
                if (declaration is null || sibling.Span == statement.Span)
                    continue;

                foreach (var candidate in declaration.Declarators)
                {
                    if (Declares(candidate, name))
                        return sibling.Span.Start > statement.Span.Start && !LambdaParameter(usage, name);
                }
            }
        }

        return false;
    }

    private static bool Declares(VariableDeclaratorSyntax declarator, string name)
    {
        var identifier = declarator.Identifier;
        return !identifier.IsMissing && identifier.ValueText == name && identifier.Text != "_";
    }

    private static bool HasParameter(ParameterListSyntax list, string name)
    {
        foreach (var parameter in list.Parameters)
        {
            if (parameter.Identifier.ValueText == name)
                return true;
        }
        return false;
    }

    private static bool LambdaParameter(IdentifierNameSyntax usage, string name)
    {
        for (var node = usage.Parent; node is not null; node = node.Parent)
        {
            if (node is SimpleFunctionExpressionSyntax simple && simple.Parameter.Identifier.ValueText == name ||
                node is ParenthesizedFunctionExpressionSyntax lambda && HasParameter(lambda.ParameterList, name))
                return true;
        }
        return false;
    }

    internal static BoundFieldAccess? BackingField(Symbol? owner, DiagnosticBag diagnostics, IdentifierNameSyntax usage)
    {
        if (owner is MethodSymbol
            {
                MethodKind: MethodKind.PropertyGet or MethodKind.PropertySet or MethodKind.InitOnly,
                ContainingSymbol: PropertySymbol property
            })
        {
            if (property is SourcePropertySymbol { IsDeclaredInExtension: false, BackingField: { } storage })
                return new BoundFieldAccess(storage);
            if (property is SourcePropertySymbol || property.IsExtensionProperty)
            {
                diagnostics.ReportFieldKeywordRequiresPropertyBackingStorage(property.Name, usage.Identifier.GetLocation());
                return null;
            }
        }

        diagnostics.ReportFieldKeywordOnlyValidInPropertyAccessor(usage.Identifier.GetLocation());
        return null;
    }
}
