using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface TopLevelResultServices
{
    DiagnosticBag Diagnostics { get; }
    TypeSymbol GetSpecialType(SpecialType type);
    TypeSymbol? LookupType(string name);
    NamedTypeSymbol? GetTypeByMetadataName(string name);
    TypeSymbol? BindPayload(ExpressionSyntax expression);
}

internal struct TopLevelResultInference
{
    private TypeSymbol? _ok;
    private TypeSymbol? _error;
    private bool _found;

    internal static TypeSymbol? Infer(TopLevelResultServices services, IReadOnlyList<GlobalStatementSyntax> statements)
    {
        var inference = new TopLevelResultInference();
        using (services.Diagnostics.CreateNonReportingScope())
        {
            for (var i = 0; i < statements.Count; i++)
                inference.Collect(services, statements[i].Statement);
        }

        if (!inference._found)
            return null;

        var ok = inference._ok ?? services.GetSpecialType(SpecialType.System_Unit);
        var error = inference._error ?? services.GetSpecialType(SpecialType.System_Object);
        if (ok.TypeKind == TypeKind.Error || error.TypeKind == TypeKind.Error)
            return null;

        var definition = services.LookupType("Result") as NamedTypeSymbol;
        if (definition is not { Arity: 2 })
            definition = services.GetTypeByMetadataName("System.Result`2");
        if (definition is not { Arity: 2 })
            return null;

        var result = definition.Construct(ok, error);
        return result.TypeKind == TypeKind.Error ? null : result;
    }

    private void Collect(TopLevelResultServices services, SyntaxNode node)
    {
        switch (node)
        {
            case FunctionStatementSyntax or FunctionExpressionSyntax:
                return;
            case ReturnStatementSyntax returned:
                CollectPayload(services, returned.Expression);
                return;
            case ExpressionStatementSyntax statement:
                CollectPayload(services, statement.Expression);
                break;
        }

        foreach (var child in node.ChildNodes())
            Collect(services, child);
    }

    private void CollectPayload(TopLevelResultServices services, ExpressionSyntax? expression)
    {
        var invocation = expression as InvocationExpressionSyntax;
        if ((invocation?.Expression ?? expression) is not MemberBindingExpressionSyntax member)
            return;

        var name = member.Name.Identifier.ValueText;
        if (!ResultFacts.IsCaseName(name))
            return;

        _found = true;
        var payload = invocation is null || invocation.ArgumentList.Arguments.Count == 0
            ? services.GetSpecialType(SpecialType.System_Unit)
            : services.BindPayload(invocation.ArgumentList.Arguments[0].Expression)?.GetNonNullableType();
        if (payload is null || payload.TypeKind == TypeKind.Error)
            return;

        if (name == ResultFacts.OkCaseName)
            _ok = Merge(_ok, payload);
        else
            _error = Merge(_error, payload);
    }

    private static TypeSymbol Merge(TypeSymbol? current, TypeSymbol incoming)
    {
        incoming = TypeSymbolNormalization.NormalizeForInference(incoming);
        if (current is null)
            return incoming;

        return SymbolEqualityComparer.Default.Equals(current, incoming)
            ? current
            : TypeSymbolNormalization.GetBestCommonType([current, incoming]);
    }
}
