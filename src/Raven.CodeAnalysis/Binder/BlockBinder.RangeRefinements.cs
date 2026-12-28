using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface RefinementServices
{
    void CheckImportedRange(Symbol slot, TypeSymbol type, BoundExpression value, SyntaxNode? site);
}

partial class BlockBinder
{
    bool ConversionExpressionServices.RejectUnprovenRange(BoundExpression expression, TypeSymbol targetType, Conversion conversion, SyntaxNode? site)
        => RejectUnprovenRange(expression, targetType, conversion, site);

    protected bool RejectUnprovenRange(BoundExpression expression, TypeSymbol targetType, Conversion conversion, SyntaxNode? site)
    {
        if (!conversion.IsUserDefined || Compilation.Options.TargetPlatform != TargetPlatform.NeoCLR ||
            Compilation.GetInt32RangeRefinement(targetType) is not { } range ||
            EstablishesRange(expression, site, range)) return false;
        _diagnostics.Report(Diagnostic.Create(Compilation.UnprovenRefinement, site?.GetLocation() ?? Location.None,
            range.Minimum, range.Maximum, targetType.Name));
        return true;
    }

    void RefinementServices.CheckImportedRange(Symbol slot, TypeSymbol type, BoundExpression value, SyntaxNode? site)
    {
        if (!Compilation.IsRefinementStoragePass && Compilation.Options.TargetPlatform == TargetPlatform.NeoCLR && type.SpecialType is (SpecialType.System_Int32 or SpecialType.System_Int64) &&
            !SymbolEqualityComparer.Default.Equals(slot.ContainingAssembly, Compilation.Assembly) &&
            Compilation.GetSignatureRange(slot.GetAttributes()) is { } contract && !EstablishesRange(value, site, contract.Range))
            _diagnostics.Report(Diagnostic.Create(Compilation.UnprovenRefinement, site?.GetLocation() ?? Location.None,
                contract.Range.Minimum, contract.Range.Maximum, contract.Declaration?.Name ?? "int"));
    }

    private bool EstablishesRange(BoundExpression expression, SyntaxNode? site, Int32RangeRefinement target)
    {
        var declared = expression is BoundInvocationExpression call
            ? Compilation.GetSignatureRange(call.Method.GetReturnTypeAttributes())?.Range
            : expression.Symbol is PropertySymbol or FieldSymbol
                ? Compilation.GetSignatureRange(expression.Symbol.GetAttributes())?.Range ?? Compilation.GetInt32RangeRefinement(expression.Type)
                : Compilation.GetInt32RangeRefinement(expression.Type);
        if (declared is not null && declared.Minimum >= target.Minimum && declared.Maximum <= target.Maximum)
            return true;
        if (site is ArgumentSyntax argument) site = argument.Expression;
        if (site is ExpressionSyntax value && Compilation.TryReadInteger(value, out var number))
            return number >= target.Minimum && number <= target.Maximum;
        if (expression is BoundLiteralExpression { Value: int literal })
            return literal >= target.Minimum && literal <= target.Maximum;

        var symbol = expression switch
        {
            BoundLocalAccess local => (Symbol)local.Local,
            BoundParameterAccess parameter when parameter.Parameter.RefKind == RefKind.None => parameter.Parameter,
            _ => null
        };
        if (symbol is null || site is not IdentifierNameSyntax usage) return false;

        // Track the tested storage through straight-line literal writes in the true branch.
        var block = usage.Ancestors().OfType<BlockStatementSyntax>().FirstOrDefault();
        if (block?.Parent is not IfStatementSyntax guard || guard.ThenStatement.Span != block.Span ||
            guard.Condition is not IsPatternExpressionSyntax { Expression: IdentifierNameSyntax tested } test ||
            Compilation.ReadRange(test.Pattern) is not { } range ||
            range.Minimum < target.Minimum || range.Maximum > target.Maximum)
            return false;
        if (!SymbolEqualityComparer.Default.Equals(symbol, SemanticModel.GetBinder(tested).LookupSymbol(tested.Identifier.ValueText)))
            return false;
        foreach (var statement in block.Statements.TakeWhile(statement => statement.Span.End <= usage.Span.Start))
        {
            if (statement is not AssignmentStatementSyntax
                {
                    Left: IdentifierNameSyntax left,
                    OperatorToken.Kind: SyntaxKind.EqualsToken
                } assignment ||
                !Compilation.TryReadInteger(assignment.Right, out var updated))
                return false;
            var storage = SemanticModel.GetBinder(left).LookupSymbol(left.Identifier.ValueText);
            if (storage is not LocalSymbol { Type.SpecialType: SpecialType.System_Int32 }) return false;
            if (SymbolEqualityComparer.Default.Equals(storage, symbol) &&
                (updated < target.Minimum || updated > target.Maximum)) return false;
        }
        // Only transparent wrappers and a first positional argument can precede this read.
        for (var parent = usage.Parent; parent != null && parent != block; parent = parent.Parent)
        {
            if (parent is ArgumentListSyntax list && list.Arguments.Count > 0 &&
                list.Arguments[0].Span.Contains(usage.Span)) continue;
            if (parent is InvocationExpressionSyntax { Expression: MemberAccessExpressionSyntax { Expression: IdentifierNameSyntax owner } } &&
                SemanticModel.GetBinder(owner).LookupSymbol(owner.Identifier.ValueText) is NamedTypeSymbol) continue;
            if (parent is InvocationExpressionSyntax { Expression: IdentifierNameSyntax } or ArgumentSyntax or
                ReturnStatementSyntax or ExpressionStatementSyntax or ParenthesizedExpressionSyntax) continue;
            return false;
        }
        return true;
    }
}
