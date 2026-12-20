using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearIndexValues(MethodSymbol source, BinaryOperatorServices operators, EmissionCapabilities? target)
{
    private static MethodSymbol? Factory(NamedTypeSymbol owner, string name, TypeSymbol input)
    {
        MethodSymbol? result = null;
        foreach (var member in owner.GetMembers(name))
        {
            if (member is not MethodSymbol { IsStatic: true, IsGenericMethod: false } method ||
                method.Parameters is not [{ RefKind: RefKind.None } parameter] ||
                !SymbolEqualityComparer.Default.Equals(parameter.Type, input) ||
                !SymbolEqualityComparer.Default.Equals(method.ReturnType, owner))
                continue;
            if (result is not null) return null;
            result = method;
        }
        return result;
    }

    private static PropertySymbol? Property(NamedTypeSymbol owner, string name, bool isStatic, TypeSymbol resultType)
    {
        PropertySymbol? result = null;
        foreach (var member in owner.GetMembers(name))
        {
            if (member is not PropertySymbol property || property.IsStatic != isStatic ||
                property.GetMethod is not { Parameters.IsEmpty: true } ||
                !SymbolEqualityComparer.Default.Equals(property.Type, resultType))
                continue;
            if (result is not null) return null;
            result = property;
        }
        return result;
    }

    private static MethodSymbol? Constructor(NamedTypeSymbol owner, BoundIndexExpression left, BoundIndexExpression right)
    {
        MethodSymbol? result = null;
        foreach (var method in owner.Constructors)
        {
            if (method.IsStatic || method.Parameters is not [{ RefKind: RefKind.None } first, { RefKind: RefKind.None } second] ||
                !SymbolEqualityComparer.Default.Equals(first.Type, left.Type) ||
                !SymbolEqualityComparer.Default.Equals(second.Type, right.Type))
                continue;
            if (result is not null) return null;
            result = method;
        }
        return result;
    }

    internal bool Index<T>(ref T emitter, BoundIndexExpression index, NamedTypeSymbol owner) where T : LinearIndexEmitter
    {
        var name = index.IsFromEnd ? "FromEnd" : "FromStart";
        if (Factory(owner, name, operators.GetSpecialType(SpecialType.System_Int32)) is not { } factory)
            return emitter.RejectIndex("missing or ambiguous System.Index factory", index);
        return emitter.IndexValue(new BoundInvocationExpression(factory, [index.Value]));
    }

    internal bool Range<T>(ref T emitter, BoundRangeExpression range, NamedTypeSymbol owner) where T : LinearIndexEmitter
    {
        var left = range.Left;
        var right = range.Right;
        if (!range.IsUpperExclusive && right is { } inclusive)
            return Inclusive(ref emitter, range, inclusive, owner);
        if (left is { } start && right is { } end)
        {
            if (Constructor(owner, start, end) is not { } constructor)
                return emitter.RejectIndex("missing or ambiguous System.Range constructor", range);
            return emitter.IndexValue(new BoundObjectCreationExpression(constructor, [start, end]));
        }
        if ((left ?? right) is { } endpoint)
        {
            var name = left is null ? "EndAt" : "StartAt";
            if (endpoint.Type is not { } input || Factory(owner, name, input) is not { } factory)
                return emitter.RejectIndex("missing or ambiguous System.Range factory", range);
            return emitter.IndexValue(new BoundInvocationExpression(factory, [endpoint]));
        }
        if (Property(owner, "All", true, owner)?.GetMethod is not { } getter)
            return emitter.RejectIndex("missing or ambiguous System.Range.All getter", range);
        return emitter.IndexValue(new BoundInvocationExpression(getter, []));
    }

    private bool Inclusive<T>(ref T emitter, BoundRangeExpression range, BoundIndexExpression endpoint, NamedTypeSymbol owner)
        where T : LinearIndexEmitter
    {
        var integer = operators.GetSpecialType(SpecialType.System_Int32);
        if (target?.Allows(LinearInstructionKind.CompilerFailure) != true ||
            endpoint.Type is not NamedTypeSymbol indexType || Property(indexType, "Value", false, integer) is not { } distance)
            return emitter.RejectIndex("inclusive System.Range endpoints require target-supported checked Index conversion", range);
        var fromEnd = endpoint.IsFromEnd;
        var token = fromEnd ? SyntaxKind.MinusToken : SyntaxKind.PlusToken;
        if (!BoundBinaryOperator.TryLookup(operators, SyntaxKind.EqualsEqualsToken, integer, integer, out var equality) ||
            !BoundBinaryOperator.TryLookup(operators, token, integer, integer, out var arithmetic))
            return emitter.RejectIndex("missing checked Index conversion operators", range);
        const string message = "Inclusive range endpoint has no representable exclusive boundary";
        BoundStatement invalid;
        if (emitter.FailureContract is { } contract)
        {
            if (RuntimeFailureLookup.Resolve(contract, emitter.FailureNamespace) is not { } failure)
                return emitter.RejectIndex("inclusive Index conversion requires the configured runtime failure function", range);
            var text = new BoundLiteralExpression(BoundLiteralExpressionKind.StringLiteral, message, operators.GetSpecialType(SpecialType.System_String));
            invalid = new BoundExpressionStatement(new BoundInvocationExpression(failure, [text]));
        }
        else
            invalid = new BoundThrowStatement(new BoundDefaultValueExpression(integer), compilerFailure: message);

        // Construct the original Index once after the start so negative distances fault before translation.
        var saved = new SourceLocalSymbol("<inclusiveEnd>", indexType, false, source,
            source.ContainingType, source.ContainingNamespace, [Location.None], []);
        var read = new BoundMemberAccessExpression(new BoundLocalAccess(saved), distance);
        var limit = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, fromEnd ? 0 : int.MaxValue, integer);
        var one = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, integer);
        var translated = new BoundBlockExpression([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(saved, endpoint)]),
            new BoundIfStatement(new BoundBinaryExpression(read, equality, limit), invalid),
            new BoundExpressionStatement(new BoundBinaryExpression(read, arithmetic, one))
        ], integer, []);
        return emitter.IndexValue(new BoundRangeExpression(range.Left, new BoundIndexExpression(translated, fromEnd, indexType), owner));
    }
}
