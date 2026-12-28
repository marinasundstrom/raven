using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ImplicitIndexServices : IndexerAccessibility
{
    IndexerResolution OrdinaryIndexer(TypeSymbol type, BoundExpression[] arguments, SeparatedSyntaxList<ArgumentSyntax> syntax,
        bool setter, bool getter);
    bool IsIndex(TypeSymbol type);
    TypeSymbol IntegerType { get; }
    LocalSymbol IndexTemp(TypeSymbol type, SyntaxNode syntax);
}

internal readonly record struct IndexerResolution(PropertySymbol? Indexer, BoundExpression[] Arguments,
    MethodSymbol? LengthGetter, MethodSymbol? GetOffset, bool Ambiguous, IReadOnlyList<PropertySymbol>? Rejected = null);

internal static class ImplicitIndexBinding
{
    internal static IndexerResolution Resolve(ImplicitIndexServices services, TypeSymbol type, BoundExpression[] arguments,
        SeparatedSyntaxList<ArgumentSyntax> syntax, bool setter, bool getter)
    {
        var result = services.OrdinaryIndexer(type, arguments, syntax, setter, getter);
        if (result.Indexer is not null || result.Ambiguous || arguments.Length != 1 ||
            arguments[0].Type is not NamedTypeSymbol index || index.TypeKind == TypeKind.Error ||
            !services.IsIndex(index) || FindLength(services, type) is not { } length ||
            FindOffset(index) is not { } offset)
            return result;

        // Probe with an integer but retain the authored index until the location is captured.
        var zero = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0, services.IntegerType);
        var probe = services.OrdinaryIndexer(type, [zero], syntax, setter, getter);
        if (probe.Ambiguous)
            return new IndexerResolution(null, arguments, null, null, true);
        var candidate = probe.Indexer;
        if (candidate?.Parameters is not [{ Type.SpecialType: SpecialType.System_Int32 }])
            return result;
        return new IndexerResolution(candidate, arguments, length, offset, false);
    }

    private static MethodSymbol? FindOffset(NamedTypeSymbol type)
    {
        foreach (var member in type.GetMembers("GetOffset"))
        {
            if (member is MethodSymbol
                {
                    IsStatic: false, DeclaredAccessibility: Accessibility.Public,
                    ReturnType.SpecialType: SpecialType.System_Int32, Parameters: [{ Type.SpecialType: SpecialType.System_Int32 }]
                } method)
                return method;
        }
        return null;
    }

    private static MethodSymbol? FindLength(ImplicitIndexServices services, TypeSymbol type) =>
        FindGetter(services, type, "Length") ?? FindGetter(services, type, "Count");

    private static MethodSymbol? FindGetter(ImplicitIndexServices services, TypeSymbol type, string name)
    {
        var direct = DeclaredGetter(services, type, name);
        if (direct is not null || type.TypeKind != TypeKind.Interface)
            return direct;

        // Prefer the deepest inherited interface, preserving declaration order for ties.
        MethodSymbol? best = null;
        var depth = -1;
        foreach (var contract in type.AllInterfaces)
        {
            var current = contract.AllInterfaces.Length;
            if (current > depth && DeclaredGetter(services, contract, name) is { } getter)
            {
                best = getter;
                depth = current;
            }
        }
        return best;
    }

    private static MethodSymbol? DeclaredGetter(ImplicitIndexServices services, TypeSymbol type, string name)
    {
        foreach (var member in type.GetMembers(name))
        {
            if (member is PropertySymbol
                {
                    IsStatic: false, Parameters.Length: 0,
                    Type.SpecialType: SpecialType.System_Int32, GetMethod: { } getter
                } property &&
                services.Accessible(property) && services.Accessible(getter))
                return getter;
        }
        return null;
    }

    internal static BoundIndexerAccessExpression Access(ImplicitIndexServices services, BoundExpression receiver,
        TypeSymbol originalType, IndexerResolution resolution, PropertySymbol indexer, SyntaxNode syntax)
    {
        var arguments = resolution.Arguments;
        if (resolution.GetOffset is not { } offset)
            return new BoundIndexerAccessExpression(receiver, arguments, indexer);
        var type = receiver.Type ?? originalType;
        var resolved = ReferenceEquals(type, originalType) ? resolution.LengthGetter : FindLength(services, type);
        if (resolved is not { } length)
            return new BoundIndexerAccessExpression(receiver, arguments, indexer);

        // Preserve the address of mutable struct storage. Capture other receivers by value.
        var address = type.IsValueType && receiver is BoundLocalAccess or BoundParameterAccess or
            BoundFieldAccess or BoundArrayAccessExpression or BoundDereferenceExpression or BoundSelfExpression;
        var value = address ? new BoundAddressOfExpression(receiver) : receiver;
        var input = new BoundLocalAccess(services.IndexTemp(value.Type!, syntax));
        BoundExpression target = address ? new BoundDereferenceExpression(input, type) : input;
        var index = new BoundLocalAccess(services.IndexTemp(arguments[0].Type!, syntax));
        var size = new BoundInvocationExpression(length, [], target, requiresReceiverAddress: type.IsValueType);
        var compute = new BoundInvocationExpression(offset, [size], index, requiresReceiverAddress: true);
        var position = new BoundLocalAccess(services.IndexTemp(compute.Type!, syntax));
        var captures = ImmutableArray.Create<BoundStatement>(Declare(input, value), Declare(index, arguments[0]),
            Declare(position, compute));
        return new BoundIndexerAccessExpression(target, [position], indexer, captures);
    }

    private static BoundLocalDeclarationStatement Declare(BoundLocalAccess access, BoundExpression value) =>
        new([new BoundVariableDeclarator(access.Local, value)]);
}
