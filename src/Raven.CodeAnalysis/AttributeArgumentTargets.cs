using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct AttributeArgumentTargets(TypeSymbol? Target, TypeSymbol? EnumTarget)
{
    internal static int GetPosition(AttributeSyntax attribute, ArgumentSyntax argument)
    {
        if (argument.NameColon is not null || attribute.ArgumentList is not { } list)
            return -1;

        var position = 0;
        var arguments = list.Arguments;
        for (var i = 0; i < arguments.Count; i++)
        {
            // Accessing the list again can create a different red wrapper.
            var current = arguments[i];
            if (current.Position == argument.Position && ReferenceEquals(current.Green, argument.Green) &&
                ReferenceEquals(current.SyntaxTree, argument.SyntaxTree))
                return position;
            if (current.NameColon is null)
                position++;
        }

        return -1;
    }

    internal static AttributeArgumentTargets Resolve(NamedTypeSymbol attributeType, int position)
    {
        if (position < 0)
            return default;

        TypeSymbol? target = null;
        TypeSymbol? enumTarget = null;
        var ambiguous = false;
        foreach (var constructor in attributeType.Constructors)
        {
            if (constructor.IsStatic)
                continue;

            var parameters = constructor.Parameters;
            if (parameters.Length <= position)
                continue;

            var candidate = parameters[position].Type;
            if (target is null)
                target = candidate;
            else if (!ambiguous && !HaveSameTypeIdentity(target, candidate))
                ambiguous = true;

            // A leading dot can still select a unique enum among unrelated overloads.
            var underlying = candidate.UnwrapLiteralType() ?? candidate;
            if (underlying is not NamedTypeSymbol { TypeKind: TypeKind.Enum })
                continue;

            if (enumTarget is not null && !HaveSameTypeIdentity(enumTarget, underlying))
                return default;

            enumTarget = underlying;
        }

        return new AttributeArgumentTargets(ambiguous ? null : target, enumTarget);
    }

    private static bool HaveSameTypeIdentity(TypeSymbol left, TypeSymbol right)
    {
        if (SymbolEqualityComparer.Default.Equals(left, right))
            return true;

        if (left is NamedTypeSymbol leftNamed &&
            right is NamedTypeSymbol rightNamed)
        {
            return string.Equals(
                leftNamed.ToFullyQualifiedMetadataName(),
                rightNamed.ToFullyQualifiedMetadataName(),
                StringComparison.Ordinal);
        }

        return false;
    }
}
