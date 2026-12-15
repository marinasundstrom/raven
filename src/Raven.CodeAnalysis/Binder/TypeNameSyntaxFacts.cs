using System;
using System.Linq;

namespace Raven.CodeAnalysis;

internal static class TypeNameSyntaxFacts
{
    internal static int Arity(GenericNameSyntax generic)
    {
        var arguments = generic.TypeArgumentList.Arguments;
        return Math.Max(arguments.Count, arguments.SeparatorCount + 1);
    }

    internal static bool HasOmittedTypeArguments(TypeArgumentListSyntax list)
    {
        var arguments = list.Arguments;
        for (var i = 0; i < arguments.Count; i++)
        {
            var type = arguments[i].Type;
            if (type is not IdentifierNameSyntax { Identifier.IsMissing: true } && !type.IsMissing)
                return false;
        }

        return true;
    }

    internal static SimpleNameSyntax? Terminal(NameSyntax name)
        => (name is QualifiedNameSyntax qualified ? qualified.Right : name) as SimpleNameSyntax;

    internal static bool IsIncompleteImportName(NameSyntax name)
    {
        // Empty argument slots in an open generic are intentional, not incomplete identifiers.
        if (Terminal(name) is GenericNameSyntax generic && HasOmittedTypeArguments(generic.TypeArgumentList))
        {
            if (generic.Identifier.IsMissing)
                return true;
            if (name is not QualifiedNameSyntax qualified)
                return false;
            name = qualified.Left;
        }

        return name.DescendantNodesAndSelf().OfType<SimpleNameSyntax>().Any(static part => part.Identifier.IsMissing);
    }

    internal static string ImportMetadataName(NameSyntax name, int requestedArity = 0)
    {
        if (Terminal(name) is GenericNameSyntax generic)
        {
            var simple = $"{generic.Identifier.ValueText}`{Arity(generic)}";
            return name is QualifiedNameSyntax qualified ? qualified.Left.ToValueString() + "." + simple : simple;
        }

        var text = name.ToValueString();
        return requestedArity > 0 ? $"{text}`{requestedArity}" : text;
    }

    // Qualified names are left-associated. Fill the result backwards without recursion.
    internal static string[] Flatten(NameSyntax name)
    {
        var count = 0;
        var current = name;
        while (current is QualifiedNameSyntax qualified)
        {
            if (qualified.Right is SimpleNameSyntax)
                count++;
            current = qualified.Left;
        }

        var parts = new string[current is SimpleNameSyntax ? count + 1 : count];
        var index = parts.Length;
        while (name is QualifiedNameSyntax parent)
        {
            if (parent.Right is SimpleNameSyntax right)
                parts[--index] = right.Identifier.ValueText;
            name = parent.Left;
        }

        if (name is SimpleNameSyntax first)
            parts[0] = first.Identifier.ValueText;
        return parts;
    }
}
