using System.Collections.Generic;
using System.Text;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ExtensionReceiverName
{
    internal static string Create(TypeSymbol receiver)
    {
        if (receiver is TypeParameterSymbol)
            return receiver.Name;

        var builder = new StringBuilder();
        Append(receiver, builder, new HashSet<TypeSymbol>(SymbolEqualityComparer.Default));
        return builder.ToString();
    }

    private static void Append(TypeSymbol type, StringBuilder builder, HashSet<TypeSymbol> visiting)
    {
        if (!visiting.Add(type))
        {
            builder.Append(type.Name);
            return;
        }

        switch (type)
        {
            case NamedTypeSymbol named:
                builder.Append(named.Name);
                var arguments = named is ConstructedNamedTypeSymbol constructed
                    ? constructed.GetExplicitTypeArgumentsForInference()
                    : named.TypeArguments;
                if (!arguments.IsDefaultOrEmpty)
                {
                    foreach (var argument in arguments)
                    {
                        builder.Append('_');
                        Append(argument, builder, visiting);
                    }
                }
                break;
            case ArrayTypeSymbol array:
                Append(array.ElementType, builder, visiting);
                builder.Append("_Array");
                break;
            default:
                builder.Append(type.Name);
                break;
        }

        visiting.Remove(type);
    }
}
