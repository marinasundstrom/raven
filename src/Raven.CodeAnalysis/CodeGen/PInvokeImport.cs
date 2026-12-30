using System;
using System.Collections.Immutable;
using System.Runtime.InteropServices;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PInvokeImport
{
    // Let PersistedAssemblyBuilder encode the pseudo-attribute. DefinePInvokeMethod
    // maps CharSet.None to Auto and cannot express all the import flags.
    internal static bool Prepare(ref ImmutableArray<AttributeData> attributes, bool isGeneric)
    {
        for (var i = 0; i < attributes.Length; i++)
        {
            var attribute = attributes[i];
            if (attribute.AttributeClass.ToFullyQualifiedMetadataName() != typeof(DllImportAttribute).FullName)
                continue;

            var arguments = attribute.ConstructorArguments;
            if (isGeneric || arguments.IsDefaultOrEmpty || arguments[0].Value is not string library || string.IsNullOrWhiteSpace(library))
            {
                attributes = attributes.RemoveAt(i);
                return false;
            }

            var named = attribute.NamedArguments;
            var hasConvention = false;
            for (var j = named.Length - 1; j >= 0; j--)
            {
                var (key, argument) = named[j];
                switch (key)
                {
                    case nameof(DllImportAttribute.CallingConvention):
                        hasConvention = true;
                        break;
                    case nameof(DllImportAttribute.CharSet) when argument.Value is CharSet.None or (int)CharSet.None:
                    case nameof(DllImportAttribute.EntryPoint) when string.IsNullOrWhiteSpace(argument.Value as string):
                        named = named.RemoveAt(j);
                        break;
                }
            }

            // The attribute encoder defaults to Cdecl. .NET declarations default to Winapi.
            if (!hasConvention)
                named = named.Add(new(nameof(DllImportAttribute.CallingConvention), TypedConstant.CreateEnum(null, (int)CallingConvention.Winapi)));

            if (named != attribute.NamedArguments)
                attributes = attributes.SetItem(i, new AttributeData(attribute.AttributeClass, attribute.AttributeConstructor,
                    arguments, named, attribute.ApplicationSyntaxReference));

            return true;
        }

        return false;
    }
}
