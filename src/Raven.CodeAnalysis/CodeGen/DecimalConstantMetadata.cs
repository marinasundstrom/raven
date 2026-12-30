using System;
using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.CompilerServices;

namespace Raven.CodeAnalysis.CodeGen;

internal static class DecimalConstantMetadata
{
    private static readonly ConstructorInfo AttributeConstructor = typeof(DecimalConstantAttribute)
        .GetConstructor([typeof(byte), typeof(byte), typeof(uint), typeof(uint), typeof(uint)])!;

    internal static CustomAttributeBuilder Attribute(decimal value)
    {
        Span<int> bits = stackalloc int[4];
        decimal.GetBits(value, bits);
        return new CustomAttributeBuilder(AttributeConstructor,
            [(byte)((bits[3] >> 16) & 255), (byte)(bits[3] < 0 ? 128 : 0),
             unchecked((uint)bits[2]), unchecked((uint)bits[1]), unchecked((uint)bits[0])]);
    }

    // MetadataLoadContext cannot instantiate attributes. Accept both CLI constructor signatures.
    internal static object? Read(FieldInfo field)
    {
        if (field.FieldType.FullName != "System.Decimal")
            return null;

        foreach (var attribute in field.GetCustomAttributesData())
        {
            if (attribute.AttributeType.FullName != "System.Runtime.CompilerServices.DecimalConstantAttribute")
                continue;

            var args = attribute.ConstructorArguments;
            if (args.Count != 5 || args[0].Value is not byte scale || scale > 28 || args[1].Value is not byte sign)
                return null;
            if (args[2].Value is uint high && args[3].Value is uint middle && args[4].Value is uint low)
                return new decimal(unchecked((int)low), unchecked((int)middle), unchecked((int)high), sign != 0, scale);
            if (args[2].Value is int hi && args[3].Value is int mid && args[4].Value is int lo)
                return new decimal(lo, mid, hi, sign != 0, scale);
            return null;
        }
        return null;
    }
}
