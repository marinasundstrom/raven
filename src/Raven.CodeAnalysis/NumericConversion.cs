namespace Raven.CodeAnalysis;

internal static class NumericConversion
{
    internal static bool IsFixedIntegral(SpecialType type) => type is
        SpecialType.System_SByte or SpecialType.System_Byte or SpecialType.System_Int16 or SpecialType.System_UInt16 or
        SpecialType.System_Int32 or SpecialType.System_UInt32 or SpecialType.System_Int64 or SpecialType.System_UInt64 or
        SpecialType.System_Char;

    private static bool IsNative(SpecialType type) => type is SpecialType.System_IntPtr or SpecialType.System_UIntPtr;

    private static bool IsReal(SpecialType type) => type is SpecialType.System_Single or SpecialType.System_Double or SpecialType.System_Decimal;

    internal static bool IsNumeric(SpecialType type) => IsFixedIntegral(type) || IsNative(type) || IsReal(type);

    // Identity and literal conversions are handled before ordinary numeric conversions.
    internal static Conversion Classify(SpecialType source, SpecialType destination)
    {
        if (source == destination || !IsNumeric(source) || !IsNumeric(destination))
            return Conversion.None;

        // Native integers participate in integral conversions only. Never assume a 64-bit host.
        if (IsNative(source) && IsReal(destination) || IsReal(source) && IsNative(destination))
            return Conversion.None;

        var widening = destination switch
        {
            SpecialType.System_Int16 => source is SpecialType.System_SByte or SpecialType.System_Byte,
            SpecialType.System_UInt16 => source is SpecialType.System_Byte or SpecialType.System_Char,
            SpecialType.System_Int32 or SpecialType.System_IntPtr => source is
                SpecialType.System_SByte or SpecialType.System_Byte or SpecialType.System_Int16 or
                SpecialType.System_UInt16 or SpecialType.System_Char ||
                destination == SpecialType.System_IntPtr && source == SpecialType.System_Int32,
            SpecialType.System_UInt32 or SpecialType.System_UIntPtr => source is
                SpecialType.System_Byte or SpecialType.System_UInt16 or SpecialType.System_Char ||
                destination == SpecialType.System_UIntPtr && source == SpecialType.System_UInt32,
            SpecialType.System_Int64 => source is SpecialType.System_IntPtr ||
                IsFixedIntegral(source) && source != SpecialType.System_UInt64,
            SpecialType.System_UInt64 => source is SpecialType.System_Byte or SpecialType.System_UInt16 or
                SpecialType.System_UInt32 or SpecialType.System_UIntPtr or SpecialType.System_Char,
            SpecialType.System_Single or SpecialType.System_Decimal => IsFixedIntegral(source),
            SpecialType.System_Double => IsFixedIntegral(source) || source == SpecialType.System_Single,
            _ => false
        };
        return new Conversion(isImplicit: widening, isNumeric: true);
    }

    internal static bool FitsInt32Constant(object? constant, SpecialType destination)
    {
        int? number = constant switch
        {
            int i => i,
            byte b => b,
            char c => c,
            sbyte sb => sb,
            short s => s,
            ushort us => us,
            _ => null
        };
        if (number is not int value)
            return false;

        return destination switch
        {
            SpecialType.System_SByte => value >= sbyte.MinValue && value <= sbyte.MaxValue,
            SpecialType.System_Byte => value >= 0 && value <= byte.MaxValue,
            SpecialType.System_Int16 => value >= short.MinValue && value <= short.MaxValue,
            SpecialType.System_UInt16 or SpecialType.System_Char => value >= 0 && value <= ushort.MaxValue,
            SpecialType.System_UInt32 or SpecialType.System_UInt64 or SpecialType.System_UIntPtr => value >= 0,
            _ => false
        };
    }
}
