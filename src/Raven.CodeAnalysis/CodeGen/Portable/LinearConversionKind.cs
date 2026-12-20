namespace Raven.CodeAnalysis.CodeGen.Portable;

internal enum LinearConversionKind
{
    Unsupported,
    Identity,
    TypedNull,
    UserCall,
    ValueUnpack,
    Box,
    BoxAndConvert,
    Unbox,
    Reference,
    EnumFromInt32,
    EnumToInt32,
    IntegerToPointer,
    PointerToInteger,
    PointerCast,
    Numeric
}
