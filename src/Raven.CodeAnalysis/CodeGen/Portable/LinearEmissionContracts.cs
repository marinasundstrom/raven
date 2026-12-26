using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

// Logical instructions carry compiler symbols, never Reflection.Emit or native metadata handles.
internal enum LinearInstructionKind { ValueUnpack, DirectInstanceCall, BaseConstructorCall, ConstrainedCall, EnumFromInt32, EnumToInt32, Constant, Argument, Add, Subtract, Multiply, Call, ConsoleWrite, String, Return, LoadLocal, StoreLocal, Boolean, Not, Equal, Less, Greater, Label, Branch, BranchTrue, BranchFalse, Pop, Constant64, Convert64, Convert32, Negate, Complement, Divide, Remainder, BitwiseAnd, BitwiseOr, BitwiseXor, ShiftLeft, ShiftRight, Receiver, LoadField, StoreField, InstanceCall, InterfaceCall, NewObject, NewArray, LoadElement, StoreElement, ArrayLength, Duplicate, DefaultValue, LocalAddress, LoadIndirect, StoreIndirect, ValueInstanceCall, CompilerFailure, FunctionBind, FunctionInvoke, ReferenceConvert, ConvertByte, BoxToObject, FieldAddress, ReferenceIsNull, TypeTest, UnboxAny, LoadCapture, ArgumentAddress, ConstantSingle, ConstantDouble, ConvertSingle, ConvertDouble, LessOrUnordered, GreaterOrUnordered, ConvertSByte, ConvertInt16, ConvertUInt16, ConvertUInt32, ConvertUInt64, UnsignedDivide, UnsignedRemainder, UnsignedShiftRight, UnsignedLess, UnsignedGreater, UnsignedConvertDouble, LoadTypeToken, NewTuple, LoadTupleElement, StoreTupleElement, ElementAddress, CheckedAdd, UnsignedCheckedAdd, CheckedSubtract, UnsignedCheckedSubtract, CheckedMultiply, UnsignedCheckedMultiply, CheckedConvert, ConvertNativeInt, ConvertNativeUInt, PointerCast, TaggedTemplateShape }

internal readonly record struct LinearInstruction(
    LinearInstructionKind Kind, SyntaxNode Syntax, int Integer = 0, MethodSymbol? Method = null, string? Text = null, long Long = 0, FieldSymbol? Field = null, TypeSymbol? Type = null, TaggedTemplateSite? TemplateSite = null);

internal interface ILinearMethodBuilder
{
    void DeclareLocal(EmissionType type);
    void DefineLabel();
    void Emit(LinearInstruction instruction);
}

internal sealed record LinearBodyFailure(string Detail, SyntaxNode Syntax);

// Logical value types carry compiler identity, never backend handles.
// Imported composition locals retain exact producer contracts; native source locals use structural signatures.
internal readonly record struct EmissionType(EmissionPrimitiveType? Primitive = null, NamedTypeSymbol? Nominal = null, ArrayTypeSymbol? Array = null, TypeParameterSymbol? MethodParameter = null, TypeParameterSymbol? OwnerParameter = null, bool IsByReference = false, PointerTypeSymbol? Pointer = null, TypeSymbol? Composition = null, MethodSymbol? CompositionProducer = null, FunctionReturnTypeSymbol? FunctionReturn = null);
