using System;
using System.Globalization;
using System.Reflection;
using System.Reflection.Emit;
using System.Text;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class LiteralEmission
{
    private static readonly ConstructorInfo DecimalConstructor =
        typeof(decimal).GetConstructor([typeof(int), typeof(int), typeof(int), typeof(bool), typeof(byte)])!;
    private static readonly ConstructorInfo DateConstructor =
        typeof(DateTime).GetConstructor([typeof(long), typeof(DateTimeKind)])!;

    internal static void Expression(ExpressionGenerator host, BoundLiteralExpression literal)
    {
        switch (literal.Kind)
        {
            case BoundLiteralExpressionKind.NullLiteral:
                // Synthesized null guards may carry the storage type without a conversion.
                var type = literal.GetConvertedType() ?? literal.Type;
                if (type is null)
                    host.ILGenerator.Emit(OpCodes.Ldnull);
                else
                    host.EmitDefaultValue(type);
                break;
            case BoundLiteralExpressionKind.TrueLiteral:
                host.ILGenerator.Emit(OpCodes.Ldc_I4_1);
                break;
            case BoundLiteralExpressionKind.FalseLiteral:
                host.ILGenerator.Emit(OpCodes.Ldc_I4_0);
                break;
            default:
                Value(host, literal.Value);
                break;
        }
    }

    internal static void Value(ExpressionGenerator host, object? value)
    {
        var il = host.ILGenerator;
        switch (value)
        {
            case null: il.Emit(OpCodes.Ldnull); break;
            case string text: il.Emit(OpCodes.Ldstr, text); break;
            case bool flag: il.Emit(flag ? OpCodes.Ldc_I4_1 : OpCodes.Ldc_I4_0); break;
            case GraphemeLiteralValue grapheme: Grapheme(host, grapheme.Text); break;
            case Rune scalar when host.Compilation.Options.UseGraphemeChar: Grapheme(host, scalar.ToString()); break;
            case char ch when host.Compilation.Options.UseGraphemeChar: Grapheme(host, ch.ToString()); break;
            case Rune scalar: il.Emit(OpCodes.Ldc_I4, scalar.Value); break;
            case char ch: il.Emit(OpCodes.Ldc_I4, (int)ch); break;
            case sbyte i: il.Emit(OpCodes.Ldc_I4, (int)i); break;
            case byte i: il.Emit(OpCodes.Ldc_I4, (int)i); break;
            case short i: il.Emit(OpCodes.Ldc_I4, (int)i); break;
            case ushort i: il.Emit(OpCodes.Ldc_I4, (int)i); break;
            case int i: il.Emit(OpCodes.Ldc_I4, i); break;
            case uint i: il.Emit(OpCodes.Ldc_I4, unchecked((int)i)); break;
            case long i: il.Emit(OpCodes.Ldc_I8, i); break;
            case ulong i: il.Emit(OpCodes.Ldc_I8, unchecked((long)i)); break;
            case float number: il.Emit(OpCodes.Ldc_R4, number); break;
            case double number: il.Emit(OpCodes.Ldc_R8, number); break;
            case decimal number: EmitDecimal(il, number); break;
            case nint native:
                il.Emit(OpCodes.Ldc_I8, native.ToInt64());
                il.Emit(OpCodes.Conv_I);
                break;
            case nuint native:
                il.Emit(OpCodes.Ldc_I8, unchecked((long)native.ToUInt64()));
                il.Emit(OpCodes.Conv_U);
                break;
            case Enum member:
                Value(host, Convert.ChangeType(member, Enum.GetUnderlyingType(member.GetType()), CultureInfo.InvariantCulture));
                break;
            case DateTime date:
                il.Emit(OpCodes.Ldc_I8, date.Ticks);
                il.Emit(OpCodes.Ldc_I4, (int)date.Kind);
                il.Emit(OpCodes.Newobj, DateConstructor);
                break;
            default:
                throw new NotSupportedException($"Unsupported literal type '{value.GetType()}'.");
        }
    }

    internal static void Grapheme(ExpressionGenerator host, string text)
    {
        var factory = host.Compilation.GetSpecialType(SpecialType.System_Char).GetMembers("FromString")
            .OfType<MethodSymbol>().Single(m => m.IsStatic && m.Parameters.Length == 1);
        host.ILGenerator.Emit(OpCodes.Ldstr, text);
        host.ILGenerator.Emit(OpCodes.Call, host.GetMethodInfo(factory));
    }

    internal static void EmitDecimal(IILBuilder il, decimal value)
    {
        Span<int> bits = stackalloc int[4];
        decimal.GetBits(value, bits);
        il.Emit(OpCodes.Ldc_I4, bits[0]);
        il.Emit(OpCodes.Ldc_I4, bits[1]);
        il.Emit(OpCodes.Ldc_I4, bits[2]);
        il.Emit(bits[3] < 0 ? OpCodes.Ldc_I4_1 : OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Ldc_I4, (bits[3] >> 16) & 255);
        il.Emit(OpCodes.Newobj, DecimalConstructor);
    }
}
