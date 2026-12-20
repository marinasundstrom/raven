using System.Text;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

// The target supplies the character type. The portable plan only needs its contracts.
internal readonly record struct LinearGrapheme(NamedTypeSymbol Owner, MethodSymbol Method, EmissionType Storage)
{
    internal static string? Text(object? value) => value switch
    {
        GraphemeLiteralValue grapheme => grapheme.Text,
        char character => character.ToString(),
        Rune scalar => scalar.ToString(),
        _ => null
    };

    internal static MethodSymbol? Factory(NamedTypeSymbol owner)
    {
        MethodSymbol? result = null;
        foreach (var symbol in owner.GetMembers("FromString"))
        {
            if (symbol is not MethodSymbol { IsStatic: true, Arity: 0, DeclaredAccessibility: Accessibility.Public } method ||
                method.Parameters is not [{ RefKind: RefKind.None, Type.SpecialType: SpecialType.System_String }] ||
                method.ReturnType.SpecialType != SpecialType.System_Char)
                continue;
            if (result is not null)
                return null;
            result = method;
        }
        return result;
    }

    internal static MethodSymbol? Equality(NamedTypeSymbol owner)
    {
        MethodSymbol? result = null;
        foreach (var symbol in owner.GetMembers("Equals"))
        {
            if (symbol is not MethodSymbol { IsStatic: false, Arity: 0 } method ||
                method.Parameters is not [{ RefKind: RefKind.None, Type.SpecialType: SpecialType.System_Char }] ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean)
                continue;
            if (result is not null)
                return null;
            result = method;
        }
        return result;
    }

    internal static bool TryEmitLiteral(LinearBodyTypes types, LinearBodyBuilder builder, NamedTypeSymbol owner,
        string text, SyntaxNode syntax)
    {
        if (Factory(owner) is not { } factory || !types.TrySignature(factory, out var signature) ||
            types.Capabilities?.Allows(signature) != true)
            return false;
        builder.Emit(LinearInstructionKind.String, syntax, text: text);
        builder.Emit(LinearInstructionKind.Call, syntax, method: factory);
        return true;
    }

    internal static bool TryComparison(LinearBodyTypes types, LinearBodyMembers members, NamedTypeSymbol owner,
        out LinearGrapheme comparison)
    {
        comparison = default;
        if (Equality(owner) is not { } equals || !members.SupportsInstanceCall(equals) ||
            !types.TryType(owner, false, out var storage))
            return false;
        comparison = new(owner, equals, storage);
        return true;
    }

    internal void EmitReceiver(LinearBodyBuilder builder, LinearBodyLocals locals, SyntaxNode syntax)
    {
        var slot = LinearOperands.Store(builder, locals, Storage, syntax);
        builder.Add(new(LinearInstructionKind.LocalAddress, syntax, slot, Type: Owner));
    }
}
