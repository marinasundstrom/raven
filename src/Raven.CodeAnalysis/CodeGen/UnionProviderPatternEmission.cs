using System.Linq;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class UnionProviderPatternEmission
{
    internal static bool TryEmit(
        ExpressionGenerator host,
        BoundPattern pattern,
        NamedTypeSymbol carrier,
        NamedTypeSymbol provider,
        Generator scope,
        IILocal? existingLocal)
    {
        if (pattern is not (BoundDeclarationPattern or BoundConstantPattern or BoundPropertyPattern or
            BoundDeconstructPattern or BoundPositionalPattern or BoundComparisonPattern or BoundRangePattern))
            return false;

        // An inferred binding retains the carrier, just as for ordinary unions.
        if (pattern is BoundDeclarationPattern binding &&
            SymbolEqualityComparer.Default.Equals(binding.Type, carrier))
            return false;

        var il = host.ILGenerator;
        var unionClr = Generator.InstantiateType(host.ResolveClrType(carrier));
        var local = existingLocal ?? il.DeclareLocal(unionClr);
        if (existingLocal is null)
            il.Emit(OpCodes.Stloc, local);
        else
            il.Emit(OpCodes.Pop);

        var done = il.DefineLabel();
        var objectType = host.Compilation.GetSpecialType(SpecialType.System_Object);
        var isStruct = carrier.IsValueType;
        if (!isStruct)
        {
            var present = il.DefineLabel();
            il.Emit(OpCodes.Ldloc, local);
            il.Emit(OpCodes.Brtrue, present);
            il.Emit(OpCodes.Ldnull);
            host.EmitPattern(pattern, objectType, scope);
            il.Emit(OpCodes.Br, done);
            il.MarkLabel(present);
        }

        var isNull = pattern is BoundConstantPattern constant && ExpressionGenerator.IsNullConstantPattern(constant) ||
            pattern is BoundDeclarationPattern { Type.TypeKind: TypeKind.Null };
        if (isNull && FindHasValue(provider) is { } hasValue)
        {
            LoadReceiver();
            CallInterface(hasValue);
            il.Emit(OpCodes.Ldc_I4_0);
            il.Emit(OpCodes.Ceq);
        }
        else if (pattern is BoundDeclarationPattern declaration &&
            DiscriminatedUnionConversion.FindExtractor(provider, declaration.Type) is { } extraction)
        {
            var memberType = extraction.Parameters[0].GetByRefElementType();
            var member = il.DeclareLocal(host.ResolveClrType(memberType));
            var failed = il.DefineLabel();
            LoadReceiver();
            il.Emit(OpCodes.Ldloca, member);
            CallInterface(extraction);
            il.Emit(OpCodes.Brfalse, failed);
            il.Emit(OpCodes.Ldloc, member);
            host.EmitPattern(pattern, memberType, scope, member);
            il.Emit(OpCodes.Br, done);
            il.MarkLabel(failed);
            il.Emit(OpCodes.Ldc_I4_0);
        }
        else
        {
            var getter = provider.GetMembers("Value").OfType<PropertySymbol>()
                .Single(property => property.GetMethod is { IsStatic: false, DeclaredAccessibility: Accessibility.Public }).GetMethod!;
            LoadReceiver();
            CallInterface(getter);
            host.EmitPattern(pattern, objectType, scope);
        }

        il.MarkLabel(done);
        return true;

        void LoadReceiver() => il.Emit(isStruct ? OpCodes.Ldloca : OpCodes.Ldloc, local);

        void CallInterface(MethodSymbol method)
        {
            if (isStruct)
                il.Emit(OpCodes.Constrained, unionClr);
            il.Emit(OpCodes.Callvirt, host.GetMethodInfo(method));
        }
    }

    private static MethodSymbol? FindHasValue(NamedTypeSymbol provider)
    {
        foreach (var member in provider.GetMembers("HasValue"))
        {
            if (member is PropertySymbol property && property.Type.SpecialType == SpecialType.System_Boolean &&
                property.GetMethod is { IsStatic: false, DeclaredAccessibility: Accessibility.Public } getter)
                return getter;
        }

        return null;
    }
}
