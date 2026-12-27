using System;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

internal static class UnionPatternEmission
{
    private static MethodInfo ResolveCase(Generator host, BoundCasePattern pattern, out Type carrier, out Type payload)
    {
        var symbol = pattern.TryGetMethod;
        var method = host.GetMethodInfo(symbol);
        if (host.MethodGenerator.TypeGenerator.CodeGen.UsesTargetMetadata)
        {
            // Metadata call proxies supply operands, not guest storage types.
            carrier = Generator.InstantiateType(host.ResolveClrType(symbol.ContainingType!));
            payload = Generator.InstantiateType(host.ResolveClrType(symbol.Parameters[0].GetByRefElementType()));
            return method;
        }

        carrier = method.DeclaringType ?? Generator.InstantiateType(host.ResolveClrType(pattern.CaseSymbol.Union));
        payload = RuntimeCarrierProjection.TryGetOutLocalElementType(method, carrier)
            ?? Generator.InstantiateType(host.ResolveClrType(pattern.CaseSymbol));
        return method;
    }

    internal static void EmitCase(ExpressionGenerator host, BoundCasePattern pattern, TypeSymbol input,
        Generator scope, IILocal? existingLocal, ILLabel? failure)
    {
        var il = host.ILGenerator;
        var failed = failure ?? il.DefineLabel();
        var method = ResolveCase(host, pattern, out var carrier, out var payload);
        var value = ExtractResolved(host, carrier, payload, method, pattern.CaseSymbol.Union, input, existingLocal, failed);
        var parameters = pattern.CaseSymbol.ConstructorParameters;
        var count = Math.Min(parameters.Length, pattern.Arguments.Length);
        for (var i = 0; i < count; i++)
        {
            var argument = pattern.Arguments[i];
            if (argument is BoundDiscardPattern)
                continue;

            var property = UnionPatternTargets.CaseProperty(pattern.CaseSymbol, parameters[i].Name);
            if (property?.GetMethod is not { } getter)
            {
                il.Emit(OpCodes.Br, failed);
                break;
            }

            il.Emit(payload.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, value);
            il.Emit(OpCodes.Call, host.GetMethodInfo(getter));
            host.EmitPatternTestBranchFalse(argument, property.Type, scope, failed);
        }

        PatternCaptureEmission.FromLocal(host, pattern.Designator, value, scope);
        if (failure is null)
            Complete(il, failed);
    }

    internal static void EmitMember(ExpressionGenerator host, BoundUnionMemberPattern pattern,
        TypeSymbol inputType, Generator scope, IILocal? existingLocal)
    {
        var il = host.ILGenerator;
        var failed = il.DefineLabel();
        var value = Extract(host, pattern.UnionType, pattern.MemberType, pattern.TryGetMethod, inputType, existingLocal, failed);
        il.Emit(OpCodes.Ldloc, value);
        host.EmitPatternTestBranchFalse(pattern.Pattern, pattern.MemberType, scope, failed, value);
        Complete(il, failed);
    }

    internal static bool TryEmitDeclaration(ExpressionGenerator host, BoundDeclarationPattern pattern,
        NamedTypeSymbol carrier, TypeKind kind, Generator scope, IILocal? existingLocal)
    {
        foreach (var member in carrier.GetMembers("TryGetValue"))
        {
            if (member is not MethodSymbol method || method.IsStatic ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean ||
                method.Parameters is not [{ RefKind: RefKind.Out } output])
                continue;

            var type = output.GetByRefElementType();
            if (!UnionPatternTargets.SameMember(type, pattern.DeclaredType))
                continue;

            var failed = host.ILGenerator.DefineLabel();
            var value = Extract(host, carrier, type, method, carrier, existingLocal, failed);
            PatternCaptureEmission.FromLocal(host, pattern.Designator, value, scope);
            Complete(host.ILGenerator, failed);
            return true;
        }

        if (kind != TypeKind.Class)
            return false;

        var done = LoadClassValue(host, carrier);
        host.EmitPattern(pattern, host.Compilation.GetSpecialType(SpecialType.System_Object), scope);
        host.ILGenerator.MarkLabel(done);
        return true;
    }

    internal static MethodSymbol Getter(NamedTypeSymbol carrier, string name)
    {
        MethodSymbol? getter = null;
        foreach (var member in carrier.GetMembers(name))
        {
            if (member is not PropertySymbol { GetMethod: { } candidate })
                continue;
            getter ??= candidate;
            if (SymbolEqualityComparer.Default.Equals(candidate.ContainingType, carrier))
            {
                getter = candidate;
                break;
            }
        }

        return getter ?? throw new InvalidOperationException($"Missing union {name} getter.");
    }

    internal static ILLabel LoadClassValue(Generator host, NamedTypeSymbol carrier, bool nullMatches = false)
    {
        var il = host.ILGenerator;
        var present = il.DefineLabel();
        var done = il.DefineLabel();
        il.Emit(OpCodes.Dup);
        il.Emit(OpCodes.Brtrue, present);
        il.Emit(OpCodes.Pop);
        il.Emit(nullMatches ? OpCodes.Ldc_I4_1 : OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(present);
        il.Emit(OpCodes.Callvirt, host.GetMethodInfo(Getter(carrier, "Value")));
        return done;
    }

    private static IILocal Extract(Generator host, TypeSymbol owner, TypeSymbol memberType, MethodSymbol extractor,
        TypeSymbol inputType, IILocal? existingLocal, ILLabel failed)
    {
        var carrier = Generator.InstantiateType(host.ResolveClrType(owner));
        var method = RuntimeCarrierProjection.CloseMethod(carrier, host.GetMethodInfo(extractor));
        var projected = host.MethodGenerator.TypeGenerator.CodeGen.UsesTargetMetadata
            ? null
            : RuntimeCarrierProjection.TryGetOutLocalElementType(method);
        var payload = projected ?? Generator.InstantiateType(host.ResolveClrType(memberType));
        return ExtractResolved(host, carrier, payload, method, owner, inputType, existingLocal, failed);
    }

    private static IILocal ExtractResolved(Generator host, Type carrier, Type payload, MethodInfo method,
        TypeSymbol owner, TypeSymbol inputType, IILocal? existingLocal, ILLabel failed)
    {
        var il = host.ILGenerator;
        var isStruct = carrier.IsValueType;

        if (isStruct && inputType.TypeKind != TypeKind.Error &&
            (ReferenceEquals(inputType, owner) || ExpressionGenerator.ClrTypesMatch(Generator.InstantiateType(host.ResolveClrType(inputType)), carrier)))
        {
            var receiver = existingLocal ?? il.DeclareLocal(carrier);
            if (existingLocal is null)
                il.Emit(OpCodes.Stloc, receiver);
            else
                il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Ldloca, receiver);
        }
        else
        {
            if (inputType.TypeKind != TypeKind.Error && ExpressionGenerator.RequiresValueTypeHandling(inputType))
                il.Emit(OpCodes.Box, host.ResolveClrType(inputType));

            var present = il.DefineLabel();
            il.Emit(OpCodes.Isinst, carrier);
            il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Brtrue, present);
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Br, failed);
            il.MarkLabel(present);

            // A reference receiver is already on the stack. A boxed struct needs
            // its own typed copy, since the input local can have wider storage.
            if (isStruct)
            {
                var copy = il.DeclareLocal(carrier);
                il.Emit(OpCodes.Unbox_Any, carrier);
                il.Emit(OpCodes.Stloc, copy);
                il.Emit(OpCodes.Ldloca, copy);
            }
        }

        var value = il.DeclareLocal(payload);
        il.Emit(OpCodes.Ldloca, value);
        il.Emit(isStruct ? OpCodes.Call : OpCodes.Callvirt, method);
        il.Emit(OpCodes.Brfalse, failed);
        return value;
    }

    private static void Complete(IILBuilder il, ILLabel failed)
    {
        var done = il.DefineLabel();
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(failed);
        il.Emit(OpCodes.Ldc_I4_0);
        il.MarkLabel(done);
    }
}
