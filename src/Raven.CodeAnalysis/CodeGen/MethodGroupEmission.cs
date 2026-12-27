using System;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class MethodGroupEmission
{
    private static int s_bridgeOrdinal;

    internal static void EmitCreation(ExpressionGenerator host, BoundDelegateCreationExpression creation)
    {
        var method = creation.Method ?? throw new InvalidOperationException("Delegate creation requires a resolved target method.");
        if (creation.DelegateType is not NamedTypeSymbol type)
            throw new InvalidOperationException("Delegate creation requires a delegate type.");
        Emit(host, creation.Receiver, method, type);
    }

    internal static void EmitGroup(ExpressionGenerator host, BoundMethodGroupExpression group)
    {
        if (group.SelectedMethod is not { } method || group.DelegateType is not NamedTypeSymbol { TypeKind: TypeKind.Delegate } type)
        {
            host.EmitDefaultValue(group.MethodGroupType);
            return;
        }

        Emit(host, group.Receiver, method, type);
    }

    private static void Emit(ExpressionGenerator host, BoundExpression? receiver, MethodSymbol method, NamedTypeSymbol type)
    {
        var codeGen = host.MethodGenerator.TypeGenerator.CodeGen;
        if (type is SynthesizedDelegateTypeSymbol synthesized)
            codeGen.GetTypeBuilder(synthesized);

        var constructor = codeGen.DelegateConstructors.Resolve(host, type, host.ResolveClrType(type));
        var closure = GetClosure(host, method);
        var target = GetCallableMethod(host, method, closure);
        var il = host.ILGenerator;
        if (method.IsStatic)
        {
            var frame = closure?.GetRuntimeType(codeGen);
            if (receiver is null && type.GetDelegateInvokeMethod() is { } invoke && RequiresBridge(host, method, invoke) &&
                host.MethodGenerator.TypeGenerator.TypeBuilder is { } owner)
                target = EmitBridge(host, owner, target, method, invoke, frame);

            if (closure is null)
                il.Emit(OpCodes.Ldnull);
            else
                LambdaEmission.EmitClosure(host, closure, frame!);
            il.Emit(OpCodes.Ldftn, target);
        }
        else
        {
            if (receiver is null)
                throw new InvalidOperationException("Instance delegate creation requires a receiver.");
            host.EmitExpression(receiver);
            if (receiver.Type is { } receiverType && (receiverType is TypeParameterSymbol || receiverType.IsValueType))
                il.Emit(OpCodes.Box, host.ResolveClrType(receiverType));

            if (!BoundReceiverFacts.IsBaseReceiver(receiver) && method.ContainingType is { IsValueType: false } containing &&
                (method.IsVirtual || method.IsAbstract || method.IsOverride || containing.TypeKind == TypeKind.Interface))
            {
                il.Emit(OpCodes.Dup);
                il.Emit(OpCodes.Ldvirtftn, target);
            }
            else
            {
                il.Emit(OpCodes.Ldftn, target);
            }
        }
        il.Emit(OpCodes.Newobj, constructor);
    }

    internal static TypeGenerator.LambdaClosure? GetClosure(Generator host, MethodSymbol method)
    {
        if (!method.IsStatic)
            return null;

        var definition = method.OriginalDefinition as SourceMethodSymbol ?? method.UnderlyingSymbol as SourceMethodSymbol;
        return definition is { HasCaptures: true } && host.MethodGenerator.TypeGenerator.TryGetMethodClosure(definition, out var closure)
            ? closure : null;
    }

    internal static MethodInfo GetCallableMethod(Generator host, MethodSymbol method, TypeGenerator.LambdaClosure? closure)
    {
        var owner = host.MethodGenerator.TypeGenerator;
        if (method.OriginalDefinition is not SourceMethodSymbol definition ||
            definition.DeclaringSyntaxReferences.FirstOrDefault()?.GetSyntax() is not FunctionStatementSyntax ||
            owner.GetMethodGenerator(definition) is not { MethodBase: MethodInfo emitted } generator)
            return host.GetMethodInfo(method);

        if (closure is not null && emitted.DeclaringType == closure.TypeBuilder)
        {
            var frame = closure.GetRuntimeType(owner.CodeGen);
            if (frame != closure.TypeBuilder)
                emitted = TypeBuilder.GetMethod(frame, emitted);
        }
        if (!emitted.IsGenericMethodDefinition)
            return emitted;

        // Lifted parameters precede the local function's own type arguments.
        var lifted = generator.LiftedLexicalParameters;
        var declared = method.TypeArguments;
        var arguments = new Type[lifted.Length + declared.Length];
        for (var i = 0; i < lifted.Length; i++)
            arguments[i] = host.ResolveClrType(lifted[i]);
        for (var i = 0; i < declared.Length; i++)
            arguments[lifted.Length + i] = host.ResolveClrType(declared[i]);
        return emitted.MakeGenericMethod(arguments);
    }

    private static bool RequiresBridge(Generator host, MethodSymbol method, MethodSymbol invoke)
    {
        if (method.Parameters.Length != invoke.Parameters.Length)
            return false;

        for (var i = 0; i < method.Parameters.Length; i++)
        {
            var source = invoke.Parameters[i];
            var target = method.Parameters[i];
            if (source.RefKind != target.RefKind)
                return false;
            if (RefKindFacts.IsByRef(source.RefKind) || SymbolEqualityComparer.Default.Equals(source.Type, target.Type))
                continue;
            return CanBridge(host, source.Type, target.Type);
        }

        if (SymbolEqualityComparer.Default.Equals(method.ReturnType, invoke.ReturnType))
            return false;
        if (invoke.ReturnType.SpecialType == SpecialType.System_Void)
            return method.ReturnType.SpecialType == SpecialType.System_Unit;
        return CanBridge(host, method.ReturnType, invoke.ReturnType);
    }

    private static bool CanBridge(Generator host, TypeSymbol source, TypeSymbol target)
    {
        var conversion = host.Compilation.ClassifyConversion(source, target);
        return conversion.Exists && conversion.IsImplicit && !conversion.IsNumeric && !conversion.IsUserDefined;
    }

    private static MethodInfo EmitBridge(Generator host, TypeBuilder owner, MethodInfo target, MethodSymbol method,
        MethodSymbol invoke, Type? frame)
    {
        var offset = frame is null ? 0 : 1;
        var parameters = invoke.Parameters;
        var types = new Type[parameters.Length + offset];
        if (frame is not null)
            types[0] = frame;
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            var type = host.ResolveClrType(parameter.Type);
            types[i + offset] = RefKindFacts.IsByRef(parameter.RefKind) && !type.IsByRef ? type.MakeByRefType() : type;
        }

        var result = invoke.ReturnType.SpecialType == SpecialType.System_Unit
            ? host.Compilation.GetSpecialType(SpecialType.System_Void) : invoke.ReturnType;
        var name = $"<>__methodGroupBridge{Interlocked.Increment(ref s_bridgeOrdinal)}";
        var bridge = owner.DefineMethod(name, MethodAttributes.Private | MethodAttributes.Static | MethodAttributes.HideBySig,
            CallingConventions.Standard, host.ResolveClrType(result), types);
        if (host.MethodGenerator.TypeGenerator.CodeGen.CreateCompilerGeneratedAttributeBuilder() is { } attribute)
            bridge.SetCustomAttribute(attribute);

        var il = bridge.GetILGenerator();
        if (frame is not null)
            il.Emit(OpCodes.Ldarg_0);
        for (var i = 0; i < parameters.Length; i++)
        {
            il.Emit(OpCodes.Ldarg, i + offset);
            if (!RefKindFacts.IsByRef(parameters[i].RefKind))
                ConvertValue(host, il, parameters[i].Type, method.Parameters[i].Type);
        }
        il.Emit(OpCodes.Call, target);
        if (invoke.ReturnType.SpecialType == SpecialType.System_Void)
        {
            if (method.ReturnType.SpecialType == SpecialType.System_Unit && target.ReturnType.FullName != "System.Void")
                il.Emit(OpCodes.Pop);
        }
        else
        {
            ConvertValue(host, il, method.ReturnType, invoke.ReturnType);
        }
        il.Emit(OpCodes.Ret);
        return bridge;
    }

    private static void ConvertValue(Generator host, ILGenerator il, TypeSymbol source, TypeSymbol target)
    {
        if (SymbolEqualityComparer.Default.Equals(source, target))
            return;

        var conversion = host.Compilation.ClassifyConversion(source, target);
        if (!conversion.Exists || !conversion.IsImplicit)
            throw new InvalidOperationException($"Cannot bridge delegate conversion from '{source}' to '{target}'.");

        var box = conversion.IsBoxing || (source.IsValueType && !target.IsValueType);
        if (box)
            il.Emit(OpCodes.Box, host.ResolveClrType(source));
        if (box || conversion.IsReference)
            il.Emit(OpCodes.Castclass, host.ResolveClrType(target));
    }
}
