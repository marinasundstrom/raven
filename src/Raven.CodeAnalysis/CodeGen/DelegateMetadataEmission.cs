using System;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class DelegateMetadataEmission
{
    internal static void Define(TypeGenerator host, NamedTypeSymbol delegateType)
    {
        var builder = host.TypeBuilder ?? throw new InvalidOperationException("Type builder must be defined before creating delegate members.");
        var codeGen = host.CodeGen;
        var constructor = delegateType.Constructors.FirstOrDefault();
        var types = constructor is null
            ? new[] { host.ResolveClrType(codeGen.Compilation.GetSpecialType(SpecialType.System_Object)),
                      host.ResolveClrType(codeGen.Compilation.GetSpecialType(SpecialType.System_IntPtr)) }
            : ParameterTypes(host, constructor);
        var ctor = builder.DefineConstructor(
            MethodAttributes.Public | MethodAttributes.HideBySig | MethodAttributes.RTSpecialName | MethodAttributes.SpecialName,
            CallingConventions.Standard, types);
        ctor.SetImplementationFlags(MethodImplAttributes.Runtime | MethodImplAttributes.Managed);
        if (constructor is not null)
        {
            codeGen.ApplyCustomAttributes(constructor.GetAttributes(), ctor.SetCustomAttribute);
            if (constructor is SourceSymbol source)
                codeGen.AddMemberBuilder(source, ctor);
        }

        if (delegateType.GetDelegateInvokeMethod() is not { } invoke)
            return;

        var method = builder.DefineMethod(invoke.Name,
            MethodAttributes.Public | MethodAttributes.HideBySig | MethodAttributes.NewSlot | MethodAttributes.Virtual,
            host.GetMethodReturnClrType(invoke.ReturnType), ParameterTypes(host, invoke));
        method.SetImplementationFlags(MethodImplAttributes.Runtime | MethodImplAttributes.Managed);
        ParameterMetadataEmission.DefineReturn(codeGen, method, invoke);
        var parameters = invoke.Parameters;
        for (var i = 0; i < parameters.Length; i++)
            ParameterMetadataEmission.Define(codeGen, method, i + 1, parameters[i]);

        codeGen.ApplyCustomAttributes(invoke.GetAttributes(), method.SetCustomAttribute);
        if (invoke is SourceSymbol invokeSource)
            codeGen.AddMemberBuilder(invokeSource, method);
    }

    private static Type[] ParameterTypes(TypeGenerator host, MethodSymbol method)
    {
        var parameters = method.Parameters;
        if (parameters.IsDefaultOrEmpty)
            return Type.EmptyTypes;

        var types = new Type[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
            types[i] = host.GetParameterClrType(parameters[i]);

        return types;
    }
}
