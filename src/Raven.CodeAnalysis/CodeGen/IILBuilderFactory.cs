using System;
using System.Diagnostics.SymbolStore;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

internal interface IILBuilderFactory
{
    IILBuilder Create(MethodGenerator methodGenerator);
}

internal sealed class ReflectionEmitILBuilderFactory : IILBuilderFactory
{
    public static ReflectionEmitILBuilderFactory Instance { get; } = new();

    private ReflectionEmitILBuilderFactory()
    {
    }

    public IILBuilder Create(MethodGenerator methodGenerator)
    {
        var methodBase = methodGenerator.MethodBase;
        var ilGenerator = methodBase switch
        {
            MethodBuilder methodBuilder => methodBuilder.GetILGenerator(),
            ConstructorBuilder constructorBuilder => constructorBuilder.GetILGenerator(),
            _ => throw new InvalidOperationException($"Unsupported method base type: {methodBase?.GetType()}")
        };

        return new ReflectionEmitILBuilder(ilGenerator, methodBase);
    }

}
