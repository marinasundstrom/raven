using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.CodeGen;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class ILBuilderContractTests
{
    [Fact]
    public void FinalizingLabelsIsIdempotentAndPreservesMarkedBranches()
    {
        var (owner, method, il) = Create(typeof(int));
        var label = il.DefineLabel();
        var unused = il.DefineLabel();
        var local = il.DeclareLocal(typeof(int));
        il.Emit(OpCodes.Ldc_I4, 42);
        il.Emit(OpCodes.Stloc, local);
        il.Emit(OpCodes.Br, label);
        il.Emit(OpCodes.Ldc_I4, 0);
        il.Emit(OpCodes.Stloc, local);
        il.MarkLabel(label);
        il.Emit(OpCodes.Ldloc, local);
        il.Emit(OpCodes.Ret);
        il.MarkAllLabels();
        il.MarkAllLabels();
        Assert.Equal(42, Run(owner));
    }

    [Fact]
    public void ForeignLabelsAndLocalsAreRejectedBeforeEmission()
    {
        var (_, _, first) = Create(typeof(void));
        var (_, _, second) = Create(typeof(void));
        var label = first.DefineLabel();
        second.DefineLabel(); // Same numeric slot must not imply shared ownership.
        var local = first.DeclareLocal(typeof(int));
        second.DeclareLocal(typeof(int));
        Assert.Throws<InvalidOperationException>(() => second.MarkLabel(label));
        Assert.Throws<InvalidOperationException>(() => second.Emit(OpCodes.Br, label));
        Assert.Throws<InvalidOperationException>(() => second.Emit(OpCodes.Ldloc, local));
    }

    [Theory]
    [InlineData("int")]
    [InlineData("long")]
    [InlineData("float")]
    [InlineData("double")]
    [InlineData("string")]
    public void ConstantOperandsPreserveRuntimeValues(string kind)
    {
        var (owner, _, il) = Create(typeof(object));
        object expected;
        switch (kind)
        {
            case "int": expected = 42; il.Emit(OpCodes.Ldc_I4, 42); break;
            case "long": expected = 43L; il.Emit(OpCodes.Ldc_I8, 43L); break;
            case "float": expected = 1.5f; il.Emit(OpCodes.Ldc_R4, 1.5f); break;
            case "double": expected = 2.5; il.Emit(OpCodes.Ldc_R8, 2.5); break;
            default: expected = "raven"; il.Emit(OpCodes.Ldstr, "raven"); break;
        }
        if (expected is not string) il.Emit(OpCodes.Box, expected.GetType());
        il.Emit(OpCodes.Ret);
        Assert.Equal(expected, Run(owner));
    }

    [Fact]
    public void FieldConstructorAndMethodOperandsExecute()
    {
        var (owner, _, il) = Create(typeof(string));
        var field = owner.DefineField("Value", typeof(System.Text.StringBuilder), FieldAttributes.Static | FieldAttributes.Public);
        il.Emit(OpCodes.Ldstr, "raven");
        il.Emit(OpCodes.Newobj, typeof(System.Text.StringBuilder).GetConstructor([typeof(string)])!);
        il.Emit(OpCodes.Stsfld, field);
        il.Emit(OpCodes.Ldsfld, (FieldInfo)field);
        il.Emit(OpCodes.Callvirt, typeof(System.Text.StringBuilder).GetMethod("ToString", Type.EmptyTypes)!);
        il.Emit(OpCodes.Ret);
        Assert.Equal("raven", Run(owner));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void CatchFilterAndFinallyPreserveExecution(bool filter)
    {
        var (owner, _, il) = Create(typeof(int));
        var result = il.DeclareLocal(typeof(int));
        il.BeginExceptionBlock();
        il.Emit(OpCodes.Newobj, typeof(InvalidOperationException).GetConstructor(Type.EmptyTypes)!);
        il.Emit(OpCodes.Throw);
        if (filter)
        {
            il.BeginExceptFilterBlock();
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Ldc_I4, 1);
        }
        il.BeginCatchBlock(filter ? null : typeof(InvalidOperationException));
        il.Emit(OpCodes.Pop);
        il.Emit(OpCodes.Ldc_I4, 6);
        il.Emit(OpCodes.Stloc, result);
        il.BeginFinallyBlock();
        il.Emit(OpCodes.Ldloc, result);
        il.Emit(OpCodes.Ldc_I4, 7);
        il.Emit(OpCodes.Add);
        il.Emit(OpCodes.Stloc, result);
        il.EndExceptionBlock();
        il.Emit(OpCodes.Ldloc, result);
        il.Emit(OpCodes.Ret);
        Assert.Equal(13, Run(owner));
    }

    private static (TypeBuilder Owner, MethodBuilder Method, ReflectionEmitILBuilder IL) Create(Type returnType)
    {
        var module = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("ILContract" + Guid.NewGuid().ToString("N")), AssemblyBuilderAccess.Run).DefineDynamicModule("Main");
        var owner = module.DefineType("Fixture", TypeAttributes.Public);
        var method = owner.DefineMethod("Run", MethodAttributes.Public | MethodAttributes.Static, returnType, Type.EmptyTypes);
        return (owner, method, new ReflectionEmitILBuilder(method.GetILGenerator(), method));
    }

    private static object? Run(TypeBuilder owner) => owner.CreateType()!.GetMethod("Run")!.Invoke(null, null);
}
