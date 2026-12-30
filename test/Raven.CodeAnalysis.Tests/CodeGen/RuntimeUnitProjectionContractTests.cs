using System.Runtime.Loader;

using Mono.Cecil;
using Mono.Cecil.Cil;

using Raven.CodeAnalysis.CodeGen;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class RuntimeUnitProjectionContractTests
{
    private static AssemblyNameReference Core => AssemblyNameReference.Parse(typeof(ValueTuple).Assembly.FullName!);
    private static RuntimeUnitContract Contract => new(Core.Name, "System.ValueTuple");

    [Fact]
    public void MissingContractLeavesMetadataUnchanged()
    {
        using var assembly = Create(out var module, out var unit, out var holder);
        var field = new FieldDefinition("Stored", FieldAttributes.Public, unit);
        holder.Fields.Add(field);
        var references = module.AssemblyReferences.ToArray();
        RuntimeUnitProjection.Apply(module, null, Core);
        Assert.Same(unit, field.FieldType);
        Assert.Same(unit, module.GetType("System.Unit"));
        Assert.Equal(references, module.AssemblyReferences.ToArray());
    }

    [Fact]
    public void SignaturesPreserveVoidReturnsAndPointerShapesWhileProjectingStorage()
    {
        using var assembly = Create(out var module, out var unit, out var holder);
        var scope = module.AssemblyReferences.Single(reference => reference.FullName == Core.FullName);
        var generic = new GenericInstanceType(module.ImportReference(typeof(List<>)));
        generic.GenericArguments.Add(unit);
        var array = new ArrayType(unit, 2);
        array.Dimensions[0] = new ArrayDimension(2, 4);
        array.Dimensions[1] = new ArrayDimension(-1, 3);
        TypeReference[] shapes = [unit, module.TypeSystem.Void, generic, new ArrayType(unit), array,
            new ByReferenceType(unit), new PointerType(unit), new PointerType(module.TypeSystem.Void),
            new RequiredModifierType(module.TypeSystem.Int32, unit), new OptionalModifierType(module.TypeSystem.Int32, unit)];
        for (var i = 0; i < shapes.Length; i++) holder.Fields.Add(new FieldDefinition("Field" + i, FieldAttributes.Public, shapes[i]));
        var method = new MethodDefinition("Notify", MethodAttributes.Public | MethodAttributes.Abstract | MethodAttributes.Virtual, module.TypeSystem.Void);
        method.Parameters.Add(new ParameterDefinition(unit));
        holder.Methods.Add(method);
        holder.Properties.Add(new PropertyDefinition("Value", PropertyAttributes.None, unit));
        RuntimeUnitProjection.Apply(module, Contract, Core);
        Assert.Null(module.GetType("System.Unit"));
        Assert.Same(scope, holder.Fields[0].FieldType.Scope);
        Assert.Equal("System.ValueTuple", holder.Fields[0].FieldType.FullName);
        Assert.Equal("System.ValueTuple", holder.Fields[1].FieldType.FullName);
        Assert.Equal("System.ValueTuple", ((GenericInstanceType)holder.Fields[2].FieldType).GenericArguments.Single().FullName);
        Assert.True(((ArrayType)holder.Fields[3].FieldType).IsVector);
        var projectedArray = Assert.IsType<ArrayType>(holder.Fields[4].FieldType);
        Assert.Equal(2, projectedArray.Rank);
        Assert.Equal(2, projectedArray.Dimensions[0].LowerBound);
        Assert.Equal(4, projectedArray.Dimensions[0].UpperBound);
        Assert.Equal(-1, projectedArray.Dimensions[1].LowerBound);
        Assert.Equal(3, projectedArray.Dimensions[1].UpperBound);
        foreach (var field in holder.Fields.Skip(3).Where(field => field.Name != "Field7"))
            Assert.Equal("System.ValueTuple", ((TypeSpecification)field.FieldType).ElementType.FullName);
        Assert.Equal(MetadataType.Void, ((PointerType)holder.Fields[7].FieldType).ElementType.MetadataType);
        Assert.Equal(MetadataType.Void, method.ReturnType.MetadataType);
        Assert.Equal("System.ValueTuple", method.Parameters[0].ParameterType.FullName);
        Assert.Equal("System.ValueTuple", holder.Properties[0].PropertyType.FullName);
        Assert.Single(module.AssemblyReferences.Where(reference => reference.FullName == scope.FullName));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PinnedLocalRetainsPinningWhenItsUnitElementIsProjected(bool semanticProxy)
    {
        using var assembly = Create(out var module, out var unit, out var holder);
        var method = new MethodDefinition("Locals", MethodAttributes.Public | MethodAttributes.Static, module.TypeSystem.Void);
        holder.Methods.Add(method);
        method.Body.Instructions.Add(Instruction.Create(OpCodes.Ret));
        TypeReference element = semanticProxy ? new TypeReference("System", "ValueTuple", module, module, true) : unit;
        method.Body.Variables.Add(new VariableDefinition(new PinnedType(element)));
        RuntimeUnitProjection.Apply(module, Contract, Core);
        var pinned = Assert.IsType<PinnedType>(method.Body.Variables.Single().VariableType);
        Assert.Equal("System.ValueTuple", pinned.ElementType.FullName);
        Assert.Equal(Core.FullName, ((AssemblyNameReference)pinned.ElementType.Scope).FullName);
        using var image = new MemoryStream();
        assembly.Write(image);
        image.Position = 0;
        using var roundTrip = AssemblyDefinition.ReadAssembly(image);
        var stored = roundTrip.MainModule.GetType("Fixture.Holder").Methods.Single().Body.Variables.Single();
        Assert.Equal("System.ValueTuple", Assert.IsType<PinnedType>(stored.VariableType).ElementType.FullName);
    }

    [Fact]
    public void EventAndIndexerSignaturesUseTheSelectedUnitRepresentation()
    {
        using var assembly = Create(out var module, out var unit, out var holder);
        var handler = new GenericInstanceType(module.ImportReference(typeof(Action<>)));
        handler.GenericArguments.Add(unit);
        MethodDefinition Accessor(string name, TypeReference result, TypeReference parameter)
        {
            var method = new MethodDefinition(name, MethodAttributes.Public | MethodAttributes.Virtual | MethodAttributes.Abstract | MethodAttributes.SpecialName, result);
            method.Parameters.Add(new ParameterDefinition(parameter));
            holder.Methods.Add(method);
            return method;
        }
        var changed = new EventDefinition("Changed", EventAttributes.None, handler)
        {
            AddMethod = Accessor("add_Changed", module.TypeSystem.Void, handler),
            RemoveMethod = Accessor("remove_Changed", module.TypeSystem.Void, handler)
        };
        holder.Events.Add(changed);
        holder.Properties.Add(new PropertyDefinition("Item", PropertyAttributes.None, unit)
        {
            GetMethod = Accessor("get_Item", unit, unit)
        });
        RuntimeUnitProjection.Apply(module, Contract, Core);
        Assert.Equal("System.ValueTuple", Assert.IsType<GenericInstanceType>(changed.EventType).GenericArguments.Single().FullName);
        Assert.Equal("System.ValueTuple", holder.Properties.Single().Parameters.Single().ParameterType.FullName);
        using var image = new MemoryStream();
        assembly.Write(image);
        image.Position = 0;
        using var roundTrip = AssemblyDefinition.ReadAssembly(image);
        var stored = roundTrip.MainModule.GetType("Fixture.Holder");
        Assert.Equal("System.ValueTuple", Assert.IsType<GenericInstanceType>(stored.Events.Single().EventType).GenericArguments.Single().FullName);
        Assert.Equal("System.ValueTuple", stored.Properties.Single().Parameters.Single().ParameterType.FullName);
    }

    [Fact]
    public void ExternalUnitNameAndLocallyDeclaredTargetRemainDistinct()
    {
        using var assembly = Create(out var module, out _, out var holder);
        var external = new TypeReference("System", "Unit", module, new AssemblyNameReference("External", new Version(1, 0, 0, 0)), true);
        var localTarget = new TypeDefinition("System", "ValueTuple", TypeAttributes.Public | TypeAttributes.Sealed, module.ImportReference(typeof(ValueType)));
        module.Types.Add(localTarget);
        holder.Fields.Add(new FieldDefinition("External", FieldAttributes.Public, external));
        holder.Fields.Add(new FieldDefinition("LocalTarget", FieldAttributes.Public, localTarget));
        RuntimeUnitProjection.Apply(module, Contract, Core);
        Assert.Same(external, holder.Fields[0].FieldType);
        Assert.Same(localTarget, holder.Fields[1].FieldType);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void StatefulOrInitializedIntermediateUnitIsRejected(bool initializer)
    {
        using var assembly = Create(out var module, out var unit, out _);
        if (initializer)
            unit.Methods.Add(new MethodDefinition(".cctor", MethodAttributes.Static | MethodAttributes.SpecialName | MethodAttributes.RTSpecialName, module.TypeSystem.Void));
        else
            unit.Fields.Add(new FieldDefinition("Payload", FieldAttributes.Public, module.TypeSystem.Int32));
        Assert.Contains("empty value", Assert.Throws<InvalidOperationException>(() => RuntimeUnitProjection.Apply(module, Contract, Core)).Message);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MaterializedUnitValuesPreserveBranchBehaviorAndSelectedRuntimeType(bool takeLongPath)
    {
        using var assembly = Create(out var module, out var unit, out var holder);
        var value = new FieldDefinition("Value", FieldAttributes.Public | FieldAttributes.Static | FieldAttributes.InitOnly, unit);
        unit.Fields.Add(value);
        var run = new MethodDefinition("Run", MethodAttributes.Public | MethodAttributes.Static, module.TypeSystem.Int32);
        run.Parameters.Add(new ParameterDefinition(module.TypeSystem.Boolean));
        holder.Methods.Add(run);
        var il = run.Body.GetILProcessor();
        var skipped = Instruction.Create(OpCodes.Ldc_I4_7);
        il.Append(Instruction.Create(OpCodes.Ldarg_0));
        il.Append(Instruction.Create(OpCodes.Brfalse_S, skipped));
        for (var i = 0; i < 18; i++)
        {
            il.Append(Instruction.Create(OpCodes.Ldsfld, value));
            il.Append(Instruction.Create(OpCodes.Pop));
        }
        il.Append(Instruction.Create(OpCodes.Ldc_I4, 41));
        il.Append(Instruction.Create(OpCodes.Ret));
        il.Append(skipped);
        il.Append(Instruction.Create(OpCodes.Ret));
        var get = new MethodDefinition("Get", MethodAttributes.Public | MethodAttributes.Static, unit);
        holder.Methods.Add(get);
        get.Body.Instructions.Add(Instruction.Create(OpCodes.Ldsfld, value));
        get.Body.Instructions.Add(Instruction.Create(OpCodes.Ret));
        RuntimeUnitProjection.Apply(module, Contract, Core);
        using var image = new MemoryStream();
        assembly.Write(image);
        image.Position = 0;
        var context = new AssemblyLoadContext("UnitProjection-" + Guid.NewGuid(), isCollectible: true);
        try
        {
            var loaded = context.LoadFromStream(image);
            var type = loaded.GetType("Fixture.Holder")!;
            Assert.Equal(takeLongPath ? 41 : 7, type.GetMethod("Run")!.Invoke(null, [takeLongPath]));
            Assert.IsType<ValueTuple>(type.GetMethod("Get")!.Invoke(null, null));
            Assert.Null(loaded.GetType("System.Unit"));
        }
        finally { context.Unload(); }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void IntermediateImplementationMembersCannotEscapeToTargetApi(bool methodCall)
    {
        using var assembly = Create(out var module, out var unit, out var holder);
        var caller = new MethodDefinition("Caller", MethodAttributes.Public | MethodAttributes.Static, module.TypeSystem.Void);
        holder.Methods.Add(caller);
        if (methodCall)
        {
            var helper = new MethodReference("Helper", module.TypeSystem.Void, unit);
            caller.Body.Instructions.Add(Instruction.Create(OpCodes.Call, helper));
        }
        else
        {
            var other = new FieldDefinition("Other", FieldAttributes.Public | FieldAttributes.Static | FieldAttributes.InitOnly, unit);
            unit.Fields.Add(other);
            caller.Body.Instructions.Add(Instruction.Create(OpCodes.Ldsfld, other));
        }
        Assert.Throws<InvalidOperationException>(() => RuntimeUnitProjection.Apply(module, Contract, Core));
    }

    private static AssemblyDefinition Create(out ModuleDefinition module, out TypeDefinition unit, out TypeDefinition holder)
    {
        var assembly = AssemblyDefinition.CreateAssembly(new AssemblyNameDefinition("UnitProjection", new Version(1, 0, 0, 0)), "UnitProjection", ModuleKind.Dll);
        module = assembly.MainModule;
        unit = new TypeDefinition("System", "Unit", TypeAttributes.Public | TypeAttributes.Sealed | TypeAttributes.SequentialLayout, module.ImportReference(typeof(ValueType)));
        module.Types.Add(unit);
        holder = new TypeDefinition("Fixture", "Holder", TypeAttributes.Public | TypeAttributes.Abstract, module.TypeSystem.Object);
        module.Types.Add(holder);
        return assembly;
    }
}
