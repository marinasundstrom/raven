using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEMethodKindContractTests
{
    private class Parent
    {
        public virtual Parent Copy() => this;
    }

    private sealed class Child : Parent
    {
        public override Child Copy() => this;
    }

    [Theory]
    [InlineData(typeof(Parent), false)]
    [InlineData(typeof(Child), true)]
    public void CovariantReturnIsAnOverrideEvenWhenReflectionReportsANewSlot(Type type, bool expected)
    {
        var info = type.GetMethod("Copy", BindingFlags.Public | BindingFlags.Instance | BindingFlags.DeclaredOnly)!;
        Assert.Equal(expected, PEMethodKind.IsOverride(info));
    }

    [Theory]
    [InlineData(".ctor", MethodKind.Constructor)]
    [InlineData(".cctor", MethodKind.StaticConstructor)]
    [InlineData("Ordinary", MethodKind.Ordinary)]
    [InlineData("op_Addition", MethodKind.UserDefinedOperator)]
    [InlineData("op_Implicit", MethodKind.Conversion)]
    [InlineData("op_Explicit", MethodKind.Conversion)]
    [InlineData("op_CheckedExplicit", MethodKind.Conversion)]
    [InlineData("get_Value", MethodKind.PropertyGet)]
    [InlineData("set_Value", MethodKind.InitOnly)]
    [InlineData("set_Mutable", MethodKind.PropertySet)]
    [InlineData("add_Changed", MethodKind.EventAdd)]
    [InlineData("remove_Changed", MethodKind.EventRemove)]
    public void MetadataSpellingAndInitModifiersDetermineKind(string name, MethodKind expected)
    {
        MethodBase method = name switch
        {
            ".ctor" => typeof(Fixture).GetConstructor(Type.EmptyTypes)!,
            ".cctor" => typeof(Fixture).TypeInitializer!,
            _ => typeof(Fixture).GetMethod(name, BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Static | BindingFlags.Instance)!
        };
        Assert.Equal(expected, PEMethodKind.Classify(method));
    }

    [Fact]
    public void QualifiedExplicitAccessorRetainsExplicitInterfaceKind()
    {
        var method = typeof(Fixture).GetMethods(BindingFlags.Instance | BindingFlags.NonPublic)
            .Single(method => method.Name.EndsWith(".get_Explicit", StringComparison.Ordinal));
        Assert.Equal(MethodKind.ExplicitInterfaceImplementation, PEMethodKind.Classify(method));
    }

    [Fact]
    public void UnrelatedModifierWithSameShortNameDoesNotCreateInitAccessor()
    {
        var assembly = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("ForeignInit_" + Guid.NewGuid().ToString("N")), AssemblyBuilderAccess.RunAndCollect);
        var module = assembly.DefineDynamicModule("Fixture");
        var modifier = module.DefineType("Other.IsExternalInit", TypeAttributes.Public).CreateType()!;
        var type = module.DefineType("Owner", TypeAttributes.Public);
        var setter = type.DefineMethod("set_Value", MethodAttributes.Public | MethodAttributes.SpecialName, CallingConventions.Standard,
            typeof(void), [modifier], null, [typeof(int)], null, null);
        setter.GetILGenerator().Emit(OpCodes.Ret);
        var method = type.CreateType()!.GetMethod("set_Value")!;
        Assert.Equal(MethodKind.PropertySet, PEMethodKind.Classify(method));
    }

    public interface IValue
    {
        int Explicit { get; }
    }

    public sealed class Fixture : IValue
    {
        static Fixture() { }
        public Fixture() { }
        public static void Ordinary() { }
        public int Value { get; init; }
        public int Mutable { get; set; }
        public event Action Changed { add { } remove { } }
        int IValue.Explicit => 0;
        public static Fixture operator +(Fixture left, Fixture right) => left;
        public static implicit operator Fixture(int value) => new();
        public static explicit operator int(Fixture value) => 0;
        public static explicit operator checked int(Fixture value) => 0;
    }
}
