using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEAccessibilityContractTests
{
    private const BindingFlags Members = BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static;

    [Theory]
    [InlineData("Public", Accessibility.Public)]
    [InlineData("Family", Accessibility.ProtectedAndProtected)]
    [InlineData("Assembly", Accessibility.Internal)]
    [InlineData("FamilyOrAssembly", Accessibility.ProtectedOrInternal)]
    [InlineData("FamilyAndAssembly", Accessibility.ProtectedAndInternal)]
    [InlineData("Private", Accessibility.Private)]
    public void MethodsFieldsAndNestedTypesRetainVisibility(string name, Accessibility expected)
    {
        var type = typeof(Host);
        Assert.Equal(expected, PEAccessibility.Map(type.GetMethod(name + "Method", Members)));
        Assert.Equal(expected, PEAccessibility.Map(type.GetField(name + "Field", Members)));
        Assert.Equal(expected, PEAccessibility.Map(type.GetNestedType(name + "Type", Members)));
    }

    [Theory]
    [InlineData(nameof(Host.SetterVisible), Accessibility.Public)]
    [InlineData(nameof(Host.GetterVisible), Accessibility.Public)]
    [InlineData(nameof(Host.InternalSetter), Accessibility.Internal)]
    [InlineData(nameof(Host.WiderSetter), Accessibility.ProtectedOrInternal)]
    [InlineData(nameof(Host.ReadOnly), Accessibility.Public)]
    [InlineData(nameof(Host.WriteOnly), Accessibility.Public)]
    public void PropertiesCombineBothAccessors(string name, Accessibility expected)
        => Assert.Equal(expected, PEAccessibility.Map(typeof(Host).GetProperty(name, Members)));

    [Theory]
    [InlineData(MethodAttributes.Private, MethodAttributes.Public, Accessibility.Public)]
    [InlineData(MethodAttributes.Family, MethodAttributes.Assembly, Accessibility.ProtectedOrInternal)]
    [InlineData(MethodAttributes.FamANDAssem, MethodAttributes.Family, Accessibility.ProtectedAndProtected)]
    public void EventVisibilityCombinesAddAndRemove(MethodAttributes add, MethodAttributes remove, Accessibility expected)
    {
        var assembly = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("Access" + Guid.NewGuid().ToString("N")), AssemblyBuilderAccess.RunAndCollect);
        var builder = assembly.DefineDynamicModule("Main").DefineType("Events", TypeAttributes.Public);
        var ev = builder.DefineEvent("Changed", EventAttributes.None, typeof(Action));
        ev.SetAddOnMethod(Accessor(builder, "add_Changed", add));
        ev.SetRemoveOnMethod(Accessor(builder, "remove_Changed", remove));
        var type = builder.CreateType()!;
        Assert.Equal(expected, PEAccessibility.Map(type.GetEvent("Changed", Members)));
    }

    [Fact]
    public void TopLevelTypesConstructorsAndMissingMembersRetainTheirClassification()
    {
        Assert.Equal(Accessibility.Public, PEAccessibility.Map(typeof(string)));
        Assert.Equal(Accessibility.Internal, PEAccessibility.Map(typeof(InternalVisibilityFixture)));
        Assert.Equal(Accessibility.Public, PEAccessibility.Map(typeof(Host).GetConstructor(Type.EmptyTypes)));
        Assert.Equal(Accessibility.NotApplicable, PEAccessibility.Map(null));
    }

    private static MethodBuilder Accessor(TypeBuilder owner, string name, MethodAttributes access)
    {
        var method = owner.DefineMethod(name, access | MethodAttributes.Static | MethodAttributes.SpecialName,
            typeof(void), [typeof(Action)]);
        method.GetILGenerator().Emit(OpCodes.Ret);
        return method;
    }

    public class Host
    {
        public void PublicMethod() { }
        protected void FamilyMethod() { }
        internal void AssemblyMethod() { }
        protected internal void FamilyOrAssemblyMethod() { }
        private protected void FamilyAndAssemblyMethod() { }
        private void PrivateMethod() { }

        public int PublicField;
        protected int FamilyField;
        internal int AssemblyField;
        protected internal int FamilyOrAssemblyField;
        private protected int FamilyAndAssemblyField;
        private int PrivateField;

        public class PublicType { }
        protected class FamilyType { }
        internal class AssemblyType { }
        protected internal class FamilyOrAssemblyType { }
        private protected class FamilyAndAssemblyType { }
        private class PrivateType { }

        public int SetterVisible { private get; set; }
        public int GetterVisible { get; private set; }
        internal int InternalSetter { private get; set; }
        protected internal int WiderSetter { private protected get; set; }
        public int ReadOnly => 0;
        public int WriteOnly { set { } }
    }
}

internal class InternalVisibilityFixture { }
