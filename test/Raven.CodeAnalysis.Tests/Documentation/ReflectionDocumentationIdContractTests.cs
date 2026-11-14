using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "DotNet")]
public sealed class ReflectionDocumentationIdContractTests
{
    private static readonly Type FixtureType = typeof(Fixture<>);
    private static string Owner => FixtureType.FullName!.Replace('+', '.');

    [Fact]
    public void TypeIdsPreserveDeclarationArityAndNestedOwnership()
    {
        Assert.Equal("T:System.Collections.Generic.Dictionary`2", DocumentationCommentIdBuilder.GetTypeMemberId(typeof(Dictionary<,>)));
        Assert.Equal("T:" + Owner, DocumentationCommentIdBuilder.GetTypeMemberId(FixtureType));
        Assert.Equal("T:" + Owner + ".Nested`1", DocumentationCommentIdBuilder.GetTypeMemberId(typeof(Fixture<>.Nested<>)));
    }

    [Fact]
    public void ConstructorIdsUseClrDocumentationNames()
    {
        Assert.Equal("M:" + Owner + ".#ctor", DocumentationCommentIdBuilder.GetMethodMemberId(FixtureType.GetConstructor(Type.EmptyTypes)!));
        Assert.Equal("M:" + Owner + ".#cctor", DocumentationCommentIdBuilder.GetMethodMemberId(FixtureType.TypeInitializer!));
    }

    [Fact]
    public void GenericMethodsFormatTypeAndMethodParametersArraysAndByRefs()
    {
        var method = FixtureType.GetMethod(nameof(Fixture<int>.Map))!;
        Assert.Equal("M:" + Owner + ".Map``1(`0,``0,System.Int32@,System.String[0:,0:],System.Int32[])",
            DocumentationCommentIdBuilder.GetMethodMemberId(method));
    }

    [Fact]
    public void ConstructedGenericParametersUseBraces()
    {
        Assert.Equal("M:" + Owner + ".Generic(System.Collections.Generic.List{System.Int32})",
            DocumentationCommentIdBuilder.GetMethodMemberId(FixtureType.GetMethod(nameof(Fixture<int>.Generic))!));
    }

    [Fact]
    public void IndexerFieldAndEventIdsUseTheirOwnCategories()
    {
        Assert.Equal("P:" + Owner + ".Item(System.Int32)", DocumentationCommentIdBuilder.GetPropertyMemberId(FixtureType.GetProperty("Item")!));
        Assert.Equal("F:" + Owner + ".Value", DocumentationCommentIdBuilder.GetFieldMemberId(FixtureType.GetField("Value")!));
        Assert.Equal("E:" + Owner + ".Changed", DocumentationCommentIdBuilder.GetEventMemberId(FixtureType.GetEvent("Changed")!));
    }

    [Fact]
    public void ExplicitInterfaceNamesUseHashSeparators()
    {
        var method = FixtureType.GetMethod("System.IDisposable.Dispose", BindingFlags.NonPublic | BindingFlags.Instance)!;
        Assert.Equal("M:" + Owner + ".System#IDisposable#Dispose", DocumentationCommentIdBuilder.GetMethodMemberId(method));
    }

    [Fact]
    public void ConversionIdIncludesReturnType()
    {
        var method = typeof(ConversionFixture).GetMethod("op_Implicit")!;
        var owner = typeof(ConversionFixture).FullName!.Replace('+', '.');
        Assert.Equal("M:" + owner + ".op_Implicit(" + owner + ")~System.Int32", DocumentationCommentIdBuilder.GetMethodMemberId(method));
    }

    [Fact]
    public void PointerByRefAndMultidimensionalMetadataParametersKeepTheirShape()
    {
        var assembly = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("DocumentationPointerFixture"), AssemblyBuilderAccess.Run);
        var type = assembly.DefineDynamicModule("main").DefineType("Documentation.PointerFixture", TypeAttributes.Public | TypeAttributes.Abstract);
        type.DefineMethod("Pass", MethodAttributes.Public | MethodAttributes.Virtual | MethodAttributes.Abstract,
            typeof(void), [typeof(int).MakePointerType(), typeof(int).MakeByRefType(), typeof(int).MakeArrayType(3)]);
        var method = type.CreateType()!.GetMethod("Pass")!;
        Assert.Equal("M:Documentation.PointerFixture.Pass(System.Int32*,System.Int32@,System.Int32[0:,0:,0:])",
            DocumentationCommentIdBuilder.GetMethodMemberId(method));
    }

    [Fact]
    public void OwnerlessMethodHasNoMemberId()
    {
        var method = new DynamicMethod("Ownerless", typeof(void), Type.EmptyTypes);
        Assert.Equal(string.Empty, DocumentationCommentIdBuilder.GetMethodMemberId(method));
    }

    private sealed class Fixture<T> : IDisposable
    {
        static Fixture() { }
        public Fixture() { }
        public T Value = default!;
        public T this[int index] => default!;
        public event Action Changed { add { } remove { } }
        public static U Map<U>(T input, U value, ref int count, string[,] grid, int[] items) => value;
        public void Generic(List<int> values) { }
        void IDisposable.Dispose() { }
        public sealed class Nested<U> { }
    }

    private sealed class ConversionFixture
    {
        public static implicit operator int(ConversionFixture value) => 1;
    }
}
