using System.Reflection;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class FrameworkProjectionSignatureContractTests
{
    [Theory]
    [InlineData(typeof(int), "System.Int32")]
    [InlineData(typeof(void), "System.Void")]
    [InlineData(typeof(int[]), "System.Int32[]")]
    [InlineData(typeof(int[,]), "System.Int32[,]")]
    [InlineData(typeof(int[][]), "System.Int32[][]")]
    [InlineData(typeof(Dictionary<string, int[]>), "System.Collections.Generic.Dictionary<System.String, System.Int32[]>")]
    [InlineData(typeof(Nullable<int>), "System.Nullable<System.Int32>")]
    public void TypeNamesPreserveSignatureShape(Type type, string expected)
        => Assert.Equal(expected, FrameworkProjectionSignatures.GetTypeName(type));

    [Fact]
    public void ByRefTypeUsesElementNameAndNonVectorArrayRetainsRankMarker()
    {
        Assert.Equal("System.Int32", FrameworkProjectionSignatures.GetTypeName(typeof(int).MakeByRefType()));
        Assert.Equal("System.Int32[*]", FrameworkProjectionSignatures.GetTypeName(typeof(int).MakeArrayType(1)));
        Assert.Equal("System.Int32*", FrameworkProjectionSignatures.GetTypeName(typeof(int).MakePointerType()));
    }

    [Fact]
    public void NestedGenericTypeRetainsBothDeclaringAndNestedNames()
    {
        var prefix = typeof(FrameworkProjectionSignatureContractTests).FullName;
        Assert.Equal(prefix + "+Outer<System.Int32>+Inner<System.String>",
            FrameworkProjectionSignatures.GetTypeName(typeof(Outer<int>.Inner<string>)));
        Assert.Equal(prefix + "+Outer<System.Int32>+Leaf",
            FrameworkProjectionSignatures.GetTypeName(typeof(Outer<int>.Leaf)));
        Assert.Equal("T", FrameworkProjectionSignatures.GetTypeName(typeof(Outer<>).GetGenericArguments()[0]));
    }

    [Fact]
    public void ParameterModifiersAndOptionalOwnerMatchCatalogFormat()
    {
        var method = typeof(FrameworkProjectionSignatureContractTests).GetMethod(nameof(Parameters), BindingFlags.Static | BindingFlags.NonPublic)!;
        var suffix = "Parameters(out System.Int32, in System.String, ref System.Boolean, System.Double)";
        Assert.Equal("System.Int32 " + suffix, FrameworkProjectionSignatures.GetSignature(method, false));
        Assert.Equal("System.Int32 " + GetType().FullName + "." + suffix, FrameworkProjectionSignatures.GetSignature(method, true));
    }

    [Fact]
    public void ConstructorAndGenericParameterSignaturesAreStable()
    {
        var constructor = typeof(object).GetConstructor(Type.EmptyTypes)!;
        Assert.Equal("System.Void System.Object..ctor()", FrameworkProjectionSignatures.GetSignature(constructor, true));
        var method = typeof(FrameworkProjectionSignatureContractTests).GetMethod(nameof(Identity), BindingFlags.Static | BindingFlags.NonPublic)!;
        Assert.Equal("T Identity(T)", FrameworkProjectionSignatures.GetSignature(method, false));
    }

    private static int Parameters(out int output, in string input, ref bool flag, double value) { output = 0; return 0; }
    private static T Identity<T>(T value) => value;
    private class Outer<T>
    {
        public class Inner<U> { }
        public class Leaf { }
    }
}
