using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEExplicitInterfaceNameContractTests
{
    [Theory]
    [InlineData("INumberBase<nuint>", "INumberBase<System.UIntPtr>")]
    [InlineData("I<A<nint[]>,nuint>", "I<A<System.IntPtr[]>,System.UIntPtr>")]
    [InlineData("I<System.UIntPtr,nint>", "I<System.UIntPtr,System.IntPtr>")]
    [InlineData("nint.I<nuintSuffix,N.nint>", "nint.I<nuintSuffix,N.nint>")]
    public void NormalizesOnlyNativeTypeArguments(string encoded, string expected)
        => Assert.Equal(expected, PEExplicitInterfaceNames.Normalize(encoded));

    [Theory]
    [InlineData(typeof(int), "System.Int32")]
    [InlineData(typeof(string[]), "System.String[]")]
    [InlineData(typeof(int[,,]), "System.Int32[,,]")]
    [InlineData(typeof(Dictionary<string, int[]>), "System.Collections.Generic.Dictionary<System.String,System.Int32[]>")]
    [InlineData(typeof(IEnumerable<>), "System.Collections.Generic.IEnumerable<T>")]
    public void FormatsClrNamesAndActualTypeArguments(Type type, string expected)
        => Assert.Equal(expected, PEExplicitInterfaceNames.Format(type));

    [Fact]
    public void NestedGenericSegmentsConsumeTheirOwnArguments()
    {
        var prefix = typeof(PEExplicitInterfaceNameContractTests).FullName;
        Assert.Equal(prefix + ".Outer<System.Int32>.Inner<System.String>",
            PEExplicitInterfaceNames.Format(typeof(Outer<int>.Inner<string>)));
        Assert.Equal(prefix + ".Outer<System.Int32>.Leaf",
            PEExplicitInterfaceNames.Format(typeof(Outer<int>.Leaf)));
        Assert.Equal(prefix + ".Outer<T>.Inner<U>",
            PEExplicitInterfaceNames.Format(typeof(Outer<>.Inner<>)));
    }

    [Fact]
    public void GenericParametersKeepTheirDeclaredName()
        => Assert.Equal("T", PEExplicitInterfaceNames.Format(typeof(Outer<>).GetGenericArguments()[0]));

    [Fact]
    public void RecursiveArrayRanksAndNonGenericNestedNamesArePreserved()
    {
        Assert.Equal("System.Int32[][,]", PEExplicitInterfaceNames.Format(typeof(int).MakeArrayType().MakeArrayType(2)));
        Assert.Equal(typeof(PEExplicitInterfaceNameContractTests).FullName + ".Plain.Leaf",
            PEExplicitInterfaceNames.Format(typeof(Plain.Leaf)));
    }

    public class Outer<T>
    {
        public class Inner<U> { }
        public class Leaf { }
    }

    public class Plain
    {
        public class Leaf { }
    }
}
