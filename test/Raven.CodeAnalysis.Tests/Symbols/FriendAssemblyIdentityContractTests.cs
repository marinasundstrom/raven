using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class FriendAssemblyIdentityContractTests
{
    [Theory]
    [InlineData("Consumer", true)]
    [InlineData("consumer", true)]
    [InlineData("Other", false)]
    [InlineData("Consumer, Version=1.0.0.0", false)]
    [InlineData("Consumer, Culture=neutral", false)]
    [InlineData("Consumer, PublicKeyToken=null", false)]
    [InlineData("Consumer, Unknown=value", false)]
    [InlineData("", false)]
    public void WeakNamesAcceptOnlySupportedGrantQualifiers(string grant, bool expected)
        => Assert.Equal(expected, FriendAssemblyAccess.Matches(new AssemblyName("Owner"), new AssemblyName("Consumer"), grant));

    [Fact]
    public void QuotedCommasBelongToTheSimpleName()
    {
        var requesting = new AssemblyName { Name = "Consumer, App" };
        Assert.True(FriendAssemblyAccess.Matches(new AssemblyName("Owner"), requesting, "\"Consumer, App\""));
    }

    [Fact]
    public void StrongNamedOwnersRequireTheRequestersFullKey()
    {
        var identity = typeof(object).Assembly.GetName();
        var publicKey = Convert.ToHexString(identity.GetPublicKey()!);
        Assert.False(FriendAssemblyAccess.Matches(identity, identity, identity.Name!));
        Assert.True(FriendAssemblyAccess.Matches(identity, identity, identity.Name + ", PublicKey=" + publicKey));
        Assert.False(FriendAssemblyAccess.Matches(identity, new AssemblyName(identity.Name!), identity.Name + ", PublicKey=" + publicKey));
    }

    [Fact]
    public void ImportedGrantAndMissingGrantUseTheSamePolicy()
    {
        var runtime = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("FriendOwner"), AssemblyBuilderAccess.Run);
        runtime.SetCustomAttribute(new CustomAttributeBuilder(typeof(InternalsVisibleToAttribute).GetConstructor([typeof(string)])!, ["Consumer"]));
        var owner = new PEAssemblySymbol(runtime, []);
        var consumer = MetadataSymbolFixture.Make<AssemblySymbol>(SymbolKind.Assembly, "Consumer");
        var other = MetadataSymbolFixture.Make<AssemblySymbol>(SymbolKind.Assembly, "Other");
        Assert.True(FriendAssemblyAccess.IsGranted(owner, consumer));
        Assert.True(FriendAssemblyAccess.IsGranted(owner, consumer));
        Assert.False(FriendAssemblyAccess.IsGranted(owner, other));
    }
}
