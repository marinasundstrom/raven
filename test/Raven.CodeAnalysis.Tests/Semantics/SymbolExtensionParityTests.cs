using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "DotNet")]
public sealed class SymbolExtensionParityTests
{
    [Fact]
    public void DotNet_ResolveMembersIsCallableOnTypeSymbol()
    {
        var compilation = Compilation.Create("MemberLookup", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        TypeSymbol type = compilation.GetSpecialType(SpecialType.System_String);

        var member = Assert.Single(type.ResolveMembers("Length"));

        Assert.Equal("Length", member.Name);
        Assert.Empty(type.ResolveMembers("MissingMember"));
    }
}
