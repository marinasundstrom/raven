using Accessors = Raven.CodeAnalysis.SymbolExtensions;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "DotNet")]
public sealed class ExtensionGetterTests
{
    [Fact]
    public void DotNet_SymbolExtensionGettersAcceptNamedStaticCalls()
    {
        var compilation = Compilation.Create("Getters", [],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var type = compilation.GetSpecialType(SpecialType.System_String);
        var property = Assert.Single(type.GetMembers("Length").OfType<PropertySymbol>());
        var method = Assert.Single(type.GetMembers("Substring").OfType<MethodSymbol>(), m => m.Parameters.Length == 1);
        var parameter = Assert.Single(method.Parameters);

        Assert.Equal(method.ExtensionMemberKind, Accessors.get_ExtensionMemberKind(method: method));
        Assert.Equal(method.IsInstanceExtensionMember, Accessors.get_IsInstanceExtensionMember(method: method));
        Assert.Equal(method.IsStaticExtensionMember, Accessors.get_IsStaticExtensionMember(method: method));
        Assert.Equal(property.ExtensionMemberKind, Accessors.get_ExtensionMemberKind(property: property));
        Assert.Equal(property.IsExtensionProperty, Accessors.get_IsExtensionProperty(property: property));
        Assert.Equal(property.IsInstanceExtensionMember, Accessors.get_IsInstanceExtensionMember(property: property));
        Assert.Equal(property.IsStaticExtensionMember, Accessors.get_IsStaticExtensionMember(property: property));
        Assert.Equal(type.HasStaticExtensionMembers, Accessors.get_HasStaticExtensionMembers(type: type));
        Assert.True(Accessors.get_IsByRef(refKind: RefKind.Ref));
        Assert.Equal(parameter.IsByRefParameter, Accessors.get_IsByRefParameter(parameter: parameter));
    }
}
