using System.Reflection;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class ParameterDefaultMetadataTests
{
    [Fact]
    public void MissingSentinelAndNoneAreOptionalWithoutAConstant()
    {
        Assert.Equal(ParameterAttributes.Optional, AttributesFor(Type.Missing));
        Assert.Equal(ParameterAttributes.Optional, AttributesFor(OptionNoneParameterDefaultValue.Instance));
    }

    [Fact]
    public void NullAndPrimitiveDefaultsHaveConstants()
    {
        var expected = ParameterAttributes.Optional | ParameterAttributes.HasDefault;
        Assert.Equal(expected, AttributesFor(null));
        Assert.Equal(expected, AttributesFor(0));
    }

    [Fact]
    public void RequiredParameterDoesNotReadDefaultValue()
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "required");
        Set(parameter, "get_HasExplicitDefaultValue", false);
        Assert.Equal(ParameterAttributes.None, ParameterDefaultMetadata.Attributes(parameter));
    }

    private static ParameterAttributes AttributesFor(object? value)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "optional");
        Set(parameter, "get_HasExplicitDefaultValue", true);
        Set(parameter, "get_ExplicitDefaultValue", value);
        return ParameterDefaultMetadata.Attributes(parameter);
    }
}
