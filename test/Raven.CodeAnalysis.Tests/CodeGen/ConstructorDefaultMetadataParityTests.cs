using System.Reflection;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class ConstructorDefaultMetadataParityTests
{
    [Theory]
    [InlineData(typeof(CallableSignature), 2)]
    [InlineData(typeof(EmissionCapabilities), 2)]
    [InlineData(typeof(SourceCallablePlan), 6)]
    [InlineData(typeof(ForIterationInfo), 2)]
    [InlineData(typeof(ReflectionTypeLoader), 1)]
    [InlineData(typeof(SynthesizedNamespaceMembersClassSymbol), 4)]
    public void CompilerConstructorsPreserveOptionalParameterMetadata(Type type, int requiredParameters)
    {
        var parameters = type.GetConstructors(BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)
            .OrderByDescending(constructor => constructor.GetParameters().Length)
            .First().GetParameters();

        Assert.All(parameters.Take(requiredParameters), parameter => Assert.False(parameter.IsOptional));
        Assert.NotEmpty(parameters.Skip(requiredParameters));
        foreach (var parameter in parameters.Skip(requiredParameters))
        {
            Assert.True(parameter.IsOptional, $"{type.Name}.{parameter.Name} must remain optional for .NET callers.");
            Assert.True(parameter.HasDefaultValue, $"{type.Name}.{parameter.Name} must expose its default value.");
            object? expected = parameter.ParameterType == typeof(bool) ? false
                : parameter.ParameterType == typeof(int) ? 0 : null;
            Assert.Equal(expected, parameter.DefaultValue);
        }
    }
}
