using System;
using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.InteropServices;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ParameterDefaultMetadata
{
    private static readonly ConstructorInfo? DefaultAttributeConstructor =
        typeof(DefaultParameterValueAttribute).GetConstructor([typeof(object)]);

    internal static ParameterAttributes Attributes(ParameterSymbol parameter)
    {
        if (!parameter.HasExplicitDefaultValue)
            return ParameterAttributes.None;

        return parameter.ExplicitDefaultValue is OptionNoneParameterDefaultValue
            ? ParameterAttributes.Optional
            : ParameterAttributes.Optional | ParameterAttributes.HasDefault;
    }

    internal static void Apply(CodeGenerator codeGen, ParameterBuilder parameterBuilder, ParameterSymbol parameterSymbol)
    {
        if (parameterBuilder is null)
            throw new ArgumentNullException(nameof(parameterBuilder));
        if (parameterSymbol is null)
            throw new ArgumentNullException(nameof(parameterSymbol));

        if (!parameterSymbol.HasExplicitDefaultValue)
            return;

        var defaultValue = parameterSymbol.ExplicitDefaultValue;

        if (defaultValue is OptionNoneParameterDefaultValue)
        {
            codeGen.ApplyRavenOptionNoneDefaultValueAttribute(
                parameterBuilder.SetCustomAttribute);
            return;
        }

        // Reflection.Emit accepts null for reference/nullable defaults.
        // If the symbol uses Type.Missing / Missing.Value to represent “no default”, don't set a constant.
        if (ReferenceEquals(defaultValue, Type.Missing) || ReferenceEquals(defaultValue, System.Reflection.Missing.Value))
            return;

        parameterBuilder.SetConstant(defaultValue);

        // Some reflection consumers read the attribute instead of the constant.
        if (DefaultAttributeConstructor is { } dpvCtor)
        {
            var dpvAttr = new CustomAttributeBuilder(dpvCtor, new object?[] { defaultValue });
            try
            {
                parameterBuilder.SetCustomAttribute(dpvAttr);
            }
            catch (NotImplementedException)
            {
                // Reflection.Emit can write the parameter constant but cannot encode every
                // primitive through DefaultParameterValueAttribute's object constructor.
            }
        }
    }
}
