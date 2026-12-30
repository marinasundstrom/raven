using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ParameterMetadataEmission
{
    internal static void DefineReturn(CodeGenerator codeGen, MethodBase method, MethodSymbol symbol)
    {
        var builder = DefineSlot(method, 0, ParameterAttributes.Retval, null);
        ApplyType(codeGen, builder, symbol.ReturnType);
        codeGen.ApplyCustomAttributes(symbol.GetReturnTypeAttributes(), builder.SetCustomAttribute);
    }

    internal static ParameterBuilder Define(CodeGenerator codeGen, MethodBase method, int position, ParameterSymbol parameter)
    {
        var direction = parameter.RefKind switch
        {
            RefKind.Out => ParameterAttributes.Out,
            RefKind.In or RefKind.RefReadOnly or RefKind.RefReadOnlyParameter => ParameterAttributes.In,
            _ => ParameterAttributes.None
        };
        var builder = DefineSlot(method, position, direction | ParameterDefaultMetadata.Attributes(parameter), parameter.Name);
        codeGen.ApplyParamsAttribute(parameter, builder.SetCustomAttribute);
        ApplyType(codeGen, builder, parameter.Type);
        if (codeGen.CreatePatternParameterAttribute(parameter) is { } pattern)
            builder.SetCustomAttribute(pattern);

        if (parameter.ScopedKind != ScopedKind.None && parameter.RefKind != RefKind.Out &&
            !(parameter.RefKind == RefKind.Ref && SemanticFacts.MayBeRefLike(parameter.Type)) &&
            codeGen.CreateScopedRefAttributeBuilder() is { } scoped)
            builder.SetCustomAttribute(scoped);

        codeGen.ApplyCustomAttributes(parameter.GetAttributes(), builder.SetCustomAttribute);
        ParameterDefaultMetadata.Apply(codeGen, builder, parameter);
        return builder;
    }

    private static ParameterBuilder DefineSlot(MethodBase method, int position, ParameterAttributes attributes, string? name) =>
        method is MethodBuilder builder
            ? builder.DefineParameter(position, attributes, name)
            : ((ConstructorBuilder)method).DefineParameter(position, attributes, name);

    private static void ApplyType(CodeGenerator codeGen, ParameterBuilder builder, TypeSymbol type)
    {
        codeGen.ApplyNullableAttribute(type, builder.SetCustomAttribute);
        if (codeGen.CreateTupleElementNamesAttribute(type) is { } tupleNames)
            builder.SetCustomAttribute(tupleNames);
        if (codeGen.CreateFixedLengthArrayAttribute(type) is { } fixedLength)
            builder.SetCustomAttribute(fixedLength);
    }
}
