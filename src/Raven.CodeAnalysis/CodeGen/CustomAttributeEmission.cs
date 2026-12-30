using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class CustomAttributeEmission
{
    internal static void Apply(CodeGenerator generator, ImmutableArray<AttributeData> attributes, Action<CustomAttributeBuilder> apply)
    {
        if (attributes.IsDefaultOrEmpty)
            return;

        foreach (var attribute in attributes)
        {
            var builder = Create(generator, attribute);
            if (builder is not null)
                apply(builder);
        }
    }

    private static CustomAttributeBuilder? Create(CodeGenerator generator, AttributeData? attribute)
    {
        if (attribute is null)
            return null;

        if (ConditionalAttributeFacts.IsAttributeOmitted(attribute))
            return null;

        var constructor = ResolveConstructor(generator, attribute.AttributeClass, attribute.AttributeConstructor);
        if (constructor is null)
            return null;

        var parameters = attribute.AttributeConstructor.Parameters;
        var args = attribute.ConstructorArguments.IsEmpty ? Array.Empty<object?>() : new object?[attribute.ConstructorArguments.Length];

        for (var i = 0; i < attribute.ConstructorArguments.Length; i++)
        {
            var parameterType = i < parameters.Length ? parameters[i].Type : null;
            var parameterClrType = parameterType is not null ? generator.RuntimeSymbolResolver.GetType(parameterType, usage: RuntimeTypeUsage.CustomAttribute) : null;
            args[i] = GetAttributeValue(generator, attribute.ConstructorArguments[i], parameterClrType, parameterType);
        }

        if (attribute.NamedArguments.IsDefaultOrEmpty)
            return new CustomAttributeBuilder(constructor, args);

        var attributeType = constructor.DeclaringType ?? generator.RuntimeSymbolResolver.GetType(attribute.AttributeClass, usage: RuntimeTypeUsage.CustomAttribute);

        List<PropertyInfo>? properties = null;
        List<object?>? propertyValues = null;
        List<FieldInfo>? fields = null;
        List<object?>? fieldValues = null;

        foreach (var (name, value) in attribute.NamedArguments)
        {
            var property = TryResolveSourceAttributeNamedArgument(generator, attribute.AttributeClass, name, out var sourceMember) &&
                           sourceMember is PropertyInfo sourceProperty
                ? sourceProperty
                : GetAttributeProperty(attributeType, name);
            if (property is not null)
            {
                properties ??= new List<PropertyInfo>();
                propertyValues ??= new List<object?>();
                properties.Add(property);
                propertyValues.Add(GetAttributeValue(generator, value, property.PropertyType, value.Type));
                continue;
            }

            var field = sourceMember as FieldInfo ?? GetAttributeField(attributeType, name);
            if (field is not null)
            {
                fields ??= new List<FieldInfo>();
                fieldValues ??= new List<object?>();
                fields.Add(field);
                fieldValues.Add(GetAttributeValue(generator, value, field.FieldType, value.Type));
            }
        }

        return new CustomAttributeBuilder(
            constructor,
            args,
            properties is not null ? properties.ToArray() : Array.Empty<PropertyInfo>(),
            propertyValues is not null ? propertyValues.ToArray() : Array.Empty<object?>(),
            fields is not null ? fields.ToArray() : Array.Empty<FieldInfo>(),
            fieldValues is not null ? fieldValues.ToArray() : Array.Empty<object?>());
    }

    private static bool TryResolveSourceAttributeNamedArgument(CodeGenerator generator, NamedTypeSymbol? attributeClass, string name, out MemberInfo memberInfo)
    {
        memberInfo = null!;

        if (attributeClass is null)
            return false;

        foreach (var member in attributeClass.GetMembers(name))
        {
            SourceSymbol? sourceSymbol = member switch
            {
                SourcePropertySymbol property => property,
                SourceFieldSymbol field => field,
                _ => null
            };

            if (sourceSymbol is null)
                continue;

            if (generator.TryGetMemberBuilder(sourceSymbol, out memberInfo))
                return memberInfo is PropertyInfo or FieldInfo;
        }

        return false;
    }

    private static PropertyInfo? GetAttributeProperty(Type attributeType, string name)
    {
        try
        {
            return attributeType.GetProperty(name, BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic);
        }
        catch (NotSupportedException)
        {
            return null;
        }
    }

    private static FieldInfo? GetAttributeField(Type attributeType, string name)
    {
        try
        {
            return attributeType.GetField(name, BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic);
        }
        catch (NotSupportedException)
        {
            return null;
        }
    }

    internal static ConstructorInfo? ResolveConstructor(CodeGenerator generator, NamedTypeSymbol attributeClass, MethodSymbol constructorSymbol)
    {

        if (constructorSymbol is SourceMethodSymbol sourceConstructor)
        {
            if (generator.TryGetMemberBuilder(sourceConstructor, out var existingMember) &&
                existingMember is ConstructorInfo existingCtorInfo)
            {
                return existingCtorInfo;
            }

            if (sourceConstructor.ContainingType is NamedTypeSymbol containingType)
            {
                var typeGenerator = generator.GetOrCreateTypeGenerator(containingType);
                if (typeGenerator.TypeBuilder is null && typeGenerator.Type is null)
                    typeGenerator.DefineTypeBuilder();

                typeGenerator.DefineMemberBuilders();
            }

            if (generator.TryGetMemberBuilder(sourceConstructor, out var sourceMember) &&
                sourceMember is ConstructorInfo sourceCtorInfo)
            {
                return sourceCtorInfo;
            }
        }

        var attributeType = generator.RuntimeSymbolResolver.GetType(attributeClass, usage: RuntimeTypeUsage.CustomAttribute);
        var parameters = constructorSymbol.Parameters;
        var parameterTypes = parameters.IsEmpty ? Type.EmptyTypes : new Type[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
            parameterTypes[i] = generator.RuntimeSymbolResolver.GetType(parameters[i].Type, usage: RuntimeTypeUsage.CustomAttribute);

        return attributeType.GetConstructor(parameterTypes);
    }

    private static object? GetAttributeValue(CodeGenerator generator, TypedConstant constant, Type? targetClrType, TypeSymbol? targetSymbol)
    {
        switch (constant.Kind)
        {
            case TypedConstantKind.Null:
                return null;
            case TypedConstantKind.Type:
                return constant.Value switch
                {
                    TypeSymbol typeSymbol => generator.RuntimeSymbolResolver.GetType(typeSymbol, usage: RuntimeTypeUsage.CustomAttribute),
                    Type type => type,
                    _ => null
                };
            case TypedConstantKind.Array:
                {
                    var values = constant.Values;
                    var arraySymbol = targetSymbol as ArrayTypeSymbol ?? constant.Type as ArrayTypeSymbol;
                    var elementSymbol = arraySymbol?.ElementType;
                    var elementClrType = targetClrType?.GetElementType()
                        ?? (elementSymbol is not null ? generator.RuntimeSymbolResolver.GetType(elementSymbol, usage: RuntimeTypeUsage.CustomAttribute) : typeof(object));

                    var array = Array.CreateInstance(elementClrType, values.IsDefault ? 0 : values.Length);
                    for (var i = 0; i < array.Length; i++)
                    {
                        array.SetValue(GetAttributeValue(generator, values[i], elementClrType, elementSymbol), i);
                    }

                    return array;
                }
            case TypedConstantKind.Enum:
                {
                    if (constant.Value is null)
                        return null;

                    var enumType = targetClrType;
                    if ((enumType is null || enumType == typeof(object)) && constant.Type is NamedTypeSymbol enumSymbol)
                        enumType = generator.RuntimeSymbolResolver.GetType(enumSymbol, usage: RuntimeTypeUsage.CustomAttribute);
                    if (enumType is not null && enumType.IsEnum)
                        return Enum.ToObject(enumType, constant.Value);

                    return constant.Value;
                }
            case TypedConstantKind.Primitive:
                return constant.Value;
            case TypedConstantKind.Error:
            default:
                return null;
        }
    }
}
