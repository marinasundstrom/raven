using System;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// Resolve substituted semantic members against this emission's reflection types.
// Builder caches remain on CodeGenerator, never on the semantic symbols.
internal static class SubstitutedMemberCodeGenResolver
{
    private const BindingFlags MemberFlags = BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static;

    private static Type[] GetParameterTypes(ImmutableArray<ParameterSymbol> parameters, CodeGenerator codeGen)
    {
        if (parameters.IsEmpty)
            return Type.EmptyTypes;

        var types = new Type[parameters.Length];
        for (var index = 0; index < parameters.Length; index++)
        {
            var parameter = parameters[index];
            var type = TypeSymbolExtensionsForCodeGen.GetClrType(parameter.Type, codeGen);
            types[index] = RefKindFacts.IsByRef(parameter.RefKind) && !type.IsByRef
                ? type.MakeByRefType()
                : type;
        }

        return types;
    }

    internal static ConstructorInfo GetConstructorInfo(SubstitutedMethodSymbol symbol, CodeGenerator codeGen)
    {
        var original = symbol.OriginalDefinition ?? throw new InvalidOperationException("Missing constructor definition.");
        var constructed = (ConstructedNamedTypeSymbol)symbol.ContainingType!;
        if (original is SourceMethodSymbol cachedSource &&
            codeGen.TryGetMemberBuilder(cachedSource, constructed.GetAllTypeArguments(), out var cachedMember) &&
            cachedMember is ConstructorInfo cachedConstructor)
        {
            return cachedConstructor;
        }

        if (original is PEMethodSymbol peMethod)
        {
            var baseCtor = MethodSymbolCodeGenResolver.GetClrConstructorInfo(peMethod, codeGen);

            if (baseCtor.DeclaringType is { IsGenericType: true })
            {
                var constructedType = ConstructedTypeCodeGenResolver.GetTypeInfo(constructed, codeGen).AsType();

                if (constructedType.GetType().FullName == "System.Reflection.Emit.TypeBuilderInstantiation")
                {
                    var constructedCtor = TypeBuilder.GetConstructor(constructedType, baseCtor);
                    if (constructedCtor is not null)
                        return constructedCtor;
                }

                var parameterTypes = GetParameterTypes(symbol.Parameters, codeGen);

                var resolved = constructedType.GetConstructor(
                    BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic,
                    binder: null,
                    types: parameterTypes,
                    modifiers: null);

                if (resolved is not null)
                    return resolved;

                if (constructedType is TypeBuilder typeBuilder)
                {
                    var constructedCtor = TypeBuilder.GetConstructor(typeBuilder, baseCtor);
                    if (constructedCtor is not null)
                        return constructedCtor;
                }

                throw new InvalidOperationException($"Unable to resolve constructed constructor for '{constructed}' from metadata definition '{original}'.");
            }

            return baseCtor;
        }

        if (original is SubstitutedMethodSymbol substitutedMethod)
            return GetConstructorInfo(substitutedMethod, codeGen);

        if (original is ConstructedMethodSymbol constructedMethod)
            return MethodSymbolCodeGenResolver.GetClrConstructorInfo(constructedMethod, codeGen);

        var unwrapped = original;
        while (unwrapped.UnderlyingSymbol is MethodSymbol underlying &&
               !ReferenceEquals(underlying, unwrapped))
        {
            unwrapped = underlying;
        }

        if (!ReferenceEquals(unwrapped, original))
        {
            var rebound = unwrapped is SubstitutedMethodSymbol or ConstructedMethodSymbol
                ? unwrapped
                : new SubstitutedMethodSymbol(unwrapped, constructed);

            return MethodSymbolCodeGenResolver.GetClrConstructorInfo(rebound, codeGen);
        }

        if (original is SourceMethodSymbol sourceMethod)
        {
            var constructedType = ConstructedTypeCodeGenResolver.GetTypeInfo(constructed, codeGen).AsType();
            if (codeGen.GetMemberBuilder(sourceMethod) is ConstructorInfo definitionCtor)
            {
                var constructedCtor = TypeBuilder.GetConstructor(constructedType, definitionCtor);
                if (constructedCtor is not null)
                {
                    codeGen.AddMemberBuilder(sourceMethod, constructedCtor, constructed.GetAllTypeArguments());
                    return constructedCtor;
                }
            }

            throw new InvalidOperationException("Constructor builder not found for source method.");
        }

        throw new Exception("Unexpected method kind");
    }

    internal static MethodInfo GetMethodInfo(SubstitutedMethodSymbol symbol, CodeGenerator codeGen)
    {
        var original = symbol.OriginalDefinition;
        var constructed = (ConstructedNamedTypeSymbol)symbol.ContainingType!;
        if (original is SourceMethodSymbol cachedSource &&
            codeGen.TryGetMemberBuilder(cachedSource, constructed.GetAllTypeArguments(), out var cachedMember) &&
            cachedMember is MethodInfo cachedMethod)
        {
            return cachedMethod;
        }

        if (original is PEMethodSymbol peMethod)
        {
            var baseMethod = MethodSymbolCodeGenResolver.GetClrMethodInfo(peMethod, codeGen);

            var constructedType = ConstructedTypeCodeGenResolver.GetTypeInfo(constructed, codeGen).AsType();
            var sameDefinition = constructedType.IsGenericType &&
                baseMethod.DeclaringType is Type declaring && declaring.IsGenericTypeDefinition &&
                ReferenceEquals(constructedType.GetGenericTypeDefinition(), declaring);
            if (sameDefinition)
            {
                try
                {
                    if (TypeBuilder.GetMethod(constructedType, baseMethod) is MethodInfo mapped)
                        return mapped;
                }
                catch (Exception ex) when (ex is NotSupportedException or ArgumentException)
                {
                    // Runtime types can require reflection lookup instead.
                }
            }

            if (IsSignaturePlaceholderType(constructedType))
                return baseMethod;

            var parameterTypes = GetParameterTypes(symbol.Parameters, codeGen);
            var method = constructedType.GetMethod(baseMethod.Name, MemberFlags, null, parameterTypes, null);
            if (method is not null)
                return method;

            // Substituted parameter projections may differ from reflected signatures.
            if (sameDefinition && FindByMetadataToken(constructedType, baseMethod) is MethodInfo fallback)
                return fallback;

            throw new MissingMethodException($"Method '{baseMethod.Name}' with specified parameters not found on constructed type '{constructedType}'.");
        }

        if (original is SourceMethodSymbol sourceMethod)
        {
            if (codeGen.GetMemberBuilder(sourceMethod) is not MethodInfo definitionMethod)
                throw new InvalidOperationException("Method builder not found for source method.");

            var constructedType = ConstructedTypeCodeGenResolver.GetTypeInfo(constructed, codeGen).AsType();

            if (!ReferenceEquals(constructedType, definitionMethod.DeclaringType) && constructedType.IsGenericType)
            {
                var constructedMethod = TypeBuilder.GetMethod(constructedType, definitionMethod);
                if (constructedMethod is not null)
                {
                    codeGen.AddMemberBuilder(sourceMethod, constructedMethod, constructed.GetAllTypeArguments());
                    return constructedMethod;
                }
            }

            if (ReferenceEquals(constructedType, definitionMethod.DeclaringType))
                return definitionMethod;

            if (!IsSignaturePlaceholderType(constructedType))
            {
                var parameterTypes = GetParameterTypes(sourceMethod.Parameters, codeGen);

                var resolved = constructedType.GetMethod(definitionMethod.Name, MemberFlags, null, parameterTypes, null);
                if (resolved is not null)
                {
                    codeGen.AddMemberBuilder(sourceMethod, resolved, constructed.GetAllTypeArguments());
                    return resolved;
                }
            }
            else
            {
                return definitionMethod;
            }

            throw new MissingMethodException($"Method '{definitionMethod.Name}' with specified parameters not found on constructed type '{constructedType}'.");
        }

        throw new InvalidOperationException("Expected PE or source method symbol.");
    }

    private static MethodInfo? FindByMetadataToken(Type owner, MethodInfo definition)
    {
        var name = definition.Name;
        var count = definition.GetParameters().Length;
        var generic = definition.IsGenericMethod;
        foreach (var candidate in owner.GetMethods(MemberFlags))
        {
            if (candidate.Name != name || candidate.IsGenericMethod != generic || candidate.GetParameters().Length != count)
                continue;

            try
            {
                if (candidate.MetadataToken == definition.MetadataToken)
                    return candidate;
            }
            catch
            {
                // Dynamic members may not provide metadata tokens.
            }
        }

        return null;
    }

    private static bool IsSignaturePlaceholderType(Type runtimeType)
    {
        try
        {
            _ = runtimeType.Assembly;
            return false;
        }
        catch (NotSupportedException)
        {
            return true;
        }
    }

    internal static FieldInfo GetFieldInfo(SubstitutedFieldSymbol symbol, CodeGenerator codeGen)
    {
        var original = symbol.OriginalDefinition;
        var constructed = (ConstructedNamedTypeSymbol)symbol.ContainingType!;
        if (original is SourceFieldSymbol cachedSource &&
            codeGen.TryGetMemberBuilder(cachedSource, constructed.GetAllTypeArguments(), out var cachedMember) &&
            cachedMember is FieldInfo cachedField)
        {
            return cachedField;
        }

        if (original is PEFieldSymbol peField)
        {
            var constructedType = ConstructedTypeCodeGenResolver.GetTypeInfo(constructed, codeGen).AsType();
            var expectedType = TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(symbol.Type, codeGen);

            var name = peField.MetadataName;
            var isStatic = peField.IsStatic;
            if (GetFields(constructedType) is not FieldInfo[] fields)
            {
                // A generic containing an unbaked source type cannot enumerate members.
                var definitionField = constructedType.GetGenericTypeDefinition().GetField(name, MemberFlags)
                    ?? throw new MissingFieldException(constructedType.FullName, name);
                return TypeBuilder.GetField(constructedType, definitionField);
            }

            foreach (var candidate in fields)
            {
                if (candidate.IsStatic == isStatic && string.Equals(candidate.Name, name, StringComparison.Ordinal) &&
                    FieldSymbolCodeGenResolver.RuntimeFieldTypeMatches(candidate.FieldType, expectedType))
                    return candidate;
            }

            throw new MissingFieldException(constructedType.FullName, name);
        }

        if (original is SourceFieldSymbol sourceField)
        {
            if (codeGen.GetMemberBuilder(sourceField) is not FieldInfo definitionField)
                throw new InvalidOperationException("Field builder not found for source field.");

            var constructedType = ConstructedTypeCodeGenResolver.GetTypeInfo(constructed, codeGen).AsType();

            if (!ReferenceEquals(constructedType, definitionField.DeclaringType) && constructedType.IsGenericType)
            {
                constructedType = ProjectFieldOwner(constructedType, constructed.TypeArguments, codeGen);
                var constructedField = TypeBuilder.GetField(constructedType, definitionField);
                if (constructedField is not null)
                {
                    if (CodeGenFlags.PrintDebug)
                        TraceField(sourceField, constructedType, constructedField);

                    codeGen.AddMemberBuilder(sourceField, constructedField, constructed.GetAllTypeArguments());
                    return constructedField;
                }
            }

            if (ReferenceEquals(constructedType, definitionField.DeclaringType))
                return definitionField;

            var resolved = constructedType.GetField(definitionField.Name, MemberFlags);
            if (resolved is not null)
            {
                codeGen.AddMemberBuilder(sourceField, resolved, constructed.GetAllTypeArguments());
                return resolved;
            }

            throw new MissingFieldException(constructedType.FullName, definitionField.Name);
        }

        throw new Exception("Not a supported field symbol.");
    }

    private static FieldInfo[]? GetFields(Type owner)
    {
        try
        {
            return owner.GetFields(MemberFlags);
        }
        catch (NotSupportedException) when (owner.IsConstructedGenericType)
        {
            return null;
        }
    }

    private static Type ProjectFieldOwner(Type owner, ImmutableArray<TypeSymbol> arguments, CodeGenerator codeGen)
    {
        foreach (var argument in arguments)
        {
            if (argument is not TypeParameterSymbol { OwnerKind: TypeParameterOwnerKind.Method })
                continue;

            try
            {
                var definition = owner.IsGenericTypeDefinition ? owner : owner.GetGenericTypeDefinition();
                if (definition.GetGenericArguments().Length != arguments.Length)
                    return owner;

                var projected = new Type[arguments.Length];
                for (var index = 0; index < arguments.Length; index++)
                {
                    var item = arguments[index];
                    projected[index] = item is TypeParameterSymbol { OwnerKind: TypeParameterOwnerKind.Method, Ordinal: >= 0 } parameter
                        ? Type.MakeGenericMethodParameter(parameter.Ordinal)
                        : TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(item, codeGen);
                }

                return definition.MakeGenericType(projected);
            }
            catch (Exception ex) when (ex is NotSupportedException or InvalidOperationException or ArgumentException)
            {
                return owner;
            }
        }

        return owner;
    }

    private static string GetOwner(Type argument)
    {
        if (!argument.IsGenericParameter)
            return "n/a";

        try
        {
            return argument.DeclaringMethod is null ? "type" : "method";
        }
        catch (NotSupportedException)
        {
            return "method";
        }
    }

    private static void TraceField(SourceFieldSymbol source, Type owner, FieldInfo field)
    {
        var fieldType = field.FieldType;
        var arguments = owner.GetGenericArguments();
        var names = new string[arguments.Length];
        for (var index = 0; index < arguments.Length; index++)
        {
            var argument = arguments[index];
            names[index] = argument.IsGenericParameter
                ? $"{argument}[owner={GetOwner(argument)}]"
                : argument.ToString();
        }

        var containingArgs = string.Join(", ", names);
        DebugUtils.PrintDebug(
            $"[CodeGen:Field] Constructed field {source.Name} on {owner} args=[{containingArgs}] -> {fieldType} (genericOwner={GetOwner(fieldType)})");
    }
}
