using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// Allocate temporary Reflection.Emit tokens. The normalizer restores the original
// signatures using the generic aliases in scope when each proxy was created.
internal sealed class MetadataProxyEmission(CodeGenerator generator, RuntimeGenericBindings bindings)
{
    private readonly Dictionary<string, FieldSymbol> _fields = new(StringComparer.Ordinal);
    private readonly Dictionary<string, MetadataMethodProxy> _methods = new(StringComparer.Ordinal);
    private readonly List<TypeBuilder> _constructors = new();
    private TypeBuilder? _fieldType;
    private TypeBuilder? _methodType;

    internal IReadOnlyDictionary<string, FieldSymbol> Fields => _fields;
    internal IReadOnlyDictionary<string, MetadataMethodProxy> Methods => _methods;

    internal void CreateTypes()
    {
        foreach (var constructor in _constructors)
            constructor.CreateType();
        if (_fieldType is { } fields && !fields.IsCreated())
            fields.CreateType();
        if (_methodType is { } methods && !methods.IsCreated())
            methods.CreateType();
    }

    internal bool IsConstructorProxy(ConstructorInfo constructor)
        => constructor.DeclaringType is TypeBuilder builder && _constructors.Contains(builder);

    internal ConstructorInfo ResolveConstructor(MethodSymbol constructor)
    {
        if (!generator.UsesTargetMetadata || FindMethod(constructor) is not { } imported)
            return generator.RuntimeSymbolResolver.GetConstructorInfo(constructor);

        var name = $"<RavenMetadataConstructorReference{_methods.Count + 1}>";
        var type = generator.ModuleBuilder.DefineType(name, TypeAttributes.NotPublic | TypeAttributes.Class, typeof(object));
        var proxy = type.DefineConstructor(MethodAttributes.Assembly, CallingConventions.Standard, ParameterTypes(imported));
        proxy.GetILGenerator().Emit(OpCodes.Ret);
        _constructors.Add(type);
        _methods.Add(name, new(imported, bindings.Aliases));
        return proxy;
    }

    internal FieldInfo? GetFieldProxy(FieldSymbol field)
    {
        if ((!generator.UsesTargetMetadata && field.Type is not ArrayTypeSymbol { Rank: 1, IsSZArray: false }) ||
            field.ContainingType is not { } owner || !IsClosedMetadataType(owner))
            return null;

        var original = field;
        while (original is SubstitutedFieldSymbol substituted)
            original = substituted.OriginalField;
        if (original is not PEFieldSymbol)
            return null;

        _fieldType ??= generator.ModuleBuilder.DefineType("<RavenMetadataFieldReferences>", TypeAttributes.NotPublic | TypeAttributes.Sealed);
        var name = "Field" + _fields.Count;
        var proxy = _fieldType.DefineField(name, SignatureType(field.Type),
            FieldAttributes.Public | (field.IsStatic ? FieldAttributes.Static : 0));
        _fields.Add(name, field);
        return proxy;
    }

    private static bool IsClosedMetadataType(TypeSymbol type, int depth = 0)
    {
        if (depth > 64 || type is TypeParameterSymbol)
            return false;
        if (type is ArrayTypeSymbol array)
            return IsClosedMetadataType(array.ElementType, depth + 1);
        if (type is NamedTypeSymbol named)
        {
            foreach (var argument in named.TypeArguments)
                if (!IsClosedMetadataType(argument, depth + 1))
                    return false;
            return true;
        }
        return type.TypeKind != TypeKind.Error;
    }

    internal static MethodSymbol? FindMethod(MethodSymbol method)
    {
        while (true)
        {
            if (method is PEMethodSymbol || method.OriginalDefinition is PEMethodSymbol)
                return method;
            if (method.UnderlyingSymbol is not MethodSymbol underlying || ReferenceEquals(underlying, method))
                return null;
            method = underlying;
        }
    }

    internal MethodInfo CreateMethod(MethodSymbol method)
    {
        _methodType ??= generator.ModuleBuilder.DefineType("<RavenMetadataMethodReferences>",
            TypeAttributes.NotPublic | TypeAttributes.Class, typeof(object));
        var name = $"Reference{_methods.Count + 1}";
        var result = SignatureType(method.ReturnType);
        var proxy = _methodType.DefineMethod(name, MethodAttributes.Assembly | MethodAttributes.HideBySig |
            (method.IsStatic ? MethodAttributes.Static : 0), result, ParameterTypes(method));

        var il = proxy.GetILGenerator();
        if (result != typeof(void))
        {
            if (result.IsValueType)
            {
                var local = il.DeclareLocal(result);
                il.Emit(OpCodes.Ldloca, local);
                il.Emit(OpCodes.Initobj, result);
                il.Emit(OpCodes.Ldloc, local);
            }
            else
            {
                il.Emit(OpCodes.Ldnull);
            }
        }
        il.Emit(OpCodes.Ret);
        _methods.Add(name, new(method, bindings.Aliases));
        return proxy;
    }

    private Type[] ParameterTypes(MethodSymbol method)
    {
        var parameters = method.Parameters;
        if (parameters.IsEmpty)
            return Type.EmptyTypes;

        var types = new Type[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            var type = SignatureType(parameter.Type);
            types[i] = parameter.RefKind == RefKind.None ? type : type.MakeByRefType();
        }
        return types;
    }

    private Type SignatureType(TypeSymbol typeSymbol)
    {
        if (typeSymbol is NamedTypeSymbol { TypeKind: TypeKind.Enum, EnumUnderlyingType: { } enumUnderlyingType })
            return SignatureType(enumUnderlyingType);

        var specialType = typeSymbol.SpecialType switch
        {
            SpecialType.System_Void or SpecialType.System_Unit => typeof(void),
            SpecialType.System_Object => typeof(object),
            SpecialType.System_String => typeof(string),
            SpecialType.System_Boolean => typeof(bool),
            SpecialType.System_Char => typeof(char),
            SpecialType.System_SByte => typeof(sbyte),
            SpecialType.System_Byte => typeof(byte),
            SpecialType.System_Int16 => typeof(short),
            SpecialType.System_UInt16 => typeof(ushort),
            SpecialType.System_Int32 => typeof(int),
            SpecialType.System_UInt32 => typeof(uint),
            SpecialType.System_Int64 => typeof(long),
            SpecialType.System_UInt64 => typeof(ulong),
            SpecialType.System_Single => typeof(float),
            SpecialType.System_Double => typeof(double),
            SpecialType.System_Decimal => typeof(decimal),
            SpecialType.System_IntPtr => typeof(IntPtr),
            SpecialType.System_UIntPtr => typeof(UIntPtr),
            _ => null
        };
        if (specialType is not null)
            return specialType;

        try
        {
            return TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(typeSymbol, generator);
        }
        catch (InvalidOperationException)
        {
            // The proxy exists only long enough for Reflection.Emit to allocate an IL token.
            // Its signature is replaced with the target metadata signature before the PE is written.
            return typeSymbol.IsValueType ? typeof(int) : typeof(object);
        }
    }
}
