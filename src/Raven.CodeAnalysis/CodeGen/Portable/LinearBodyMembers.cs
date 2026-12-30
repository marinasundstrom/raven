using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearBodyMembers(MethodSymbol source, LinearBodyTypes types)
{
    private EmissionCapabilities? Capabilities => types.Capabilities;

    internal bool SupportsField(FieldSymbol member) => TryFieldStorage(member, out _);

    internal bool TryFieldStorage(FieldSymbol member, out EmissionType storage)
    {
        storage = default;
        var target = Capabilities;
        if (member.IsStatic && target?.AllowsStaticFields != true)
            return false;
        var owner = member.ContainingType;
        if (owner is { Arity: > 0 } && target is { AllowsConstructedFieldReferences: false } &&
            !SymbolEqualityComparer.Default.Equals(owner, source.ContainingType))
            return false;
        return types.TryType(member.Type, false, out storage) && target?.Allows(storage) != false;
    }

    internal bool SupportsTypeArguments(MethodSymbol method)
    {
        if (Capabilities is not { } target)
            return true;
        return AllowsArguments(method.TypeArguments, target) &&
            (method.ContainingType is not { } owner || AllowsArguments(owner.TypeArguments, target));
    }

    private bool AllowsArguments(ImmutableArray<TypeSymbol> arguments, EmissionCapabilities target)
    {
        foreach (var argument in arguments)
            if (!types.TryType(argument, false, out var storage) || !target.Allows(storage))
                return false;
        return true;
    }

    internal static LinearInstructionKind InstanceCallKind(MethodSymbol method, BoundExpression? receiver = null)
    {
        if (BoundReceiverFacts.IsBaseReceiver(receiver))
            return LinearInstructionKind.DirectInstanceCall;
        return method.ContainingType switch
        {
            { IsValueType: true } => LinearInstructionKind.ValueInstanceCall,
            { TypeKind: TypeKind.Interface } => LinearInstructionKind.InterfaceCall,
            _ => LinearInstructionKind.InstanceCall
        };
    }

    private bool SupportsSignature(MethodSymbol method) =>
        types.TrySignature(method, out var signature) && SupportsTypeArguments(method) &&
        Capabilities?.Allows(signature) != false;

    private bool AllowsExternalCall(NamedTypeSymbol owner) =>
        Capabilities is { AllowsExternalInstanceCalls: true } target &&
            CallableSignature.IsExternalReference(owner, target.AllowsNestedExternalTypes, target.AllowsInternalExternalSymbols);

    private bool SupportsInterfaceCall(MethodSymbol method, NamedTypeSymbol owner) =>
        Capabilities is { AllowsInterfaceDispatch: true } target &&
        method.IsAbstract && (!method.IsGenericMethod || target.AllowsGenericInterfaceMethods) &&
        owner.TypeKind == TypeKind.Interface &&
        ((owner.Arity == 0 || target.AllowsConstructedInterfaceInheritance && SupportsTypeArguments(method)) &&
            SourceInterfacePlan.HasSupportedIdentity(owner, target) || AllowsExternalCall(owner)) &&
        types.TrySignature(method, out var signature) && target.Allows(signature);

    private bool SupportsValueInstanceCall(MethodSymbol method, NamedTypeSymbol owner) =>
        Capabilities is { AllowsExternalValueInstanceCalls: true, AllowsManagedReferences: true } target &&
        (!method.IsGenericMethod || target.AllowsGenericInstanceMethods) && !method.IsAbstract &&
        (method.DeclaredAccessibility == Accessibility.Public ||
            target.AllowsInternalExternalSymbols && method.DeclaredAccessibility == Accessibility.Internal) &&
        CallableSignature.IsExternalValue(owner, target.AllowsNestedExternalTypes, target.AllowsInternalExternalSymbols) &&
        SupportsSignature(method);

    private static bool IsObjectSlot(MethodSymbol method) =>
        method is { IsStatic: false, IsVirtual: true, IsAbstract: false, IsGenericMethod: false, DeclaredAccessibility: Accessibility.Public } &&
            method.ContainingType?.SpecialType == SpecialType.System_Object;

    private static bool IsEqualsSignature(MethodSymbol method) =>
        method.Parameters is [{ RefKind: RefKind.None, Type: var argument }] &&
            argument.GetNonNullableType().SpecialType == SpecialType.System_Object &&
            method.ReturnType.SpecialType == SpecialType.System_Boolean;

    internal bool SupportsObjectEqualsCall(MethodSymbol method) =>
        Capabilities?.Allows(EmissionDeclarationKind.ReferenceObjectOverride) == true &&
            method.Name == "Equals" && IsObjectSlot(method) && IsEqualsSignature(method);

    private bool SupportsObjectCall(MethodSymbol method) => method.Name switch
    {
        "ToString" => Capabilities?.AllowsObjectDisplayDispatch == true && IsObjectSlot(method) &&
            method.Parameters.IsEmpty && method.ReturnType.GetNonNullableType().SpecialType == SpecialType.System_String,
        "GetHashCode" => Capabilities?.AllowsObjectHashDispatch == true && IsObjectSlot(method) &&
            method.Parameters.IsEmpty && method.ReturnType.SpecialType == SpecialType.System_Int32,
        "Equals" => SupportsObjectEqualsCall(method),
        _ => false
    };

    private bool SupportsObjectOverride(MethodSymbol method, NamedTypeSymbol owner)
    {
        var kind = owner.IsValueType ? EmissionDeclarationKind.ValueObjectOverride : EmissionDeclarationKind.ReferenceObjectOverride;
        if (Capabilities?.Allows(kind) != true)
            return false;
        if (SourceCallablePlan.ClassifyOverride(method) != EmissionOverrideKind.None)
            return true;
        if (method.ContainingAssembly is not ImportedAssemblySymbol { ResolvedArtifact: not null } ||
            method is not { IsOverride: true, IsStatic: false, IsAbstract: false, IsGenericMethod: false, DeclaredAccessibility: Accessibility.Public })
            return false;
        return method.Name switch
        {
            "ToString" => method.Parameters.IsEmpty && method.ReturnType.SpecialType == SpecialType.System_String,
            "GetHashCode" => method.Parameters.IsEmpty && method.ReturnType.SpecialType == SpecialType.System_Int32,
            "Equals" => IsEqualsSignature(method),
            _ => false
        };
    }

    internal bool SupportsInstanceCall(MethodSymbol method)
    {
        if (method.IsStatic || method.ContainingType is not { } owner)
            return false;
        if (SupportsInterfaceCall(method, owner) || SupportsValueInstanceCall(method, owner))
            return true;
        if ((method.IsVirtual || method.IsOverride) && !SourceCallablePlan.IsClassVirtualSlot(method, Capabilities) &&
            !SupportsObjectCall(method) && !SupportsObjectOverride(method, owner))
            return method.IsFinal && AllowsExternalCall(owner) && SupportsSignature(method);
        return (SourceTypePlan.TryCreate(owner, out _, Capabilities) || AllowsExternalCall(owner)) && SupportsSignature(method);
    }

    internal bool SupportsPropertyCall(MethodSymbol method)
    {
        if (Capabilities?.Allows(EmissionDeclarationKind.PropertyAccessor) == false)
            return false;
        if (!method.IsStatic)
            return SupportsInstanceCall(method);
        if (method.ContainingType is not { } owner)
            return false;
        return (SourceTypePlan.TryCreate(owner, out _, Capabilities) ||
            !method.IsAbstract && Capabilities?.Allows(EmissionDeclarationKind.StaticInterfaceMethodBody) == true &&
                SourceInterfacePlan.HasSupportedIdentity(owner, Capabilities) ||
            Capabilities is { AllowsExternalReferenceSignatures: true } referenceTarget &&
                CallableSignature.IsExternalReference(owner, referenceTarget.AllowsNestedExternalTypes, referenceTarget.AllowsInternalExternalSymbols) ||
            Capabilities is { AllowsExternalValueSignatures: true } valueTarget &&
                CallableSignature.IsExternalValue(owner, valueTarget.AllowsNestedExternalTypes, valueTarget.AllowsInternalExternalSymbols)) &&
            SupportsSignature(method);
    }
}
