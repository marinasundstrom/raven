using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearLocalDeclarations(MethodSymbol source, LinearBodyTypes types,
    LinearBodyLocals locals, LinearBodyBuilder builder)
{
    internal bool Lower<T>(ref T emitter, BoundLocalDeclarationStatement declaration, bool atStatementBoundary) where T : LinearLocalEmitter
    {
        if (declaration.IsUsing)
            return emitter.RejectLocal("using local", emitter.LocalSyntax(declaration));
        foreach (var variable in declaration.Declarators)
        {
            var initializer = variable.Initializer;
            if ((initializer is null && types.Capabilities?.AllowsManagedReferences != true) ||
                variable.FixedAddressInitializer is not null || variable.FixedPinnedLocal is not null)
                return emitter.RejectLocal("only initialized value locals", emitter.LocalSyntax(variable));

            var local = variable.Local;
            var input = local.Type;
            if (Storage(input, initializer, out var storage) is { } detail)
                return emitter.RejectLocal(detail, emitter.LocalSyntax(variable));

            // Only completed initializers can make the new slot visible to later declarators.
            if (initializer is not null && !emitter.LocalInitializer(initializer, input, atStatementBoundary))
                return false;

            var slot = locals.Reserve(storage);
            locals.Bind(local, slot);
            if (initializer is not null)
                builder.Emit(LinearInstructionKind.StoreLocal, emitter.LocalSyntax(variable), slot);
        }
        return true;
    }

    private bool Supported(TypeSymbol input, out EmissionType storage) =>
        types.TryType(input, false, out storage) && types.Capabilities?.Allows(storage) == true;

    private string? Storage(TypeSymbol input, BoundExpression? initializer, out EmissionType storage)
    {
        storage = default;
        var target = types.Capabilities;
        if (locals.TryCompositionLocal(source, initializer, target, out var imported) &&
            imported.Composition is { } composition && CallableSignature.SameStorageType(input, composition))
        {
            storage = imported;
            return null;
        }
        if (EmissionPrimitiveTypes.TryGetValueType(input, out var primitive))
        {
            if (target?.Allows(primitive) == false)
                return "target does not support local type " + primitive;
            storage = new(Primitive: primitive);
            return null;
        }
        if (input is TupleTypeSymbol)
            return Supported(input, out storage) ? null : "target does not support tuple locals";

        if (input is (StructuralUnionTypeSymbol or IntersectionTypeSymbol or UnitTypeSymbol { RuntimeRepresentation: not null } or
            NamedTypeSymbol { TypeKind: TypeKind.Delegate }) && Supported(input, out storage))
            return null;
        if (target is { AllowsExternalValueSignatures: true } && input is NamedTypeSymbol externalValue &&
            CallableSignature.IsExternalValue(externalValue, target.AllowsNestedExternalTypes, target.AllowsInternalExternalSymbols) &&
            Supported(externalValue, out storage))
            return null;

        var underlying = input.GetNonNullableType();
        if (underlying is NamedTypeSymbol nominal)
        {
            if (target is { AllowsExternalReferenceSignatures: true } &&
                CallableSignature.IsExternalReference(nominal, target.AllowsNestedExternalTypes, target.AllowsInternalExternalSymbols) &&
                Supported(nominal, out storage))
                return null;
            if (target?.AllowsRootClassLocals == true && (!input.IsNullable || nominal.IsReferenceType) &&
                SourceTypePlan.TryCreate(nominal, out var plan, target) && plan is { IsStatic: false })
            {
                storage = new(Nominal: nominal);
                return null;
            }
        }
        if ((underlying is NamedTypeSymbol { TypeKind: TypeKind.Interface } or ArrayTypeSymbol ||
            input is TypeParameterSymbol or PointerTypeSymbol or AddressTypeSymbol or FunctionReturnTypeSymbol) &&
            Supported(input, out storage))
            return null;
        return "target does not support local type " + input.Name;
    }
}
