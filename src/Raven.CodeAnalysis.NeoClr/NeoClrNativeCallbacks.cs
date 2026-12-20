using NeoCLR.Metadata.Experimental.Model;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.NeoClr;

// The managed Function keeps its logical unit result. C adapters discard it for
// callback parameters and materialize it when invoking returned no-result functions.
// This also handles callbacks whose original generic return parameter closes over unit.
internal sealed class NeoClrNativeCallbacks(AssemblyBuilder assembly, Func<SignatureType> unitType)
{
    private readonly Dictionary<SignatureType, (MethodBuilder Constructor, MethodBuilder Invoke)> adapters = [];
    private int importCount;

    internal void SetImport(MethodBuilder method, NativeImportDefinition import, IMethodSymbol symbol,
        Func<IMethodSymbol, ImportedMethodReference> importMethod)
    {
        var source = method.Signature;
        var parameters = source.ParameterTypes.ToArray();
        // Only project a closed System.Runtime pointer. Use the actual imported
        // accessors so neither the compiler nor the ABI depends on field layout.
        ImportedConstructedMethodReference? PointerMember(ITypeSymbol type, SignatureType signature, bool result)
        {
            if (signature.ImportedType is not
                {
                    AssemblyIdentity.Name: "System.Runtime", Namespace: "System", Name: "Ptr`1",
                    DeclaringType: null, IsValueType: true, TypeArguments: [var element]
                } ||
                type.OriginalDefinition is not INamedTypeSymbol owner)
                return null;

            var member = result
                ? owner.InstanceConstructors.SingleOrDefault(m => m.Parameters is [{ Type: IPointerTypeSymbol }])
                : owner.GetMembers("Pointer").OfType<IPropertySymbol>().SingleOrDefault()?.GetMethod;
            if (member is null || member.IsStatic || member.DeclaredAccessibility != Accessibility.Public)
                throw new InvalidDataException("System.Ptr<T> requires its public pointer constructor and getter");
            var reference = importMethod(member).MakeConstructedReference([element]);
            var raw = result ? reference.Signature.ParameterTypes.Single() : reference.Signature.ReturnType;
            if (raw != SignatureType.PointerTo(element))
                throw new InvalidDataException("System.Ptr<T> must wrap a matching native pointer");
            return reference;
        }

        var getters = new Dictionary<int, ImportedConstructedMethodReference>();
        for (var i = 0; i < parameters.Length; i++)
        {
            if (PointerMember(symbol.Parameters[i].Type, parameters[i], false) is not { } getter) continue;
            parameters[i] = getter.Signature.ReturnType;
            getters.Add(i, getter);
        }
        var adapted = new Dictionary<int, (MethodBuilder Constructor, MethodBuilder Invoke)>();
        foreach (var index in import.CallbackParameters.Keys)
        {
            var input = parameters[index];
            if (input.FunctionSignature is not { NoResult: false } shape || shape.ReturnType != unitType())
                continue;
            parameters[index] = SignatureType.Function(new MethodSignature(PrimitiveType.Void, shape.ParameterTypes));
            adapted.Add(index, Adapter(input, parameters[index]));
        }
        var constructor = PointerMember(symbol.ReturnType, source.ReturnType, true);
        var nativeResult = constructor?.Signature.ParameterTypes.Single() ?? source.ReturnType;
        (MethodBuilder Constructor, MethodBuilder Invoke)? resultAdapter = null;
        if (import.FunctionReturn is not null && nativeResult.FunctionSignature is { NoResult: false } resultShape &&
            resultShape.ReturnType == unitType())
        {
            nativeResult = SignatureType.Function(new MethodSignature(PrimitiveType.Void, resultShape.ParameterTypes));
            resultAdapter = Adapter(nativeResult, source.ReturnType);
        }
        if (adapted.Count == 0 && resultAdapter is null && getters.Count == 0 && constructor is null)
        {
            method.SetNativeImport(import);
            return;
        }

        // Keep the source-facing declaration callable across assemblies with its exact
        // language signature; isolate the projected ABI in an internal foreign thunk.
        var native = assembly.AddFunction("Raven.Generated", "NativeImport" + importCount++,
            new MethodSignature(nativeResult, parameters), MethodVisibility.Internal);
        native.SetNativeImport(import);
        var body = method.GetILGenerator();
        for (var i = 0; i < parameters.Length; i++)
        {
            if (getters.TryGetValue(i, out var getter))
            {
                body.LoadArgumentAddress(i);
                body.Call(getter);
                continue;
            }
            body.LoadArgument(i);
            if (adapted.TryGetValue(i, out var adapter))
            {
                body.NewObject(adapter.Constructor);
                body.BindFunction(parameters[i], adapter.Invoke);
            }
        }
        body.Call(native);
        if (constructor is not null) body.NewObject(constructor);
        if (resultAdapter is { } returned)
        {
            body.NewObject(returned.Constructor);
            body.BindFunction(source.ReturnType, returned.Invoke);
        }
        body.Return();
    }

    private (MethodBuilder Constructor, MethodBuilder Invoke) Adapter(SignatureType input, SignatureType output)
    {
        if (adapters.TryGetValue(input, out var existing)) return existing;
        var owner = assembly.AddClass("Raven.Generated", "NativeUnitCallback" + adapters.Count, TypeVisibility.Internal);
        var callback = owner.AddField("callback", input, FieldVisibility.Private, isReadOnly: true);
        var constructor = owner.AddConstructor(new MethodSignature(PrimitiveType.Void, [input]));
        var body = constructor.GetILGenerator();
        body.LoadArgument(0);
        body.LoadArgument(1);
        body.StoreField(callback);
        body.Return();
        var invoke = owner.AddInstanceMethod("Invoke", new MethodSignature(output.FunctionSignature!.ReturnType, input.FunctionSignature!.ParameterTypes));
        body = invoke.GetILGenerator();
        body.LoadArgument(0);
        body.LoadField(callback);
        for (var i = 0; i < input.FunctionSignature.ParameterTypes.Count; i++) body.LoadArgument(i + 1);
        body.InvokeFunction(input);
        if (output.FunctionSignature.NoResult) body.Emit(OpCode.Pop);
        else body.LoadDefault(output.FunctionSignature.ReturnType);
        body.Return();
        return adapters[input] = (constructor, invoke);
    }
}
