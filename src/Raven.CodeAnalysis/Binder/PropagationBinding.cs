using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal enum PropagationKind
{
    Contract,
    Result,
    Optional
}

internal sealed record PropagationInfo(
    PropagationKind Kind,
    NamedTypeSymbol UnionType,
    UnionSymbol? Union,
    UnionCaseTypeSymbol? OkCase,
    UnionCaseTypeSymbol? ErrorCase,
    TypeSymbol OkPayloadType,
    TypeSymbol? ErrorPayloadType,
    TypeSymbol? OkCaseType,
    string OkCaseName,
    string ErrorCaseName,
    bool ErrorCaseHasPayload,
    MethodSymbol? TryGetOutputMethod = null,
    MethodSymbol? TryGetResidualMethod = null,
    MethodSymbol? ResidualFactoryMethod = null,
    bool UsesContract = false);

internal static class PropagationBinding
{
    internal static bool Compatible(PropagationInfo operand, PropagationInfo enclosing)
        => operand.Kind == enclosing.Kind || (operand.UsesContract && enclosing.UsesContract);

    internal static PropagationInfo? Resolve(NamedTypeSymbol carrier, RuntimePropagationContract? contract)
    {
        NamedTypeSymbol? protocol = null;
        foreach (var candidate in carrier.AllInterfaces)
        {
            if (contract is null
                ? candidate.MetadataName != "IPropagatable`3" || candidate.ContainingNamespace?.ToDisplayString() != "System"
                : candidate.ContainingAssembly?.Name != contract.AssemblyName ||
                  candidate.ContainingNamespace?.ToDisplayString() + "." + candidate.MetadataName != contract.InterfaceTypeName)
                continue;
            var arguments = candidate.TypeArguments;
            if (arguments.Length != 3 || !SymbolEqualityComparer.Default.Equals(arguments[0], carrier))
                continue;
            if (protocol is not null)
                return null;
            protocol = candidate;
            if (contract is null)
                break;
        }

        if (protocol is not null && ResolveProtocol(carrier, protocol, contract is not null) is { } info)
            return info;
        return contract is null ? ResolveUnion(carrier) : null;
    }

    private static PropagationInfo? ResolveProtocol(NamedTypeSymbol carrier, NamedTypeSymbol protocol, bool strict)
    {
        var arguments = protocol.TypeArguments;
        var output = arguments[1];
        var residual = arguments[2];
        if (strict && (Extraction(protocol, "TryGetOutput", output, true, true) is null ||
                       Extraction(protocol, "TryGetResidual", residual, true, true) is null))
            return null;

        var readOutput = Extraction(carrier, "TryGetOutput", output, strict);
        if (readOutput is null)
            return null;
        var readResidual = Extraction(carrier, "TryGetResidual", residual, strict);
        if (readResidual is null)
            return null;
        foreach (var member in carrier.GetMembers("FromResidual"))
        {
            if (member is not MethodSymbol { IsStatic: true } method || !Visible(method, strict))
                continue;
            var parameters = method.Parameters;
            if (parameters.Length != 1 || parameters[0].RefKind != RefKind.None ||
                !SymbolEqualityComparer.Default.Equals(parameters[0].Type, residual) ||
                !SymbolEqualityComparer.Default.Equals(method.ReturnType, carrier))
                continue;

            return new PropagationInfo(Kind(carrier), carrier, null, null, null, output, residual, null,
                "Output", "Residual", true, readOutput, readResidual, method, true);
        }
        return null;
    }

    private static bool Visible(MethodSymbol method, bool strict)
        => !strict || (method.DeclaredAccessibility == Accessibility.Public && !method.IsGenericMethod);

    internal static MethodSymbol? Extraction(NamedTypeSymbol owner, string name, TypeSymbol payload, bool strict, bool unique = false)
    {
        MethodSymbol? found = null;
        foreach (var member in owner.GetMembers(name))
        {
            if (member is not MethodSymbol { IsStatic: false } method || !Visible(method, strict))
                continue;
            var parameters = method.Parameters;
            if (parameters.Length != 1 || parameters[0].RefKind != RefKind.Out ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean ||
                !SymbolEqualityComparer.Default.Equals(parameters[0].GetByRefElementType(), payload))
                continue;
            if (!unique)
                return method;
            if (found is not null)
                return null;
            found = method;
        }
        return found;
    }

    private static PropagationKind Kind(NamedTypeSymbol carrier) => carrier.Name switch
    {
        "Result" => PropagationKind.Result,
        OptionalFacts.TypeName => PropagationKind.Optional,
        _ => PropagationKind.Contract
    };

    private static PropagationInfo? ResolveUnion(NamedTypeSymbol carrier)
    {
        var kind = Kind(carrier);
        if (kind == PropagationKind.Contract ||
            carrier.TryGetUnion() is not { } union)
            return null;

        var result = kind == PropagationKind.Result;
        var success = result ? ResultFacts.OkCaseName : OptionalFacts.SomeCaseName;
        UnionCaseTypeSymbol? ok = null;
        UnionCaseTypeSymbol? error = result ? ResultFacts.FindFailureCase(union) : null;
        foreach (var variant in union.DeclaredCaseTypes)
        {
            if (variant.Name == success)
                ok ??= variant;
            else if (!result && variant.Name == OptionalFacts.NoneCaseName)
                error ??= variant;
            if (ok is not null && error is not null)
                break;
        }
        if (ok is null || error is null)
            return null;

        var outputs = ok.ConstructorParameters;
        var residuals = error.ConstructorParameters;
        if (outputs.Length != 1 || residuals.Length != (result ? 1 : 0))
            return null;
        return new PropagationInfo(kind, carrier, union, ok, error, outputs[0].Type,
            result ? residuals[0].Type : null, ok, ok.Name, error.Name, result);
    }
}
