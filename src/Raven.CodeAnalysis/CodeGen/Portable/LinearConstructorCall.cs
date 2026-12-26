using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly record struct LinearConstructorCall(
    MethodSymbol? Target,
    ImmutableArray<BoundExpression> Arguments,
    bool IsSelf)
{
    internal bool ZeroesStorage => IsSelf &&
        Target?.OriginalDefinition?.UnderlyingSymbol is SynthesizedDefaultValueTypeConstructorSymbol;

    internal static bool TryResolve(MethodSymbol source, EmissionCapabilities? capabilities,
        out LinearConstructorCall call, [NotNullWhen(false)] out string? failure)
    {
        call = default;
        failure = null;
        if (source is SourceMethodSymbol { DelegatesToSameTypeConstructor: true, ConstructorInitializer: { } delegated })
        {
            var selfArguments = delegated.Arguments.ToImmutableArray();
            if (selfArguments.Length != delegated.Constructor.Parameters.Length)
            {
                failure = "self constructor argument shape";
                return false;
            }
            call = new(delegated.Constructor, selfArguments, true);
            return true;
        }

        if (source.MethodKind != MethodKind.Constructor ||
            source.ContainingType is not { IsReferenceType: true, BaseType: { } parent } owner)
            return true;
        if (parent.SpecialType == SpecialType.System_Object && !SourceTypePlan.IsSourceObjectRoot(parent) &&
            !(SourceTypePlan.TryCreate(owner, out var plan, capabilities) && plan is { HasImportedObjectBase: true }))
            return true;
        if (capabilities?.AllowsLocalClassInheritance != true)
        {
            failure = "class base initialization";
            return false;
        }

        MethodSymbol? target;
        var arguments = ImmutableArray<BoundExpression>.Empty;
        if (source is SourceMethodSymbol { ConstructorInitializer: { } initializer })
        {
            target = initializer.Constructor;
            arguments = initializer.Arguments.ToImmutableArray();
        }
        else if (source.DeclaringSyntaxReferences.IsEmpty &&
            owner is SourceNamedTypeSymbol { IsRecord: true } &&
            SynthesizedMemberSignatures.HasRecordSelfSignature(source, owner) &&
            (parent.OriginalDefinition is SourceNamedTypeSymbol { IsRecord: true } ||
             source.ContainingAssembly is SourceAssemblySymbol assembly &&
             SynthesizedMemberSignatures.FindRecordClone(parent, assembly.Services.RecordCloneMethodName) is not null))
        {
            target = SynthesizedMemberSignatures.FindAccessibleRecordCopyConstructor(parent, source);
            arguments = [new BoundParameterAccess(source.Parameters[0])];
        }
        else
        {
            target = FindParameterlessConstructor(parent);
        }

        if (target is null || !SymbolEqualityComparer.Default.Equals(target.ContainingType, parent))
        {
            failure = "direct base constructor unavailable";
            return false;
        }
        if (arguments.Length != target.Parameters.Length)
        {
            failure = "base constructor argument shape";
            return false;
        }
        call = new(target, arguments, false);
        return true;
    }

    private static MethodSymbol? FindParameterlessConstructor(NamedTypeSymbol parent)
    {
        MethodSymbol? found = null;
        foreach (var member in parent.GetMembers())
        {
            if (member is not MethodSymbol { IsStatic: false, MethodKind: MethodKind.Constructor, Parameters.IsEmpty: true } candidate)
                continue;
            if (found is not null)
                return null;

            found = candidate;
        }

        return found;
    }
}
