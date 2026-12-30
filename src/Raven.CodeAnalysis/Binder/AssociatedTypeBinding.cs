using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface IImportedAssociatedType
{
    ImmutableArray<string> AssociatedTypeNames { get; }
}

internal static class AssociatedTypeBinding
{
    internal static AssociatedTypeProjectionInfo Project(TypeSymbol receiver, NamedTypeSymbol view, string name)
        => new(receiver, new((NamedTypeSymbol)view.OriginalDefinition, name), view, view.TypeArguments[Slot(view, name)]);

    internal static (int Output, int Residual)? PropagationSlots(NamedTypeSymbol protocol, NamedTypeSymbol carrier, bool configured)
    {
        var arguments = protocol.TypeArguments;
        if (configured && arguments.Length == 2)
        {
            var names = DeclarationNames((NamedTypeSymbol)protocol.OriginalDefinition);
            if (names.Length != 2)
                return null;

            return (names[0], names[1]) switch
            {
                ("Output", "Residual") => (0, 1),
                ("Residual", "Output") => (1, 0),
                _ => null
            };
        }

        // CLR and earlier bridge contracts explicitly include the carrier type.
        return arguments.Length == 3 && SymbolEqualityComparer.Default.Equals(arguments[0], carrier)
            ? (1, 2)
            : null;
    }

    // Method witnesses follow the source-declared parameters in native signatures.
    // Explicit partial lists align with source parameters; a full ABI list remains valid.
    internal static int ExplicitArgumentOffset(MethodSymbol method, int supplied)
    {
        var parameters = method.TypeParameters;
        var count = parameters.Length;
        while (count > supplied && IsMethodWitness(parameters[count - 1], count - 1, parameters))
            count--;
        return count - supplied;
    }

    private static bool IsMethodWitness(TypeParameterSymbol candidate, int ordinal, ImmutableArray<TypeParameterSymbol> parameters)
    {
        if (!candidate.Name.StartsWith("__", StringComparison.Ordinal))
            return false;
        foreach (var receiver in parameters)
        {
            foreach (var bound in receiver.ConstraintTypes.OfType<NamedTypeSymbol>())
            {
                var names = DeclarationNames((NamedTypeSymbol)bound.OriginalDefinition);
                for (var slot = 0; slot < names.Length && slot < bound.TypeArguments.Length; slot++)
                {
                    if (!SymbolEqualityComparer.Default.Equals(candidate, bound.TypeArguments[slot]))
                        continue;
                    var prefix = MethodWitnessName(receiver.Name, ordinal, names[slot]);
                    if (candidate.Name.StartsWith(prefix, StringComparison.Ordinal) &&
                        candidate.Name.AsSpan(prefix.Length).IndexOfAnyExcept('_') < 0)
                        return true;
                }
            }
        }
        return false;
    }

    internal static string MethodWitnessName(string receiver, int ordinal, string member) =>
        $"__{receiver}_{ordinal}_{member}";

    internal static int Slot(NamedTypeSymbol view, string name) =>
        DeclarationNames((NamedTypeSymbol)view.OriginalDefinition).IndexOf(name);

    internal static ImmutableArray<string> DeclarationNames(NamedTypeSymbol definition)
    {
        if (definition is IImportedAssociatedType imported)
            return imported.AssociatedTypeNames;
        var requirements = DirectRequirements(definition);
        if (!requirements.IsEmpty)
            return [.. requirements.Select(name => name.Identifier.ValueText)];
        foreach (var attribute in definition.GetAttributes())
            if (SourceDeclarationName(attribute) is { } name)
                return [name];
        return [];
    }

    internal static ImmutableArray<IdentifierNameSyntax> DirectRequirements(NamedTypeSymbol definition) =>
        [.. definition.DeclaringSyntaxReferences.Select(reference => reference.GetSyntax())
            .OfType<InterfaceDeclarationSyntax>().SelectMany(declaration => declaration.Members)
            .OfType<AssociatedTypeMemberSyntax>().Where(member => member.Target is null)
            .Select(member => member.Name).OfType<IdentifierNameSyntax>()];

    internal static void ValidateMembers(IEnumerable<AssociatedTypeMemberSyntax> members, TargetPlatform target, DiagnosticBag diagnostics)
    {
        foreach (var member in members)
        {
            string? reason = member.Parent switch
            {
                _ when target != TargetPlatform.NeoCLR => "Associated type members require the neoCLR target.",
                _ when member.Modifiers.Count != 0 || member.AttributeLists.Count != 0 => "Associated type members do not accept modifiers or attributes.",
                InterfaceDeclarationSyntax contract when contract.TypeParameterList is not null ||
                    contract.Members.OfType<AssociatedTypeMemberSyntax>().Skip(2).Any() ||
                    contract.Members.OfType<AssociatedTypeMemberSyntax>().Count(m => m.Name.ToString() == member.Name.ToString()) > 1 ||
                    member is not { Name: IdentifierNameSyntax, Target: null } =>
                    "Declare one or two distinctly named unbound associated members in a non-generic interface.",
                InterfaceDeclarationSyntax => null,
                ClassDeclarationSyntax or StructDeclarationSyntax or RecordDeclarationSyntax or UnionDeclarationSyntax when
                    member.Target is not null && member.Name is IdentifierNameSyntax or AssociatedTypeSyntax => null,
                _ => "An implementation must bind its associated member with 'type Name = Target'."
            };
            if (reason is not null)
                diagnostics.ReportInvalidAssociatedMember(reason, member.GetLocation());
        }
    }

    internal static void ValidateConformances(IEnumerable<NamedTypeSymbol> views, BaseTypeDeclarationSyntax declaration, DiagnosticBag diagnostics)
    {
        Dictionary<NamedTypeSymbol, NamedTypeSymbol>? seen = null;
        foreach (var view in views)
        {
            if (view.OriginalDefinition is not NamedTypeSymbol owner ||
                DeclarationNames(owner) is not { IsEmpty: false } members)
                continue;
            seen ??= new(SymbolEqualityComparer.Default);
            if (seen.TryGetValue(owner, out var prior))
            {
                for (int i = 0; i < members.Length; i++)
                    if (!SymbolEqualityComparer.Default.Equals(prior.TypeArguments[i], view.TypeArguments[i]))
                        diagnostics.ReportInvalidAssociatedMember($"Conflicting bindings for {owner.Name}::{members[i]}.", declaration.Identifier.GetLocation());
            }
            else
                seen[owner] = view;
        }
    }

    internal static string? SourceDeclarationName(AttributeData attribute) =>
        attribute.AttributeClass?.ToFullyQualifiedMetadataName() == "Raven.Experimental.AssociatedTypeAttribute" &&
        attribute.ConstructorArguments is [{ Value: string name }] ? name : null;

    internal static string? ReceiverName(AssociatedTypeSyntax syntax) => syntax.Receiver switch
    {
        IdentifierNameSyntax id => id.Identifier.ValueText,
        QualifiedProjectionReceiverSyntax qualified => qualified.Receiver.Identifier.ValueText,
        _ => null
    };

    internal static ImmutableArray<NamedTypeSymbol> FindOwners(AssociatedTypeSyntax syntax, TypeSymbol? symbol)
    {
        if (symbol is not SourceTypeParameterSymbol receiver)
            return [];

        var qualifier = syntax.Receiver is QualifiedProjectionReceiverSyntax qualified
            ? string.Concat(qualified.Owner.DescendantTokens().Select(t => t.ValueText))
            : null;
        var owners = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        foreach (var reference in receiver.ConstraintTypeReferences)
        {
            if (!receiver.AssociatedBounds.TryGetValue(reference, out var view))
                continue;
            if (view.TypeKind == TypeKind.Interface && Slot(view, syntax.Member.ValueText) >= 0 &&
                (qualifier is null || view.OriginalDefinition.ToFullyQualifiedMetadataName().Split('`')[0] == qualifier))
                owners.Add(view);
        }
        return owners.ToImmutable();
    }
}
