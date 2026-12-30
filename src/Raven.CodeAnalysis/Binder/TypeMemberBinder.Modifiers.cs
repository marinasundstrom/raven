using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private bool IsExtensionContainer => _extensionReceiverTypeSyntax is not null && _containingType is SourceNamedTypeSymbol { IsExtensionDeclaration: true };

    private bool IsNamespaceMembersContainer => _containingType is SynthesizedNamespaceMembersClassSymbol;

    private Accessibility GetDefaultMemberAccessibility()
        => IsNamespaceMembersContainer
            ? Accessibility.Internal
            : Accessibility.Public;

    private void ReportRedundantPublicModifierIfNeeded(SyntaxTokenList modifiers)
    {
        foreach (var modifier in modifiers)
        {
            if (modifier.Kind != SyntaxKind.PublicKeyword)
                continue;

            _diagnostics.ReportPublicModifierRedundant(modifier.GetLocation());
            break;
        }
    }

    private void ReportOpenMemberModifier(SyntaxTokenList modifiers, string memberKind, string memberName)
    {
        foreach (var modifier in modifiers)
        {
            if (modifier.IsKind(SyntaxKind.OpenKeyword))
                _diagnostics.ReportModifierNotValidOnMember("open", memberKind, memberName, modifier.GetLocation());
        }
    }

    private void ReportMemberHidingIfNeeded(Symbol? hiddenMember, string memberName, bool hasNewModifier, Location location)
    {
        if (hiddenMember is null || hasNewModifier)
            return;

        _diagnostics.ReportMemberHidesInheritedMember(
            GetMemberDisplayName(memberName),
            GetMemberDisplayName(hiddenMember.ContainingType, hiddenMember.Name),
            location);
    }

    private static SyntaxToken ResolveExplicitInterfaceIdentifier(
        SyntaxToken identifier,
        ExplicitInterfaceSpecifierSyntax? explicitInterfaceSpecifier)
    {
        if (identifier.Kind == SyntaxKind.None && explicitInterfaceSpecifier is not null)
            return explicitInterfaceSpecifier.Identifier;

        return identifier;
    }

    private string GetMemberDisplayName(string memberName)
        => GetMemberDisplayName(_containingType, memberName);

    private static string GetMemberDisplayName(NamedTypeSymbol? owner, string memberName)
        => owner is null ? memberName : $"{owner.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat)}.{memberName}";

    private static string GetMethodKindDisplay(MethodKind methodKind)
    {
        return methodKind switch
        {
            MethodKind.Constructor => "constructor",
            MethodKind.UserDefinedOperator => "operator",
            _ => "method",
        };
    }

    private void ValidateAbstractMemberInNonAbstractType(bool isAbstract, string memberName, Location location)
    {
        if (!isAbstract || _containingType.TypeKind != TypeKind.Class || _containingType.IsAbstract)
            return;

        var typeName = _containingType.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat);
        _diagnostics.ReportAbstractMemberInNonAbstractType($"{typeName}.{memberName}", typeName, location);
    }

    private void ReportInstanceMemberInStaticTypeIfNeeded(
        bool isStaticMember,
        string memberName,
        Location location)
    {
        if (!_containingType.IsStatic || isStaticMember)
            return;

        _diagnostics.ReportStaticClassCannotContainInstanceMember(
            _containingType.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat),
            memberName,
            location);
    }

    private void ReportPartialModifierNotSupported(
        SyntaxTokenList modifiers,
        string memberKind,
        string memberName)
    {
        foreach (var modifier in modifiers)
        {
            if (!modifier.IsKind(SyntaxKind.PartialKeyword))
                continue;

            _diagnostics.ReportModifierNotValidOnMember("partial", memberKind, memberName, modifier.GetLocation());
        }
    }

    private void ReportInvalidNamespaceMemberModifiers(
        SyntaxTokenList modifiers,
        string memberKind,
        string memberName,
        bool allowExtern = false)
    {
        foreach (var modifier in modifiers)
        {
            if (modifier.Kind is SyntaxKind.PublicKeyword or SyntaxKind.InternalKeyword or SyntaxKind.FileprivateKeyword ||
                (allowExtern && modifier.IsKind(SyntaxKind.ExternKeyword)))
                continue;

            _diagnostics.ReportModifierNotValidOnMember(modifier.Text, $"top-level {memberKind}", memberName, modifier.GetLocation());
        }
    }

    private static bool HasFileScopeModifier(SyntaxTokenList modifiers)
        => modifiers.Any(static modifier => modifier.Kind == SyntaxKind.FileprivateKeyword);

    private void ValidateInterfaceMemberAccessibility(
        Accessibility accessibility, bool hasBody, bool isStatic, bool isAbstract,
        ref bool isVirtual, bool isSealed, string name, Location location)
    {
        if (_containingType.TypeKind != TypeKind.Interface)
            return;

        if (accessibility == Accessibility.Private)
        {
            if (!hasBody || isAbstract || isVirtual || isSealed)
                _diagnostics.ReportModifierNotValidOnMember("private", "interface member", name, location);
            isVirtual = false;
        }
        else if (!isStatic && hasBody && !isAbstract && !isSealed)
        {
            isVirtual = true;
        }
    }

    private void ValidateInheritanceModifiers(
        ref bool isAbstract,
        ref bool isVirtual,
        bool isOverride,
        ref bool isSealed,
        bool isStatic,
        string memberName,
        Location location)
    {
        if (isVirtual && isOverride)
        {
            _diagnostics.ReportInvalidMemberModifierCombination(memberName, "virtual", "override", location);
            isVirtual = false;
        }

        if (isAbstract && isVirtual)
        {
            _diagnostics.ReportInvalidMemberModifierCombination(memberName, "abstract", "virtual", location);
            isVirtual = false;
        }

        if (isAbstract && isSealed)
        {
            _diagnostics.ReportInvalidMemberModifierCombination(memberName, "abstract", "sealed", location);
            isSealed = false;
        }

        if (isAbstract && isStatic && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportInvalidMemberModifierCombination(memberName, "abstract", "static", location);
            isAbstract = false;
        }
    }

    private void ReportMemberNameMatchesContainingTypeIfNeeded(string memberName, Location location)
    {
        if (string.Equals(memberName, _containingType.Name, StringComparison.Ordinal))
            _diagnostics.ReportMemberNameCannotMatchContainingType(memberName, _containingType.Name, location);
    }
}
