using System;

namespace Raven.CodeAnalysis.Syntax;

public static class AttributeSyntaxExtensions
{
    public static bool IsMacroAttribute(this AttributeSyntax attribute)
    {
        if (attribute is null)
            throw new ArgumentNullException(nameof(attribute));

        return attribute.Parent is AttributeListSyntax list &&
            list.HashToken.Kind == SyntaxKind.HashToken &&
            list.Attributes.Count > 0 &&
            list.Attributes[0] == attribute;
    }

    public static bool TryGetMacroName(this AttributeSyntax attribute, out string macroName)
        => TryGetMacroName((DeclarationAttachmentSyntax)attribute, out macroName);

    public static bool TryGetMacroName(this DeclarationAttachmentSyntax attribute, out string macroName)
    {
        if (attribute is null)
            throw new ArgumentNullException(nameof(attribute));

        if (attribute is AttributeSyntax ordinary && !ordinary.IsMacroAttribute())
        {
            macroName = string.Empty;
            return false;
        }

        macroName = GetNormalizedName(attribute.Name);
        return true;
    }

    private static string GetNormalizedName(TypeSyntax name)
        => name switch
        {
            IdentifierNameSyntax identifier => identifier.Identifier.ValueText,
            GenericNameSyntax generic => generic.Identifier.ValueText,
            QualifiedNameSyntax qualified => $"{GetNormalizedName(qualified.Left)}.{GetNormalizedName(qualified.Right)}",
            AliasQualifiedNameSyntax aliasQualified => $"{aliasQualified.Alias.Identifier.ValueText}::{GetNormalizedName(aliasQualified.Name)}",
            _ => name.ToString()
        };

    internal static int GetMacroArity(this TypeSyntax name)
        => name.TryGetMacroTypeArgumentList(out var typeArgumentList)
            ? typeArgumentList.Arguments.Count
            : 0;

    internal static bool TryGetMacroTypeArgumentList(
        this TypeSyntax name,
        out TypeArgumentListSyntax typeArgumentList)
    {
        switch (name)
        {
            case GenericNameSyntax generic:
                typeArgumentList = generic.TypeArgumentList;
                return true;
            case QualifiedNameSyntax qualified:
                return qualified.Right.TryGetMacroTypeArgumentList(out typeArgumentList);
            case AliasQualifiedNameSyntax aliasQualified:
                return aliasQualified.Name.TryGetMacroTypeArgumentList(out typeArgumentList);
            default:
                typeArgumentList = null!;
                return false;
        }
    }

    public static bool TryGetMacroName(this FreestandingMacroExpressionSyntax macroExpression, out string macroName)
    {
        if (macroExpression is null)
            throw new ArgumentNullException(nameof(macroExpression));

        macroName = GetNormalizedName(macroExpression.Name);
        return !string.IsNullOrWhiteSpace(macroName);
    }

    public static bool TryGetMacroName(this FreestandingMacroMemberDeclarationSyntax macroInvocation, out string macroName)
    {
        if (macroInvocation is null)
            throw new ArgumentNullException(nameof(macroInvocation));

        macroName = GetNormalizedName(macroInvocation.Name);
        return !string.IsNullOrWhiteSpace(macroName);
    }

    public static bool TryGetMacroName(this FreestandingMacroDeclarationSyntax macroDeclaration, out string macroName)
    {
        if (macroDeclaration is null)
            throw new ArgumentNullException(nameof(macroDeclaration));

        macroName = GetNormalizedName(macroDeclaration.Name);
        return !string.IsNullOrWhiteSpace(macroName);
    }
}
