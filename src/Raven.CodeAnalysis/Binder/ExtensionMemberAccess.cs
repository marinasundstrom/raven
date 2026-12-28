using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class ExtensionMemberAccess
{
    internal static Accessibility Resolve(DiagnosticBag diagnostics, SyntaxTokenList modifiers, string kind, string name)
    {
        var access = Accessibility.Public;
        foreach (var modifier in modifiers)
        {
            switch (modifier.Kind)
            {
                case SyntaxKind.InternalKeyword:
                    access = Accessibility.Internal;
                    break;
                case SyntaxKind.PrivateKeyword or SyntaxKind.ProtectedKeyword or SyntaxKind.FileprivateKeyword:
                    diagnostics.ReportModifierNotValidOnMember(modifier.Text, kind, name, modifier.GetLocation());
                    break;
            }
        }
        return access;
    }
}
