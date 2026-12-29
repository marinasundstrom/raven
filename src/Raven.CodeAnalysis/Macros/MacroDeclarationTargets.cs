using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static class MacroDeclarationTargets
{
    private static readonly ImmutableArray<MacroTarget> s_targets =
    [
        MacroTarget.Type, MacroTarget.Method, MacroTarget.Property, MacroTarget.Field,
        MacroTarget.Event, MacroTarget.Parameter, MacroTarget.Accessor, MacroTarget.Constructor
    ];

    private static TypeSymbol GetTargetSyntaxType(Compilation compilation, MacroTarget target)
    {
        var metadataName = target switch
        {
            MacroTarget.Type => "Raven.CodeAnalysis.Syntax.BaseTypeDeclarationSyntax",
            MacroTarget.Method => "Raven.CodeAnalysis.Syntax.MethodDeclarationSyntax",
            MacroTarget.Property => "Raven.CodeAnalysis.Syntax.PropertyDeclarationSyntax",
            MacroTarget.Field => "Raven.CodeAnalysis.Syntax.FieldDeclarationSyntax",
            MacroTarget.Event => "Raven.CodeAnalysis.Syntax.EventDeclarationSyntax",
            MacroTarget.Parameter => "Raven.CodeAnalysis.Syntax.ParameterSyntax",
            MacroTarget.Accessor => "Raven.CodeAnalysis.Syntax.AccessorDeclarationSyntax",
            MacroTarget.Constructor => "Raven.CodeAnalysis.Syntax.ConstructorDeclarationSyntax",
            _ => "Raven.CodeAnalysis.Syntax.SyntaxNode"
        };

        return compilation.GetTypeByMetadataName(metadataName)
            ?? compilation.ErrorTypeSymbol;
    }

    public static MacroTarget GetAttachedTarget(Compilation compilation, TypeSymbol type)
    {
        if (IsSyntaxType(compilation, type, "Raven.CodeAnalysis.Syntax.CaseDeclarationSyntax"))
            return MacroTarget.Type;

        foreach (var target in s_targets)
        {
            var targetType = GetTargetSyntaxType(compilation, target);
            if (SymbolEqualityComparer.Default.Equals(type, targetType) || type.IsDerivedFrom(targetType))
                return target;
        }

        return MacroTarget.None;
    }

    public static MacroInvocationTargets GetInvocationTargets(Compilation compilation, TypeSymbol type, TypeSyntax? syntax = null)
    {
        if (MacroParameterRoleFacts.IsExpressionSyntaxFacade(type))
            return MacroInvocationTargets.Expression;

        if (type is NamedTypeSymbol named)
        {
            var arguments = named.TypeArguments;
            if (arguments.Length == 1 &&
                compilation.GetTypeByMetadataName("Raven.CodeAnalysis.Syntax.SyntaxList`1") is NamedTypeSymbol list &&
                SymbolEqualityComparer.Default.Equals(named.OriginalDefinition, list) &&
                IsSyntaxType(compilation, arguments[0], "Raven.CodeAnalysis.Syntax.MemberDeclarationSyntax"))
            {
                return MacroInvocationTargets.NamespaceMember | MacroInvocationTargets.TypeMember;
            }

            if (syntax is UnionTypeSyntax)
            {
                var targets = MacroInvocationTargets.None;
                foreach (var member in arguments)
                    targets |= GetInvocationTargets(compilation, member);

                return targets;
            }
        }

        if (type is UnionSymbol union)
        {
            var targets = MacroInvocationTargets.None;
            foreach (var memberType in union.MemberTypes)
                targets |= GetInvocationTargets(compilation, memberType);

            if (targets != MacroInvocationTargets.None)
                return targets;
        }

        if (IsSyntaxType(compilation, type, "Raven.CodeAnalysis.Syntax.SyntaxNode", exact: true))
            return MacroInvocationTargets.AllSingleNode;
        if (IsSyntaxType(compilation, type, "Raven.CodeAnalysis.Syntax.ExpressionSyntax"))
            return MacroInvocationTargets.Expression;
        if (IsSyntaxType(compilation, type, "Raven.CodeAnalysis.Syntax.StatementSyntax"))
            return MacroInvocationTargets.Statement;
        if (IsSyntaxType(compilation, type, "Raven.CodeAnalysis.Syntax.MemberDeclarationSyntax"))
            return MacroInvocationTargets.NamespaceMember | MacroInvocationTargets.TypeMember;
        if (IsSyntaxType(compilation, type, "Raven.CodeAnalysis.Syntax.TypeSyntax"))
            return MacroInvocationTargets.Type;
        if (IsSyntaxType(compilation, type, "Raven.CodeAnalysis.Syntax.PatternSyntax"))
            return MacroInvocationTargets.Pattern;

        return MacroInvocationTargets.None;
    }

    private static bool IsSyntaxType(Compilation compilation, TypeSymbol type, string metadataName, bool exact = false)
    {
        var category = compilation.GetTypeByMetadataName(metadataName);
        return category is not null &&
            (SymbolEqualityComparer.Default.Equals(type, category) || (!exact && type.IsDerivedFrom(category)));
    }
}
