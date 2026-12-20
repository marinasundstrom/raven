using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    public override Symbol? BindDeclaredSymbol(SyntaxNode node)
        => node switch
        {
            MethodDeclarationSyntax method => BindMethodSymbol(method),
            ConstructorDeclarationSyntax ctor => BindConstructorSymbol(ctor),
            ParameterlessConstructorDeclarationSyntax init => BindConstructorSymbol(init),
            InitializerBlockDeclarationSyntax block => BindInitBlockSymbol(block),
            FinallyDeclarationSyntax => FindDeclared<MethodSymbol>(node, "Finalize", MethodKind.Destructor),
            OperatorDeclarationSyntax op => OperatorFacts.TryGetUserDefinedOperatorInfo(op, out var info)
                ? FindDeclared<MethodSymbol>(op, info.MetadataName, MethodKind.UserDefinedOperator) : null,
            ConversionOperatorDeclarationSyntax conversion => OperatorFacts.TryGetConversionOperatorMetadataName(conversion, out var name)
                ? FindDeclared<MethodSymbol>(conversion, name, MethodKind.Conversion) : null,
            PropertyDeclarationSyntax property => FindDeclared<PropertySymbol>(property,
                ResolveExplicitInterfaceIdentifier(property.Identifier, property.ExplicitInterfaceSpecifier).ValueText),
            EventDeclarationSyntax evt => FindDeclared<EventSymbol>(evt,
                ResolveExplicitInterfaceIdentifier(evt.Identifier, evt.ExplicitInterfaceSpecifier).ValueText),
            IndexerDeclarationSyntax => FindDeclared<PropertySymbol>(node, "Item"),
            AccessorDeclarationSyntax accessor => BindAccessorSymbol(accessor),
            VariableDeclaratorSyntax variable => FindDeclared<FieldSymbol>(variable, variable.Identifier.ValueText),
            DelegateDeclarationSyntax del => FindDeclared<NamedTypeSymbol>(del, del.Identifier.ValueText),
            _ => base.BindDeclaredSymbol(node)
        };

    private TSymbol? FindDeclared<TSymbol>(SyntaxNode declaration, string name, MethodKind? methodKind = null)
        where TSymbol : class, Symbol
    {
        foreach (var member in _containingType.GetMembers(name))
        {
            if (member is not TSymbol candidate)
                continue;
            if (methodKind is { } kind && member is MethodSymbol method && method.MethodKind != kind)
                continue;
            if (member is PropertySymbol property && property.IsIndexer != (declaration is IndexerDeclarationSyntax))
                continue;
            if (member is NamedTypeSymbol type && type.TypeKind != TypeKind.Delegate)
                continue;
            if (Declares(candidate, declaration))
                return candidate;
        }

        return null;
    }

    private static bool Declares(Symbol? symbol, SyntaxNode declaration)
    {
        if (symbol is null)
            return false;

        foreach (var reference in symbol.DeclaringSyntaxReferences)
            if (reference.GetSyntax() == declaration)
                return true;

        return false;
    }

    private MethodSymbol? BindMethodSymbol(MethodDeclarationSyntax method)
    {
        var identifier = ResolveExplicitInterfaceIdentifier(method.Identifier, method.ExplicitInterfaceSpecifier);
        return FindDeclared<MethodSymbol>(method, identifier.Kind == SyntaxKind.SelfKeyword ? "Invoke" : identifier.ValueText);
    }

    private MethodSymbol? BindConstructorSymbol(MemberDeclarationSyntax declaration)
        => declaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.StaticKeyword)
            ? FindDeclared<MethodSymbol>(declaration, ".cctor", MethodKind.StaticConstructor)
            : FindDeclared<MethodSymbol>(declaration, ".ctor", MethodKind.Constructor);

    private MethodSymbol? BindInitBlockSymbol(InitializerBlockDeclarationSyntax block)
    {
        MethodSymbol? fallback = null;
        foreach (var member in _containingType.GetMembers(".ctor"))
        {
            if (member is not MethodSymbol { MethodKind: MethodKind.Constructor } constructor)
                continue;

            foreach (var reference in constructor.DeclaringSyntaxReferences)
            {
                var syntax = reference.GetSyntax();
                if (syntax is TypeDeclarationSyntax { ParameterList: not null })
                    return constructor;
                if (syntax == block)
                    fallback ??= constructor;
            }
        }

        return fallback;
    }

    private MethodSymbol? BindAccessorSymbol(AccessorDeclarationSyntax accessor)
    {
        var owner = accessor.Parent?.Parent;
        if (owner is not (BasePropertyDeclarationSyntax or EventDeclarationSyntax))
            return null;

        return BindDeclaredSymbol(owner) switch
        {
            PropertySymbol property when Declares(property.GetMethod, accessor) => property.GetMethod,
            PropertySymbol property when Declares(property.SetMethod, accessor) => property.SetMethod,
            EventSymbol evt when Declares(evt.AddMethod, accessor) => evt.AddMethod,
            EventSymbol evt when Declares(evt.RemoveMethod, accessor) => evt.RemoveMethod,
            _ => null
        };
    }
}
