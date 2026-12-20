using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class ClassDeclarationBinder(Binder parent, NamedTypeSymbol containingType, TypeDeclarationSyntax syntax)
    : TypeDeclarationBinder(parent, containingType, syntax)
{
    public void EnsureDefaultConstructor()
    {
        var type = ContainingSymbol;
        if (!type.IsStatic && !HasParameterlessConstructor(type))
        {
            if (!DeclaresConstructor(type, isStatic: false))
                SynthesizeConstructor(isStatic: false);
            else if (type.TypeKind == TypeKind.Struct)
                _ = new SynthesizedDefaultValueTypeConstructorSymbol(type, Compilation);
        }

        // A later partial declaration may own the initializer before its members are bound.
        var needsStaticConstructor = false;
        foreach (var member in type.GetMembers())
        {
            if (member is MethodSymbol { MethodKind: MethodKind.StaticConstructor })
                return;
            if (member is SourceFieldSymbol { IsStatic: true, Initializer: not null })
                needsStaticConstructor = true;
        }

        if (needsStaticConstructor && !DeclaresConstructor(type, isStatic: true))
            SynthesizeConstructor(isStatic: true);
    }

    private static bool HasParameterlessConstructor(NamedTypeSymbol type)
        => type.Constructors.Any(static constructor => !constructor.IsStatic && constructor.Parameters.Length == 0);

    private static bool DeclaresConstructor(NamedTypeSymbol type, bool isStatic)
    {
        foreach (var reference in type.DeclaringSyntaxReferences)
            if (reference.GetSyntax() is TypeDeclarationSyntax declaration &&
                ConstructorDeclarationFacts.Declares(declaration, isStatic))
                return true;

        return false;
    }

    private void SynthesizeConstructor(bool isStatic)
    {
        _ = new SourceMethodSymbol(
            isStatic ? ".cctor" : ".ctor",
            BindingRuntime.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty,
            ContainingSymbol,
            ContainingSymbol,
            CurrentNamespace.AsSourceNamespace(),
            [Syntax.GetLocation()],
            [Syntax.GetReference()],
            isStatic: isStatic,
            methodKind: isStatic ? MethodKind.StaticConstructor : MethodKind.Constructor,
            declaredAccessibility: isStatic ? Accessibility.Private : Accessibility.Public);
    }

    public void ValidateImplicitBaseConstructors()
    {
        var type = ContainingSymbol;
        if (type.IsStatic || type.IsValueType || type.BaseType is not { IsStatic: false, TypeKind: not TypeKind.Error } baseType)
            return;

        if (HasParameterlessConstructor(baseType))
            return;

        foreach (var member in type.Constructors)
        {
            if (member is not SourceMethodSymbol constructor)
                continue;

            if (constructor.IsStatic || constructor.HasConstructorInitializerSyntax || constructor.ConstructorInitializer is not null)
                continue;

            // Synthesized record copy constructors call the base copy constructor.
            if (type is SourceNamedTypeSymbol { IsRecord: true } && constructor.Parameters.Length == 1 &&
                SymbolEqualityComparer.Default.Equals(constructor.Parameters[0].Type, type))
            {
                continue;
            }

            var declaration = constructor.GetDeclaringTypeSyntax();
            if (declaration?.SyntaxTree != Syntax.SyntaxTree || declaration.Span != Syntax.Span)
                continue;

            _diagnostics.ReportNoOverloadForMethod(
                "constructor for type", baseType.Name, 0, constructor.Locations[0]);
        }
    }
}
