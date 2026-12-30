using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    public DelegateDeclarationBinder BindDelegateDeclaration(DelegateDeclarationSyntax declaration)
    {
        var name = declaration.Identifier.ValueText;
        ReportMemberNameMatchesContainingTypeIfNeeded(name, declaration.Identifier.GetLocation());
        ReportPartialModifierNotSupported(declaration.Modifiers, "delegate", name);
        var symbol = BindDeclaredSymbol(declaration) as SourceNamedTypeSymbol ?? CreateDelegateContainer(declaration);
        var binder = new DelegateDeclarationBinder(this, symbol, declaration);
        CompleteDelegate(symbol, declaration, binder);
        return binder;
    }

    private SourceNamedTypeSymbol CreateDelegateContainer(DelegateDeclarationSyntax declaration)
    {
        var accessibility = AccessibilityUtilities.DetermineAccessibility(declaration.Modifiers,
            AccessibilityUtilities.GetDefaultTypeAccessibility(_containingType));
        var symbol = new SourceNamedTypeSymbol(declaration.Identifier.ValueText,
            BindingRuntime.GetSpecialType(SpecialType.System_MulticastDelegate), TypeKind.Delegate,
            _containingType, _containingType, CurrentNamespace!.AsSourceNamespace(),
            [declaration.GetLocation()], [declaration.GetReference()],
            isSealed: true, isAbstract: true, isStatic: false, declaredAccessibility: accessibility);
        TypeParameterInitializer.InitializeTypeParameters(symbol, declaration.TypeParameterList, declaration.ConstraintClauses);
        return symbol;
    }

    internal static void CompleteDelegate(SourceNamedTypeSymbol owner, DelegateDeclarationSyntax declaration, DelegateDeclarationBinder binder)
    {
        binder.EnsureTypeParameterConstraintTypesResolved(owner.TypeParameters);
        var diagnostics = binder.Diagnostics;
        ValidateTypeParameterConstraintAccessibility(owner.TypeParameters, owner.DeclaredAccessibility, owner.ContainingType,
            "delegate", owner.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat), diagnostics);

        // A discovery query can create the runtime members before diagnostics are enabled.
        var invoke = GetOrCreateDelegateInvoke(owner, declaration, binder, out var reused);
        ValidateDelegateSignatureAccessibility(owner, declaration, invoke, diagnostics);
        var syntax = declaration.ParameterList.Parameters;
        var seenOptional = false;
        for (var i = 0; i < syntax.Count; i++)
        {
            var parameter = syntax[i];
            if (parameter.TypeAnnotation is null)
                diagnostics.ReportParameterTypeAnnotationRequired(parameter.Identifier.ValueText, parameter.Identifier.GetLocation());
            var bound = invoke.Parameters[i];
            if (bound.ScopedKind == ScopedKind.ScopedValue)
                ParameterSyntaxUtilities.GetScopedKind(parameter, bound.Type, diagnostics);

            // Replay diagnostics from discovery without reevaluating valid defaults.
            if (reused)
            {
                if (bound.HasExplicitDefaultValue)
                    seenOptional = true;
                else if (seenOptional || parameter.DefaultValue is not null)
                    ParameterDefaults.Process(parameter, bound.Type, bound.Name, diagnostics, ref seenOptional, binder);
            }
        }
    }

    private static MethodSymbol GetOrCreateDelegateInvoke(SourceNamedTypeSymbol owner, DelegateDeclarationSyntax declaration,
        DelegateDeclarationBinder binder, out bool reused)
    {
        reused = true;
        foreach (var member in owner.GetDeclaredMembersWithoutEnsuring("Invoke"))
            if (member is MethodSymbol existing)
                return existing;

        reused = false;
        var compilation = binder.Compilation;
        var unit = compilation.GetSpecialType(SpecialType.System_Unit);
        var ns = owner.ContainingNamespace;
        var location = declaration.GetLocation();
        // SourceMethodSymbol registers itself on its containing type.
        var ctor = new SourceMethodSymbol(".ctor", unit, ImmutableArray<SourceParameterSymbol>.Empty,
            owner, owner, ns, [location], [], isStatic: false, methodKind: MethodKind.Constructor,
            declaredAccessibility: Accessibility.Public);
        ctor.SetParameters(ImmutableArray.Create(
            new SourceParameterSymbol("object", compilation.GetSpecialType(SpecialType.System_Object),
                ctor, owner, ns, [location], [], RefKind.None),
            new SourceParameterSymbol("method", compilation.GetSpecialType(SpecialType.System_IntPtr),
                ctor, owner, ns, [location], [], RefKind.None)));

        var result = declaration.ReturnType is { } clause
            ? ResolveTypeSyntaxForSignature(binder, clause.Type, RefKind.None) : unit;
        var invoke = new SourceMethodSymbol("Invoke", result, ImmutableArray<SourceParameterSymbol>.Empty,
            owner, owner, ns, [location], [], isStatic: false, methodKind: MethodKind.Ordinary,
            declaredAccessibility: Accessibility.Public);
        var syntax = declaration.ParameterList.Parameters;
        var parameters = ImmutableArray.CreateBuilder<SourceParameterSymbol>(syntax.Count);
        var seenOptional = false;
        foreach (var parameter in syntax)
        {
            var name = parameter.Identifier.ValueText;
            var refKind = ParameterSyntaxUtilities.GetRefKind(parameter);
            var declared = parameter.TypeAnnotation is { } annotation
                ? ResolveParameterTypeSyntaxForSignature(binder, annotation.Type, refKind) : compilation.ErrorTypeSymbol;
            var type = VariadicParameters.Normalize(compilation, parameter, declared, name, binder.Diagnostics, out var isVarParams);
            var value = ParameterDefaults.Process(parameter, type, name, binder.Diagnostics, ref seenOptional, binder);
            parameters.Add(new SourceParameterSymbol(name, type, invoke, owner, ns,
                [parameter.GetLocation()], [parameter.GetReference()], refKind,
                value.HasExplicitDefaultValue, value.ExplicitDefaultValue,
                isMutable: refKind is RefKind.Ref or RefKind.Out, isVarParams: isVarParams,
                scopedKind: ParameterSyntaxUtilities.GetScopedKind(parameter)));
        }

        invoke.SetParameters(parameters.MoveToImmutable());
        return invoke;
    }
}
