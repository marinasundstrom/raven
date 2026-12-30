using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    public MethodBinder BindInitDeclaration(ParameterlessConstructorDeclarationSyntax initDecl)
    {
        ReportPartialModifierNotSupported(initDecl.Modifiers, "init", _containingType.Name);
        ReportRedundantPublicModifierIfNeeded(initDecl.Modifiers);

        var isStatic = initDecl.Modifiers.Any(static m => m.Kind == SyntaxKind.StaticKeyword);
        ReportInstanceMemberInStaticTypeIfNeeded(
            isStatic,
            "init",
            initDecl.GetLocation());

        var kind = isStatic ? MethodKind.StaticConstructor : MethodKind.Constructor;
        var name = isStatic ? ".cctor" : ".ctor";
        var target = FindLifecycleMethod(name, kind) ?? CreateLifecycleMethod(initDecl, name, kind,
            isStatic ? Accessibility.Private : AccessibilityUtilities.DetermineAccessibility(initDecl.Modifiers, GetDefaultMemberAccessibility()));
        RequiredSemanticModel.RegisterMethodSymbol(initDecl, target);
        return new MethodBinder(target, this);
    }

    public MethodBinder BindInitBlockDeclaration(InitializerBlockDeclarationSyntax initBlockDecl)
    {
        ReportPartialModifierNotSupported(initBlockDecl.Modifiers, "primary initializer", _containingType.Name);

        foreach (var modifier in initBlockDecl.Modifiers)
        {
            if (modifier.Kind != SyntaxKind.UnsafeKeyword)
            {
                _diagnostics.ReportModifierNotValidOnMember(
                    modifier.Text,
                    "primary initializer",
                    _containingType.Name,
                    modifier.GetLocation());
            }
        }

        if (!TypeDeclaresPrimaryConstructor())
            _diagnostics.ReportPrimaryInitializerRequiresPrimaryConstructor(initBlockDecl.GetLocation());

        if (initBlockDecl.Parent is TypeDeclarationSyntax ownerTypeDecl)
        {
            var first = true;
            foreach (var member in ownerTypeDecl.Members)
            {
                if (member is not InitializerBlockDeclarationSyntax block)
                {
                    first = false;
                    continue;
                }

                var duplicate = block.SyntaxTree != initBlockDecl.SyntaxTree || block.Span != initBlockDecl.Span;
                if (!first || duplicate)
                    _diagnostics.ReportPrimaryInitializerMustBeFirstMember(initBlockDecl.GetLocation());
                if (duplicate)
                    _diagnostics.ReportPrimaryInitializerOnlyOneAllowed(initBlockDecl.GetLocation());
                break;
            }
        }

        var target = BindInitBlockSymbol(initBlockDecl) as SourceMethodSymbol ??
            CreateLifecycleMethod(initBlockDecl, ".ctor", MethodKind.Constructor, GetDefaultMemberAccessibility());
        return new MethodBinder(target, this);
    }

    public MethodBinder BindFinallyDeclaration(FinallyDeclarationSyntax finalDecl)
    {
        ReportPartialModifierNotSupported(finalDecl.Modifiers, "finally", _containingType.Name);
        ReportRedundantPublicModifierIfNeeded(finalDecl.Modifiers);

        var finalizer = FindLifecycleMethod("Finalize", MethodKind.Destructor);
        if (finalizer is null)
            finalizer = CreateLifecycleMethod(finalDecl, "Finalize", MethodKind.Destructor, Accessibility.ProtectedAndProtected);
        else if (!IsSameEffectiveDeclaration(finalizer, finalDecl))
            _diagnostics.ReportTypeAlreadyDefinesMember(_containingType.Name, "finally", finalDecl.GetLocation());

        return new MethodBinder(finalizer, this);
    }

    private SourceMethodSymbol? FindLifecycleMethod(string name, MethodKind kind)
    {
        foreach (var member in _containingType.GetMembers(name))
            if (member is SourceMethodSymbol method && method.MethodKind == kind && method.Parameters.IsEmpty)
                return method;

        return null;
    }

    private SourceMethodSymbol CreateLifecycleMethod(MemberDeclarationSyntax declaration, string name, MethodKind kind, Accessibility accessibility)
        => new SourceMethodSymbol(
            name,
            BindingRuntime.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty,
            _containingType,
            _containingType,
            CurrentNamespace!.AsSourceNamespace(),
            [declaration.GetLocation()],
            [declaration.GetReference()],
            isStatic: kind == MethodKind.StaticConstructor,
            methodKind: kind,
            isOverride: kind == MethodKind.Destructor,
            declaredAccessibility: accessibility);

    private bool TypeDeclaresPrimaryConstructor()
    {
        if (_containingType is SourceNamedTypeSymbol sourceType)
            return sourceType.HasPrimaryConstructorSyntax;

        foreach (var reference in _containingType.DeclaringSyntaxReferences)
            if (reference.GetSyntax() is TypeDeclarationSyntax { ParameterList: not null })
                return true;

        return false;
    }
}
