using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis.Symbols;

internal sealed partial class SourceMacroSymbol : SourceSymbol, MacroDeclarationSymbol
{
    private MacroTarget _targets;
    private string? _targetName = null;
    private ParameterSymbol? _targetParameter = null;
    private bool _isAttached;
    private MacroInvocationTargets _invocationTargets = MacroInvocationTargets.Expression;
    private ImmutableArray<MacroParameterBinding> _parameterBindings = [];

    public SourceMacroSymbol(
        SourceDeclarationServices services,
        string name,
        TypeSymbol returnType,
        Symbol containingSymbol,
        NamespaceSymbol containingNamespace,
        Location[] locations,
        SyntaxReference[] declaringSyntaxReferences,
        Accessibility declaredAccessibility)
        : base(
            SymbolKind.Macro,
            name,
            containingSymbol,
            containingType: null,
            containingNamespace,
            locations,
            declaringSyntaxReferences,
            declaredAccessibility)
    {
        DefinitionType = new SynthesizedMacroDefinitionTypeSymbol(
            services,
            name,
            containingNamespace,
            locations,
            declaringSyntaxReferences,
            declaredAccessibility);
        ExpandMethod = new SourceMethodSymbol(
            "Expand",
            returnType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            DefinitionType,
            DefinitionType,
            containingNamespace,
            locations,
            declaringSyntaxReferences,
            isStatic: false,
            methodKind: MethodKind.Ordinary,
            declaredAccessibility: Accessibility.Public);
    }

    public override string MetadataName => Name;

    public override bool IsStatic => true;

    public override bool CanBeReferencedByName => true;

    public MacroApplicationKind ApplicationKind =>
        _isAttached
            ? MacroApplicationKind.Attached
            : MacroApplicationKind.Freestanding;

    public MacroInvocationTargets InvocationTargets =>
        _isAttached
            ? MacroInvocationTargets.None
            : _invocationTargets;

    public TypeSymbol? ExpressionResultType =>
        ReturnType is NamedTypeSymbol { TypeArguments.Length: 1 } namedType &&
        MacroParameterRoleFacts.IsExpressionSyntaxFacade(namedType)
            ? namedType.TypeArguments[0]
            : null;

    public MacroKind MacroKind =>
        _isAttached
            ? MacroKind.AttachedDeclaration
            : MacroKind.Freestanding;

    public MacroTarget Targets => _targets;

    public string? TargetName => _targetName;

    public ParameterSymbol? TargetParameter => _targetParameter;

    public NamedTypeSymbol DefinitionType { get; }

    internal SourceMethodSymbol SourceExpandMethod => (SourceMethodSymbol)ExpandMethod;

    public MethodSymbol ExpandMethod { get; }

    public TypeSymbol ReturnType => ExpandMethod.ReturnType;

    public ImmutableArray<ParameterSymbol> Parameters => ExpandMethod.Parameters;

    public ImmutableArray<TypeParameterSymbol> TypeParameters => DefinitionType.TypeParameters;

    public ImmutableArray<TypeSymbol> TypeArguments => DefinitionType.TypeArguments;

    public ImmutableArray<MacroParameterBinding> ParameterBindings => _parameterBindings;

    public MacroDeclarationSymbol OriginalDefinition => this;

    public MacroDeclarationSymbol Construct(params TypeSymbol[] typeArguments)
    {
        if (typeArguments.Length != DefinitionType.Arity)
        {
            throw new ArgumentException(
                $"Macro '{Name}' expects {DefinitionType.Arity} type arguments but received {typeArguments.Length}.",
                nameof(typeArguments));
        }

        return typeArguments.Length == 0
            ? this
            : new ConstructedMacroDeclarationSymbol(this, typeArguments.ToImmutableArray());
    }

    internal void SetReturnType(TypeSymbol returnType)
    {
        SourceExpandMethod.SetReturnType(returnType);
    }

    internal void SetInvocationTargets(MacroInvocationTargets invocationTargets)
    {
        _invocationTargets = invocationTargets;
    }

    internal void SetParameters(ImmutableArray<SourceParameterSymbol> parameters)
    {
        SourceExpandMethod.SetParameters(parameters);

        var bindings = ImmutableArray.CreateBuilder<MacroParameterBinding>(parameters.Length);
        var invocationOrdinal = 0;
        for (var declarationOrdinal = 0; declarationOrdinal < parameters.Length; declarationOrdinal++)
        {
            var parameter = parameters[declarationOrdinal];
            var source = parameter.MacroRole switch
            {
                MacroParameterRole.SyntaxInput => MacroParameterSource.SyntaxInput,
                MacroParameterRole.Context => MacroParameterSource.Context,
                MacroParameterRole.TokenBody => MacroParameterSource.TokenBody,
                MacroParameterRole.AttachedTarget => MacroParameterSource.AttachedTarget,
                MacroParameterRole.DeclarationInput => MacroParameterSource.DeclarationInput,
                _ => MacroParameterSource.Value,
            };
            var acceptsInvocationArgument = source is
                MacroParameterSource.Value or MacroParameterSource.SyntaxInput;
            int? argumentOrdinal = acceptsInvocationArgument ? invocationOrdinal : null;
            if (acceptsInvocationArgument)
                invocationOrdinal++;
            bindings.Add(new MacroParameterBinding(parameter, source, declarationOrdinal, argumentOrdinal));
        }

        _parameterBindings = bindings.MoveToImmutable();
    }

    internal void SetTypeParameters(ImmutableArray<TypeParameterSymbol> typeParameters)
    {
        ((SourceNamedTypeSymbol)DefinitionType).SetTypeParameters(typeParameters);
    }

    internal void SetTarget(
        MacroTarget targets,
        SourceParameterSymbol targetParameter)
    {
        _isAttached = true;
        _targets = targets;
        _targetName = targetParameter.Name;
        _targetParameter = targetParameter;
    }
}
