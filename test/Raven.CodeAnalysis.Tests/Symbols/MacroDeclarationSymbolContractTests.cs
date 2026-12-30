using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class MacroDeclarationSymbolContractTests
{
    [Fact]
    public void SourceDeclarationBuildsCanonicalOwnerAndExpansionMethod()
    {
        var macro = Create();
        Assert.Equal(SymbolKind.Macro, macro.Kind);
        Assert.Equal("Sample", macro.Name);
        Assert.True(macro.IsStatic);
        Assert.True(macro.DefinitionType.IsImplicitlyDeclared);
        Assert.True(macro.DefinitionType.IsClosed);
        Assert.Same(macro.DefinitionType, macro.ExpandMethod.ContainingType);
        Assert.Equal("Expand", macro.ExpandMethod.Name);
        Assert.False(macro.ExpandMethod.IsStatic);
        Assert.Same(macro.ExpandMethod, Assert.Single(macro.DefinitionType.GetMembers("Expand")));
        Assert.Same(macro, macro.Construct());
        Assert.Equal("typeArguments", Assert.Throws<ArgumentException>(() => macro.Construct(macro.ReturnType)).ParamName);
        Assert.Equal(MacroApplicationKind.Freestanding, macro.ApplicationKind);
        Assert.Equal(MacroInvocationTargets.Expression, macro.InvocationTargets);
        Assert.Equal(MacroKind.Freestanding, macro.MacroKind);
        Assert.Null(macro.TargetParameter);
        Assert.Null(macro.TargetName);
        Assert.Null(macro.ExpressionResultType);
        Assert.Same(macro, macro.Accept(new Visitor()));
        var replacement = Named("Test", "Replacement");
        macro.SetReturnType(replacement);
        Assert.Same(replacement, macro.ReturnType);
    }

    [Fact]
    public void ParameterBindingsAssignInvocationOrdinalsOnlyToValueAndSyntaxInputs()
    {
        var macro = Create();
        var roles = new[] { MacroParameterRole.Context, MacroParameterRole.Value, MacroParameterRole.TokenBody,
            MacroParameterRole.SyntaxInput, MacroParameterRole.AttachedTarget, MacroParameterRole.DeclarationInput, MacroParameterRole.None };
        var parameters = roles.Select((role, i) => new SourceParameterSymbol("p" + i, macro.ReturnType,
            macro.ExpandMethod, macro.DefinitionType, null, [], [], macroRole: role)).ToImmutableArray();
        macro.SetParameters(parameters);
        Assert.Equal(new int?[] { null, 0, null, 1, null, null, 2 }, macro.ParameterBindings.Select(b => b.InvocationArgumentOrdinal));
        Assert.Equal(new[] { MacroParameterSource.Context, MacroParameterSource.Value, MacroParameterSource.TokenBody,
            MacroParameterSource.SyntaxInput, MacroParameterSource.AttachedTarget, MacroParameterSource.DeclarationInput, MacroParameterSource.Value },
            macro.ParameterBindings.Select(b => b.Source));
        for (var i = 0; i < parameters.Length; i++)
        {
            Assert.Same(parameters[i], macro.ParameterBindings[i].Parameter);
            Assert.Equal(i, macro.ParameterBindings[i].DeclarationOrdinal);
        }
        macro.SetInvocationTargets(MacroInvocationTargets.Type);
        Assert.Equal(MacroInvocationTargets.Type, macro.InvocationTargets);
        macro.SetTarget(MacroTarget.Type, parameters[4]);
        Assert.Equal(MacroApplicationKind.Attached, macro.ApplicationKind);
        Assert.Equal(MacroKind.AttachedDeclaration, macro.MacroKind);
        Assert.Equal(MacroInvocationTargets.None, macro.InvocationTargets);
        Assert.Equal(MacroTarget.Type, macro.Targets);
        Assert.Equal("p4", macro.TargetName);
        Assert.Same(parameters[4], macro.TargetParameter);
        macro.SetParameters([]);
        Assert.Empty(macro.ParameterBindings);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ConstructionRebindsParametersAndAttachedTargetToConstructedExpansion(bool attached)
    {
        var original = Make<MacroDeclarationSymbol>(SymbolKind.Macro, "Generic");
        var definition = Named("Test", "Definition");
        var constructed = Named("Test", "Constructed");
        var argument = Named("Test", "Argument");
        var oldParameter = Make<ParameterSymbol>(SymbolKind.Parameter, "Old");
        var newParameter = Make<ParameterSymbol>(SymbolKind.Parameter, "New");
        var expand = Make<MethodSymbol>(SymbolKind.Method, "Expand");
        Set(expand, "get_Parameters", ImmutableArray.Create(newParameter));
        Set(expand, "get_ReturnType", argument);
        Set(constructed, "GetMembers", ImmutableArray.Create<Symbol>(expand));
        Set(definition, "Construct", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(argument, Assert.Single((TypeSymbol[])args![0]!));
            return constructed;
        }));
        Set(original, "get_DefinitionType", definition);
        Set(original, "get_Locations", ImmutableArray<Location>.Empty);
        Set(original, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(original, "get_DeclaredAccessibility", Accessibility.Public);
        Set(original, "get_Parameters", ImmutableArray.Create(oldParameter));
        Set(original, "get_TargetParameter", attached ? oldParameter : null);
        Set(original, "get_ParameterBindings", ImmutableArray.Create(new MacroParameterBinding(oldParameter, MacroParameterSource.Value, 0, 0)));
        var macro = new ConstructedMacroDeclarationSymbol(original, [argument]);
        Assert.Same(original, macro.OriginalDefinition);
        Assert.Same(constructed, macro.DefinitionType);
        Assert.Same(expand, macro.ExpandMethod);
        Assert.Same(argument, macro.ReturnType);
        var binding = Assert.Single(macro.ParameterBindings);
        Assert.Same(newParameter, binding.Parameter);
        Assert.Equal(0, binding.DeclarationOrdinal);
        Assert.Equal(0, binding.InvocationArgumentOrdinal);
        Assert.Same(attached ? newParameter : null, macro.TargetParameter);
        Assert.Same(macro, macro.Accept(new Visitor()));
    }

    private static SourceMacroSymbol Create()
    {
        var services = Make<SourceDeclarationServices>(SymbolKind.Namespace, "Services");
        var root = Named("Test", "Object");
        Set(root, "get_SpecialType", SpecialType.System_Object);
        Set(services, "GetSpecialType", root);
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "Test");
        return new SourceMacroSymbol(services, "Sample", root, ns, ns, [], [], Accessibility.Public);
    }

    private sealed class Visitor : SymbolVisitor<Symbol>
    {
        public override Symbol VisitMacro(MacroSymbol symbol) => symbol;
        public override Symbol DefaultVisit(Symbol symbol) => symbol;
    }
}
