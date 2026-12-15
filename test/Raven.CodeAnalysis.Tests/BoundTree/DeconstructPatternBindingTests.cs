using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class DeconstructPatternBindingTests
{
    [Theory]
    [InlineData("_, _, _", false, null, "ABC")]
    [InlineData("C: _, A: _, _", true, null, "CAB")]
    [InlineData("_, C: _, _", false, SyntaxKind.LetKeyword, "ACB")]
    [InlineData("B: _, _, _", true, SyntaxKind.None, "BAC")]
    public void BindsInSourceOrderAndReturnsParameterOrder(string source, bool extension, SyntaxKind? keyword, string order)
    {
        var services = new Services();
        var diagnostics = new DiagnosticBag();
        var result = DeconstructPatternBinding.Bind(services, diagnostics, Parse(source).Elements,
            services.Method(extension), services.Input, services.Narrowed, null, keyword);
        Assert.True(diagnostics.IsEmpty);
        Assert.Equal(order, string.Concat(services.Elements.Select(e => e.Type!.Name)));
        Assert.All(services.Elements, e => Assert.True(e.Designation));
        Assert.Equal("ABC", string.Concat(result.Arguments.Select(a => a.Type!.Name)));
        Assert.Same(services.Input, result.InputType);
        Assert.Same(services.Narrowed, result.ReceiverType);
        Assert.Same(services.Narrowed, result.NarrowedType);
        Assert.Equal(keyword is null, result.Designator is not null);
    }

    [Theory]
    [InlineData("_, A: _, C: _", "RAV1609", "A")]
    [InlineData("A: _, A: _, C: _", "RAV1609", "A")]
    [InlineData("A: _, receiver: _, C: _", "RAV1602", "Error")]
    [InlineData("A: _, b: _, C: _", "RAV1602", "Error")]
    public void InvalidNameBindsForRecoveryWithoutOverwritingSlots(string source, string id, string recoveryType)
    {
        var services = new Services();
        var diagnostics = new DiagnosticBag();
        var syntax = Parse(source);
        var result = DeconstructPatternBinding.Bind(services, diagnostics, syntax.Elements,
            services.Method(true), services.Input, null, null, SyntaxKind.None);
        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Equal(id, diagnostic.Id);
        Assert.Equal(syntax.Elements[1].NameColon!.Name.Span, diagnostic.Location.SourceSpan);
        Assert.False(services.Elements[1].Designation);
        Assert.Equal(recoveryType, services.Elements[1].Type!.Name);
        Assert.Same(services.Elements[0].Pattern, result.Arguments[0]);
        Assert.Equal(BoundExpressionReason.TypeMismatch, result.Arguments[1].Reason);
        Assert.Equal("B", result.Arguments[1].Type!.Name);
        Assert.Same(services.Elements[2].Pattern, result.Arguments[2]);
    }

    [Theory]
    [InlineData(null)]
    [InlineData(SyntaxKind.None)]
    public void ExcessUnnamedElementStillBindsForRecovery(SyntaxKind? keyword)
    {
        var services = new Services();
        var result = DeconstructPatternBinding.Bind(services, new DiagnosticBag(), Parse("B: _, _, _, _").Elements,
            services.Method(false), services.Input, services.Narrowed, null, keyword);
        Assert.Equal(3, result.Arguments.Length);
        Assert.Equal(4, services.Elements.Count);
        Assert.False(services.Elements[3].Designation);
        Assert.Same(keyword is null ? null : services.ErrorType, services.Elements[3].Type);
    }

    [Fact]
    public void MissingUnnamedElementUsesAccessibleParameterType()
    {
        var services = new Services();
        var result = DeconstructPatternBinding.Bind(services, new DiagnosticBag(), Parse("_, _").Elements,
            services.Method(true), services.Input, null, null, SyntaxKind.LetKeyword);
        Assert.Equal(2, services.Elements.Count);
        Assert.Equal(3, result.Arguments.Length);
        var missing = Assert.IsType<BoundDiscardPattern>(result.Arguments[2]);
        Assert.Equal("C", missing.Type!.Name);
        Assert.Equal(BoundExpressionReason.TypeMismatch, missing.Reason);
    }

    private static PositionalPatternSyntax Parse(string elements)
        => SyntaxTree.ParseText($"let ({elements}) = input").GetRoot().DescendantNodes()
            .OfType<PositionalPatternSyntax>().Single();

    private sealed class Services : DeconstructPatternServices
    {
        public TypeSymbol ErrorType { get; } = Named("A", "Example.Error");
        public TypeSymbol Input { get; } = Named("A", "Example.Input");
        public NamedTypeSymbol Narrowed { get; } = Named("A", "Example.Narrowed");
        public List<(TypeSymbol? Type, bool Designation, BoundPattern Pattern)> Elements { get; } = [];

        public MethodSymbol Method(bool extension)
        {
            Set(Narrowed, "get_Arity", 0);
            Set(Narrowed, "get_IsUnion", false);
            Set(Narrowed, "get_IsUnionCase", false);
            Set(Narrowed, "get_IsTupleType", false);
            Set(Narrowed, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
            var method = Make<MethodSymbol>(SymbolKind.Method, "Deconstruct");
            Set(method, "get_IsExtensionMethod", extension);
            Set(method, "get_ContainingType", extension ? Input : Narrowed);
            var parameters = ImmutableArray.CreateBuilder<ParameterSymbol>();
            if (extension)
                parameters.Add(Parameter("receiver", Narrowed));
            foreach (var name in new[] { "A", "B", "C" })
                parameters.Add(Parameter(name, Named("A", "Example." + name)));
            Set(method, "get_Parameters", parameters.ToImmutable());
            return method;
        }

        private static ParameterSymbol Parameter(string name, TypeSymbol type)
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
            Set(parameter, "get_Type", type);
            return parameter;
        }

        public TypeSymbol AccessibleType(TypeSymbol type, Location location) => type;

        public BoundPattern BindElement(PositionalPatternElementSyntax element, TypeSymbol? type,
            SyntaxKind? keyword, bool bindDesignation)
        {
            var pattern = new BoundDiscardPattern(type ?? ErrorType);
            Elements.Add((type, bindDesignation, pattern));
            return pattern;
        }

        public BoundDesignator? BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type)
        {
            Assert.Same(Narrowed, type);
            return new BoundDiscardDesignator(type);
        }
    }
}
