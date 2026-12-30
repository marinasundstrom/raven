using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SynthesizedBodyDispatchTests
{
    private readonly MethodBodyFactoryServices _services = Make<MethodBodyFactoryServices>(SymbolKind.Namespace, "Services");
    private readonly Symbol _root = Make<Symbol>(SymbolKind.Namespace, "Root");
    private readonly NamedTypeSymbol _unit = Make<NamedTypeSymbol>(SymbolKind.Type, "Unit", TypeKind.Struct);
    private readonly NamedTypeSymbol _text = Make<NamedTypeSymbol>(SymbolKind.Type, "String", TypeKind.Class);

    public SynthesizedBodyDispatchTests()
    {
        Set(_services, "get_RecordCloneMethodName", "CopyForTarget");
        Set(_unit, "get_SpecialType", SpecialType.System_Unit);
        Set(_text, "get_SpecialType", SpecialType.System_String);
        Set(_services, "GetSpecialType", _text);
    }

    [Theory]
    [InlineData("CopyForTarget", TypeKind.Class, true)]
    [InlineData("<Clone>$", TypeKind.Class, false)]
    [InlineData("CopyForTarget", TypeKind.Struct, false)]
    public void CloneUsesTheTargetNameOnlyOnRecordClasses(string name, TypeKind kind, bool expected)
    {
        var owner = new SourceNamedTypeSymbol("Data", null, kind, _root, null, null, [], []);
        owner.RegisterRecordModifier(true);
        var copy = new SourceMethodSymbol(".ctor", _unit, [], owner, owner, null, [], [], false, MethodKind.Constructor);
        copy.SetParameters([new SourceParameterSymbol("original", owner, copy, owner, null, [], [])]);
        var clone = new SourceMethodSymbol(name, owner, [], owner, owner, null, [], [], false);
        var body = SynthesizedMethodBodyFactory.CreateBody(_services, clone);
        if (!expected)
        {
            Assert.Null(body);
            return;
        }

        var result = Assert.IsType<BoundReturnStatement>(Assert.Single(body!.Statements));
        Assert.Same(copy, Assert.IsType<BoundObjectCreationExpression>(result.Expression).Constructor);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyEmptyRecordsSynthesizeParameterlessDeconstruction(bool record)
    {
        var owner = new SourceNamedTypeSymbol("Data", null, TypeKind.Class, _root, null, null, [], []);
        owner.RegisterRecordModifier(record);
        var method = new SourceMethodSymbol("Deconstruct", _unit, [], owner, owner, null, [], [], false);
        var body = SynthesizedMethodBodyFactory.CreateBody(_services, method);
        if (record)
            Assert.IsType<BoundReturnStatement>(Assert.Single(body!.Statements));
        else
            Assert.Null(body);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CaseDisplayPreservesAnExplicitMethodDeclaration(bool declared)
    {
        var parent = new SourceUnionSymbol("Choice", _unit, TypeKind.Struct, _root, null, null, [], [], Accessibility.Public);
        var item = new SourceUnionCaseTypeSymbol("None", 0, parent, parent, _unit, TypeKind.Struct, parent, parent, null, [], [], Accessibility.Public);
        var tree = SyntaxTree.ParseText("class Data { func ToString() -> string => \"custom\" }");
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var method = new SourceMethodSymbol("ToString", _text, [], item, item, null, [], declared ? [syntax.GetReference()] : [], false);
        var body = SynthesizedMethodBodyFactory.CreateBody(_services, method);
        if (declared)
        {
            Assert.Null(body);
            return;
        }

        var result = Assert.IsType<BoundReturnStatement>(Assert.Single(body!.Statements));
        Assert.Equal("Choice.None", Assert.IsType<BoundLiteralExpression>(result.Expression).Value);
    }

    [Fact]
    public void AutoPropertyGetterReadsTheDesignatedBackingField()
    {
        var owner = new SourceNamedTypeSymbol("Data", null, TypeKind.Class, _root, null, null, [], []);
        var property = new SourcePropertySymbol("Value", _text, owner, owner, null, [], []);
        var storage = new SourceFieldSymbol("_value", _text, false, false, false, null, owner, owner, null, [], []);
        property.SetBackingField(storage);
        var getter = new SourceMethodSymbol("get_Value", _text, [], property, owner, null, [], [], false, MethodKind.PropertyGet);
        Assert.Null(SynthesizedMethodBodyFactory.CreateBody(_services, getter));

        property.MarkSynthesizedBackingFieldAccessors();
        var body = SynthesizedMethodBodyFactory.CreateBody(_services, getter);
        Assert.NotNull(body);
        var result = Assert.IsType<BoundReturnStatement>(Assert.Single(body!.Statements));
        Assert.Same(storage, Assert.IsType<BoundFieldAccess>(result.Expression).Field);
    }
}
