using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SynthesizedBodyRecordStorageTests
{
    [Fact]
    public void CopyPreservesPrivateInstanceStorageInDeclarationOrder()
    {
        var parent = Record("Parent");
        Field(parent, "inherited", parent);
        var owner = Record("Data", parent);
        var first = Field(owner, "first", owner);
        Field(owner, "shared", owner, isStatic: true);
        Field(owner, "constant", owner, isConst: true);
        var last = Field(owner, "last", owner);
        var source = ParameterFor(owner);
        var method = Method(owner, source);
        var services = Make<OperatorTypeProvider>(SymbolKind.Namespace, "Services");
        var unit = Make<NamedTypeSymbol>(SymbolKind.Type, "Unit", TypeKind.Struct);
        Set(services, "GetSpecialType", unit);

        var body = SynthesizedMethodBodyFactory.CreateRecordCopyConstructorBody(services, method, owner);
        Assert.Collection(body.Statements, statement => Check(statement, first), statement => Check(statement, last),
            statement => Assert.Null(Assert.IsType<BoundReturnStatement>(statement).Expression));

        void Check(BoundStatement statement, FieldSymbol expected)
        {
            var assignment = Assert.IsType<BoundFieldAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(statement).Expression);
            Assert.Same(expected, assignment.Field);
            Assert.Same(unit, assignment.UnitType);
            Assert.Same(owner, Assert.IsType<BoundSelfExpression>(assignment.Receiver).Type);
            var access = Assert.IsType<BoundFieldAccess>(assignment.Right);
            Assert.Same(expected, access.Field);
            Assert.Same(source, Assert.IsType<BoundParameterAccess>(access.Receiver).Parameter);
        }
    }

    [Fact]
    public void ConstructedStorageUsesTheSubstitutedField()
    {
        var definition = Record("Box");
        var parameter = new SourceTypeParameterSymbol("T", definition, definition, null, [], [], 0, 0, [], VarianceKind.None);
        definition.SetTypeParameters([parameter]);
        var field = Field(definition, "payload", parameter);
        var argument = Record("Element");
        var constructed = Assert.IsAssignableFrom<NamedTypeSymbol>(definition.Construct(argument));

        var projected = Assert.Single(SynthesizedMethodBodyFactory.GetRecordStorageFields(constructed, definition));
        Assert.Same(constructed, projected.ContainingType);
        Assert.Same(argument, projected.Type);
        Assert.Same(field, Assert.Single(SynthesizedMethodBodyFactory.GetRecordStorageFields(definition, definition)));
    }

    [Fact]
    public void FallbackDeconstructionVisitsEachRecordOnceEvenWithAnInvalidBaseCycle()
    {
        var parent = Record("Parent");
        var child = Record("Child", parent);
        var first = new SourcePropertySymbol("First", parent, parent, parent, null, [], []);
        var last = new SourcePropertySymbol("Last", child, child, child, null, [], []);
        parent.SetRecordProperties([first]);
        child.SetRecordProperties([first, last]);
        parent.SetBaseType(child);

        Assert.Collection(SynthesizedMethodBodyFactory.GetNominalDeconstructProperties(child),
            property => Assert.Same(first, property), property => Assert.Same(last, property));
        child.SetDeconstructProperties([last]);
        Assert.Same(last, Assert.Single(SynthesizedMethodBodyFactory.GetNominalDeconstructProperties(child)));
    }

    [Fact]
    public void CloneConstructsTheRecordFromSelf()
    {
        var owner = Record("Data");
        var copy = Method(owner, ParameterFor(owner));
        Set(copy, "get_MethodKind", MethodKind.Constructor);
        owner.AddMember(copy);

        var body = SynthesizedMethodBodyFactory.CreateRecordCloneBody(owner);
        var creation = Assert.IsType<BoundObjectCreationExpression>(Assert.IsType<BoundReturnStatement>(Assert.Single(body.Statements)).Expression);
        Assert.Same(copy, creation.Constructor);
        Assert.Same(owner, Assert.IsType<BoundSelfExpression>(Assert.Single(creation.Arguments)).Type);
    }

    [Fact]
    public void BaseEqualityIgnoresGenericAndByRefOverloads()
    {
        var parent = Make<NamedTypeSymbol>(SymbolKind.Type, "Parent", TypeKind.Class);
        Set(parent, "get_OriginalDefinition", Record("Parent"));
        Set(parent, "get_IsNullable", false);
        Set(parent, "get_SpecialType", SpecialType.None);
        var child = Record("Child", parent);
        var generic = Method(parent, ParameterFor(parent));
        Set(generic, "get_IsGenericMethod", true);
        var expected = Method(parent, ParameterFor(parent));
        Set(parent, "GetMembers", ImmutableArray.Create<Symbol>(generic, Method(parent, ParameterFor(parent, RefKind.Ref)), expected));

        Assert.Same(expected, SynthesizedMethodBodyFactory.GetRecordBaseMethod(Method(child), child, "Equals", 1));
    }

    private static SourceNamedTypeSymbol Record(string name, NamedTypeSymbol? parent = null)
    {
        var type = new SourceNamedTypeSymbol(name, parent, TypeKind.Class,
            Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], []);
        type.RegisterRecordModifier(true);
        return type;
    }

    private static SourceFieldSymbol Field(SourceNamedTypeSymbol owner, string name, TypeSymbol type,
        bool isStatic = false, bool isConst = false)
        => new(name, type, isStatic, false, isConst, null, owner, owner, null, [], [], declaredAccessibility: Accessibility.Private);

    private static ParameterSymbol ParameterFor(TypeSymbol type, RefKind refKind = RefKind.None)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "other");
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", refKind);
        return parameter;
    }

    private static MethodSymbol Method(NamedTypeSymbol owner, params ParameterSymbol[] parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Equals");
        Set(method, "get_Parameters", parameters.ToImmutableArray());
        Set(method, "get_ContainingType", owner);
        Set(method, "get_IsStatic", false);
        Set(method, "get_IsGenericMethod", false);
        return method;
    }
}
