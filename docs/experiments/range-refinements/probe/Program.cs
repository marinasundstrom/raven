using Raven.CodeAnalysis;
using Raven.CodeAnalysis.NeoClr;
using Raven.CodeAnalysis.Syntax;

var workspace = RavenWorkspace.Create(projectSystemService: new MsBuildProjectSystemService(
    RavenProjectConventions.Default, false, null, null, metadataProvider: new NeoClrProjectMetadataProvider()));
var compilation = workspace.GetCompilation(workspace.OpenProject(args[0]));
if (args.Skip(1).Contains("--signature-ranges"))
{
    var owner = compilation.GetTypeByMetadataName("Demo.Progress.Progress")!;
    var declaration = compilation.GetTypeByMetadataName("Demo.Progress.Percentage")!;
    foreach (var name in new[] { "Named", "Inline" })
    {
        var member = owner.GetMembers(name).OfType<MethodSymbol>().Single();
        if (member.ReturnType.SpecialType != SpecialType.System_Int32 ||
            member.Parameters.Single().Type.SpecialType != SpecialType.System_Int32)
            throw new Exception($"Expected two Int32 slots on {member}");
        foreach (var attributes in new[] { member.GetReturnTypeAttributes(), member.Parameters[0].GetAttributes() })
        {
            var contract = Compilation.GetSignatureRange(attributes);
            if (contract?.Range != new Int32RangeRefinement(0, 100) ||
                (name == "Named" ? !SymbolEqualityComparer.Default.Equals(contract.Value.Declaration, declaration) : contract.Value.Declaration != null) ||
                attributes.Single().ConstructorArguments.Length != 4)
                throw new Exception($"Incorrect imported refinement on {name}: {contract}, arguments={attributes.Single().ConstructorArguments.Length}");
        }
    }
    foreach (var name in new[] { "NamedField", "InlineField", "SharedField", "PlainField" })
    {
        var field = owner.GetMembers(name).OfType<FieldSymbol>().Single();
        var attributes = field.GetAttributes();
        var contract = Compilation.GetSignatureRange(attributes);
        if (field.Type.SpecialType != SpecialType.System_Int32 || (name == "PlainField" ? contract != null :
            contract?.Range != new Int32RangeRefinement(0, 100) ||
            (name == "NamedField" ? !SymbolEqualityComparer.Default.Equals(contract.Value.Declaration, declaration)
                                  : contract.Value.Declaration != null) ||
            attributes.Single().ConstructorArguments.Length != 4))
            throw new Exception($"Incorrect imported field {name}: {contract}");
    }
    foreach (var name in new[] { "NamedLevel", "InlineLevel", "Unrestricted" })
    {
        var property = owner.GetMembers(name).OfType<PropertySymbol>().Single();
        if (property.Type.SpecialType != SpecialType.System_Int32)
            throw new Exception($"Expected Int32 property {name}");
        foreach (var slot in new[] { property.GetAttributes(), property.GetMethod!.GetReturnTypeAttributes(),
                     property.SetMethod!.Parameters.Single().GetAttributes() })
        {
            var contract = Compilation.GetSignatureRange(slot);
            if (name == "Unrestricted" ? contract != null :
                contract?.Range != new Int32RangeRefinement(0, 100) ||
                (name == "NamedLevel" ? !SymbolEqualityComparer.Default.Equals(contract.Value.Declaration, declaration)
                                      : contract.Value.Declaration != null))
                throw new Exception($"Incorrect imported property contract on {name}: {contract}");
        }
    }
    var logical = compilation.PrepareRangeSignatures().Logical;
    var imported = logical.GetTypeByMetadataName("Demo.Progress.Progress")!;
    var percentage = logical.GetTypeByMetadataName("Demo.Progress.Percentage")!;
    var named = imported.GetMembers("Named").OfType<MethodSymbol>().Single();
    foreach (var projected in new[] { named.ReturnType, named.Parameters.Single().Type,
                 imported.GetMembers("NamedField").OfType<FieldSymbol>().Single().Type,
                 imported.GetMembers("NamedLevel").OfType<PropertySymbol>().Single().Type })
        if (!SymbolEqualityComparer.Default.Equals(projected, percentage))
            throw new Exception($"Expected imported nominal Percentage, got {projected}");
    Console.WriteLine("Named and inline parameter and return slots verified from the imported library.");
    return;
}
var tree = compilation.SyntaxTrees.Single(t => Path.GetFileName(t.FilePath) == "Consumer.rvn");
var model = compilation.GetSemanticModel(tree);
var annotation = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
    .Single(id => id.Identifier.ValueText == "Percentage");
var type = model.GetTypeInfo(annotation).Type!;
var method = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
    .Select(call => model.GetSymbolInfo(call).Symbol).OfType<MethodSymbol>().First(m => m.Name == "Read");
if (type.ContainingAssembly.Name != "Contracts" ||
    !SymbolEqualityComparer.Default.Equals(type, method.Parameters[0].Type) ||
    Compilation.GetInt32RangeRefinement(type) != new Int32RangeRefinement(0, 100))
    throw new Exception($"Unexpected imported range on {method}: {type}");
Console.WriteLine("Semantic model: Contracts Percentage, inclusive Int32 range [0, 100].");
