using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class RuntimeResolverContractTests
{
    [Fact]
    public void ImportedFieldResolvesToItsDeclaredRuntimeType()
    {
        var generator = CreateGenerator();
        var text = generator.Compilation.GetTypeByMetadataName("System.String")!;
        var symbol = Assert.Single(text.GetMembers("Empty").OfType<FieldSymbol>());

        var field = generator.RuntimeSymbolResolver.GetFieldInfo(symbol);

        Assert.Equal(typeof(string), field.DeclaringType);
        Assert.Equal(typeof(string), field.FieldType);
        Assert.True(field.IsStatic);
        Assert.Same(string.Empty, field.GetValue(null));
    }

    [Fact]
    public void ConstructedFieldUsesTheClosedOwnerAndFieldType()
    {
        var generator = CreateGenerator();
        var compilation = generator.Compilation;
        var definition = compilation.GetTypeByMetadataName("System.ValueTuple`2")!;
        var pair = definition.Construct(compilation.GetSpecialType(SpecialType.System_Int32),
            compilation.GetSpecialType(SpecialType.System_String));
        var symbol = Assert.Single(pair.GetMembers("Item2").OfType<FieldSymbol>());

        var field = generator.RuntimeSymbolResolver.GetFieldInfo(symbol);

        Assert.Equal(typeof((int, string)), field.DeclaringType);
        Assert.Equal(typeof(string), field.FieldType);
        Assert.False(field.IsStatic);
        Assert.Equal("two", field.GetValue((1, "two")));
    }

    [Fact]
    public void ConstructedTypeUsesArgumentOrderAndTheCurrentEmission()
    {
        var first = CreateGenerator();
        var second = new CodeGenerator(first.Compilation);
        var pair = first.Compilation.GetTypeByMetadataName("System.ValueTuple`2")!;
        var parameters = pair.TypeParameters;
        var reversed = Assert.IsType<ConstructedNamedTypeSymbol>(pair.Construct(parameters[1], parameters[0]));
        first.CacheRuntimeTypeParameter(parameters[0], typeof(int));
        first.CacheRuntimeTypeParameter(parameters[1], typeof(string));
        second.CacheRuntimeTypeParameter(parameters[0], typeof(bool));
        second.CacheRuntimeTypeParameter(parameters[1], typeof(byte));

        Assert.Equal(typeof((string, int)), ConstructedTypeCodeGenResolver.GetTypeInfo(reversed, first).AsType());
        Assert.Equal(typeof((byte, bool)), ConstructedTypeCodeGenResolver.GetTypeInfo(reversed, second).AsType());
        Assert.Equal(typeof((string, int)), ConstructedTypeCodeGenResolver.GetTypeInfo(reversed, first).AsType());
    }

    [Fact]
    public void ResolverGuardsIdentifyInvalidInputs()
    {
        Assert.Throws<ArgumentNullException>("codeGen", () => new RuntimeTypeMap(null!));
        Assert.Throws<ArgumentNullException>("codeGenerator", () => new RuntimeSymbolResolver(null!));
        var generator = CreateGenerator();
        Assert.Throws<ArgumentNullException>("symbol", () =>
            generator.RuntimeTypeMap.TryResolveTypeParameter(null!, RuntimeTypeUsage.Signature, out _));
        Assert.Throws<ArgumentNullException>("fieldSymbol", () => generator.RuntimeSymbolResolver.GetFieldInfo(null!));
    }

    private static CodeGenerator CreateGenerator()
    {
        var compilation = Compilation.Create("RuntimeResolverContracts",
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(MetadataReference.CreateFromFile(typeof(object).Assembly.Location));
        return new CodeGenerator(compilation);
    }
}
