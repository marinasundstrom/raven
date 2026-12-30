using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class AttributeBindingTests : CompilationTestBase
{
    [Fact]
    public void AttributeNameIsResolvedFromImports()
    {
        const string source = """
import System.*

[Obsolete("use new")]
class C { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var classDeclaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var type = (NamedTypeSymbol)model.GetDeclaredSymbol(classDeclaration)!;

        var attribute = Assert.Single(type.GetAttributes());

        Assert.Equal("ObsoleteAttribute", attribute.AttributeClass?.Name);
        Assert.Equal("use new", attribute.ConstructorArguments.Single().Value);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void AttributeNameWithoutSuffix_BindsToAttributeType()
    {
        const string source = """
import System.*

[Obsolete]
class C { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var classDeclaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var type = (NamedTypeSymbol)model.GetDeclaredSymbol(classDeclaration)!;

        var attribute = Assert.Single(type.GetAttributes());

        Assert.Equal("ObsoleteAttribute", attribute.AttributeClass?.Name);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void AttributeNameWithoutSuffix_PrefersAttributeOverNonAttributeType()
    {
        const string source = """
import System.Text.Json.*
import System.Text.Json.Serialization.*

[JsonConverter(typeof(JsonConverterFactory))]
class C { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var classDeclaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var type = (NamedTypeSymbol)model.GetDeclaredSymbol(classDeclaration)!;

        var attribute = Assert.Single(type.GetAttributes());
        Assert.Equal("JsonConverterAttribute", attribute.AttributeClass?.Name);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void GenericAttributeNameWithoutSuffix_BindsTypeArguments()
    {
        const string source = """
import System.*

class MyAttribute<T> : System.Attribute
{
    init(value: int) { }
}

[My<int>(42)]
class C { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var classDeclaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>()
            .Single(static c => c.Identifier.ValueText == "C");
        var type = (NamedTypeSymbol)model.GetDeclaredSymbol(classDeclaration)!;

        var attribute = Assert.Single(type.GetAttributes());
        var attributeClass = attribute.AttributeClass;

        Assert.Equal("MyAttribute", attributeClass?.Name);
        Assert.Single(attributeClass!.TypeArguments);
        Assert.Equal(SpecialType.System_Int32, attributeClass.TypeArguments[0].SpecialType);
        Assert.Equal(42, attribute.ConstructorArguments.Single().Value);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void NestedAttributeName_SelectsSourceTypeByAuthoredArity()
    {
        const string source = """
import System.*

class Outer {
    class MarkerAttribute : Attribute { }
    class MarkerAttribute<T> : Attribute { }
}

[Outer.Marker]
class Plain { }

[Outer.Marker<int>]
class Generic { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declarations = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>()
            .Where(static declaration => declaration.Identifier.ValueText is "Plain" or "Generic")
            .ToArray();

        var plain = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declarations[0]));
        Assert.Equal(0, Assert.Single(plain.GetAttributes()).AttributeClass?.Arity);

        var generic = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declarations[1]));
        Assert.Equal(1, Assert.Single(generic.GetAttributes()).AttributeClass?.Arity);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void NestedAttributeName_SelectsReferencedTypeByAuthoredArity()
    {
        const string source = """
[Raven.CodeAnalysis.Semantics.Tests.NestedArityMetadataFixtures.Outer.Marker]
class Plain { }

[Raven.CodeAnalysis.Semantics.Tests.NestedArityMetadataFixtures.Outer.Marker<int>]
class Generic { }
""";

        var (compilation, tree) = CreateCompilation(
            source,
            references:
            [
                .. GetMetadataReferences(),
                MetadataReference.CreateFromFile(typeof(NestedArityMetadataFixtures).Assembly.Location),
            ]);
        var model = compilation.GetSemanticModel(tree);
        var declarations = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().ToArray();

        var plain = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declarations[0]));
        Assert.Equal(0, Assert.Single(plain.GetAttributes()).AttributeClass?.Arity);

        var generic = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declarations[1]));
        Assert.Equal(1, Assert.Single(generic.GetAttributes()).AttributeClass?.Arity);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void AttributeNameIsResolvedAfterTopLevelStatements()
    {
        const string source = """
import System.*
import System.Console.*

Console.WriteLine("Test");

[Obsolete("Hello")]
class Foo { }
""";

        var (compilation, tree) = CreateCompilation(source, new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var classDeclaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var type = (NamedTypeSymbol)model.GetDeclaredSymbol(classDeclaration)!;

        var attribute = Assert.Single(type.GetAttributes());

        Assert.Equal("ObsoleteAttribute", attribute.AttributeClass?.Name);
        Assert.Equal("Hello", attribute.ConstructorArguments.Single().Value);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void TypeAttributes_AreNotAppliedToSynthesizedConstructors()
    {
        const string source = """
import System.*

[Obsolete]
class C { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var classDeclaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var type = (NamedTypeSymbol)model.GetDeclaredSymbol(classDeclaration)!;

        var typeAttribute = Assert.Single(type.GetAttributes());
        Assert.Equal("ObsoleteAttribute", typeAttribute.AttributeClass?.Name);

        var constructor = Assert.Single(type.Constructors, static c => !c.IsStatic);
        Assert.DoesNotContain(constructor.GetAttributes(), static a => a.AttributeClass?.Name == "ObsoleteAttribute");
    }

    [Theory]
    [InlineData("class")]
    [InlineData("struct")]
    [InlineData("record")]
    public void MethodTargetedAttribute_OnPrimaryConstructorDeclaration_BindsToPrimaryConstructorOnly(string typeKind)
    {
        var source = $$"""
import System.*

[AttributeUsage(AttributeTargets.Constructor)]
class ConstructorMarkerAttribute : Attribute
{
    init(value: string) { }
}

[method: ConstructorMarker("primary")]
{{typeKind}} Person(Name: string) { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<TypeDeclarationSyntax>()
            .Single(static type => type.Identifier.ValueText == "Person");
        var type = (NamedTypeSymbol)model.GetDeclaredSymbol(declaration)!;

        Assert.DoesNotContain(type.GetAttributes(),
            static attribute => attribute.AttributeClass?.Name == "ConstructorMarkerAttribute");
        var constructor = Assert.Single(
            type.Constructors,
            static constructor => !constructor.IsStatic &&
                                  constructor.Parameters.Length == 1 &&
                                  constructor.Parameters[0].Name == "Name");
        var attribute = Assert.Single(
            constructor.GetAttributes(),
            static attribute => attribute.AttributeClass?.Name == "ConstructorMarkerAttribute");

        Assert.Equal("ConstructorMarkerAttribute", attribute.AttributeClass?.Name);
        Assert.Equal("primary", attribute.ConstructorArguments.Single().Value);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void AssemblyTargetedAttribute_BindsToAssemblySymbol()
    {
        const string source = """
import System.Runtime.Versioning.*

[assembly: TargetFramework(".NETCoreApp,Version=v9.0")]

class C { }
""";

        var (compilation, _) = CreateCompilation(source);
        _ = compilation.GetDiagnostics();
        var attribute = Assert.Single(compilation.Assembly.GetAttributes());

        Assert.Equal("TargetFrameworkAttribute", attribute.AttributeClass?.Name);
        Assert.Equal(".NETCoreApp,Version=v9.0", attribute.ConstructorArguments.Single().Value);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void AssemblyTargetedAttribute_WithoutBlankLine_BindsToAssemblySymbol()
    {
        const string source = """
import System.Runtime.Versioning.*
[assembly: TargetFramework(".NETCoreApp,Version=v9.0")]
class C { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var type = (NamedTypeSymbol)model.GetDeclaredSymbol(declaration)!;
        _ = type.GetAttributes();
        Assert.Single(compilation.Assembly.GetAttributes());
        Assert.Empty(type.GetAttributes());
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void AssemblyTargetedAttribute_InsideNamespace_ReportsInvalidTargetContext()
    {
        const string source = """
import System.Runtime.Versioning.*

namespace N
{
    [assembly: TargetFramework(".NETCoreApp,Version=v9.0")]
    class C { }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var type = (NamedTypeSymbol)model.GetDeclaredSymbol(declaration)!;
        _ = type.GetAttributes();

        var diagnostic = Assert.Single(compilation.GetDiagnostics(), static d => d.Descriptor.Id == "RAV0502");
        Assert.Equal("Attribute 'TargetFrameworkAttribute' is not valid on target 'assembly'. Valid targets are 'class'", diagnostic.GetMessage());
        Assert.Empty(compilation.Assembly.GetAttributes());
        Assert.Empty(type.GetAttributes());
    }

    [Fact]
    public void ModuleTargetedAttribute_BindsToModuleSymbol()
    {
        const string source = """
import System.*

[module: ModuleMarker("primary")]

class ModuleMarkerAttribute : Attribute
{
    init(value: string) { }
}

class C { }
""";

        var (compilation, _) = CreateCompilation(source);
        _ = compilation.GetDiagnostics();
        var attribute = Assert.Single(compilation.Module.GetAttributes());

        Assert.Equal("ModuleMarkerAttribute", attribute.AttributeClass?.Name);
        Assert.Equal("primary", attribute.ConstructorArguments.Single().Value);
        Assert.Empty(compilation.Assembly.GetAttributes());
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void ReturnTargetedAttribute_OnMethod_BindsToReturnAttributesOnly()
    {
        const string source = """
import System.Diagnostics.CodeAnalysis.*

class C
{
    [return: MaybeNull]
    func GetName() -> string => "ok"
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var method = (MethodSymbol)model.GetDeclaredSymbol(declaration)!;

        Assert.Empty(method.GetAttributes());
        var returnAttribute = Assert.Single(method.GetReturnTypeAttributes());
        Assert.Equal("MaybeNullAttribute", returnAttribute.AttributeClass?.Name);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void ReturnTargetedAttribute_OnType_ReportsInvalidTargetContext()
    {
        const string source = """
import System.*

[return: Obsolete]
class C { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var type = (NamedTypeSymbol)model.GetDeclaredSymbol(declaration)!;
        _ = type.GetAttributes();

        var diagnostic = Assert.Single(compilation.GetDiagnostics(), static d => d.Descriptor.Id == "RAV0502");
        Assert.Equal("Attribute 'ObsoleteAttribute' is not valid on target 'return value'. Valid targets are 'class'", diagnostic.GetMessage());
        Assert.Empty(type.GetAttributes());
    }

    [Fact]
    public void FieldTargetedAttribute_OnAutoProperty_BindsToBackingFieldOnly()
    {
        const string source = """
import System.*

class FieldMarkerAttribute : Attribute
{
    init(value: string) { }
}

class C
{
    [field: FieldMarker("backing")]
    var Value: string { get; set; }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        _ = compilation.GetDiagnostics();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        var property = (SourcePropertySymbol)model.GetDeclaredSymbol(declaration)!;

        Assert.Empty(property.GetAttributes());
        var backingField = Assert.IsType<SourceFieldSymbol>(property.BackingField);
        var attribute = Assert.Single(backingField.GetAttributes(), static a => a.AttributeClass?.Name == "FieldMarkerAttribute");

        Assert.Equal("backing", attribute.ConstructorArguments.Single().Value);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void FieldTargetedAttribute_OnEvent_BindsToBackingFieldOnly()
    {
        const string source = """
            import System.*

            [AttributeUsage(AttributeTargets.Field)]
            class FieldMarkerAttribute : Attribute { }

            class Publisher {
                [field: FieldMarker]
                event Changed: Action;
            }
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        Assert.Empty(compilation.GetDiagnostics());
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<EventDeclarationSyntax>().Single();
        var symbol = Assert.IsType<SourceEventSymbol>(model.GetDeclaredSymbol(declaration));

        Assert.Empty(symbol.GetAttributes());
        var backingField = Assert.IsType<SourceFieldSymbol>(symbol.BackingField);
        Assert.Single(backingField.GetAttributes(), static a => a.AttributeClass?.Name == "FieldMarkerAttribute");
    }

    [Fact]
    public void ClassTargetedAttribute_OnNamespaceFunction_BindsToNamespaceContainerOnly()
    {
        const string source = """
import System.ComponentModel.*

namespace Samples {
    [class: Description("container")]

    public func Transform(value: string) -> string => value
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));
        var container = Assert.IsType<SynthesizedNamespaceMembersClassSymbol>(method.ContainingType);

        Assert.Empty(method.GetAttributes());
        var attribute = Assert.Single(container.GetAttributes());
        Assert.Equal("DescriptionAttribute", attribute.AttributeClass?.Name);
        Assert.Equal("container", attribute.ConstructorArguments.Single().Value);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void ClassTargetedAttribute_WithoutBlankLine_OnCompilationUnitFunction_IsRejected()
    {
        const string source = """
import System.ComponentModel.*

[class: Description("program")]
func Transform(value: string) -> string => value

let transformed = Transform("ok")
""";

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));

        Assert.Equal("Program", method.ContainingType?.Name);
        Assert.Empty(method.GetAttributes());
        Assert.Contains(compilation.GetDiagnostics(), static diagnostic => diagnostic.Descriptor.Id == "RAV0502");
    }

    [Fact]
    public void ClassTargetedAttribute_WithOnlyInterveningComment_OnNamespaceFunction_IsRejected()
    {
        const string source = """
import System.ComponentModel.*

namespace Samples {
    [class: Description("member target")]
    // This comment does not constitute a blank separator line.
    public func Transform(value: string) -> string => value
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));
        var container = Assert.IsType<SynthesizedNamespaceMembersClassSymbol>(method.ContainingType);

        Assert.Empty(method.GetAttributes());
        Assert.Empty(container.GetAttributes());
        Assert.Contains(compilation.GetDiagnostics(), static diagnostic => diagnostic.Descriptor.Id == "RAV0502");
    }

    [Fact]
    public void ClassTargetedScopeDeclaration_BeforeCompilationUnitFunction_BindsToRootNamespaceContainer()
    {
        const string source = """
import System.ComponentModel.*

[class: Description("root container")]

func Transform(value: string) -> string => value

let transformed = Transform("ok")
""";

        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));
        var rootContainer = Assert.IsType<SynthesizedNamespaceMembersClassSymbol>(
            compilation.GetNamespaceMembersContainer(compilation.GlobalNamespace));

        Assert.Equal("Program", method.ContainingType?.Name);
        Assert.Empty(method.GetAttributes());
        Assert.Empty(method.ContainingType!.GetAttributes());
        var attribute = Assert.Single(rootContainer.GetAttributes());
        Assert.Equal("root container", attribute.ConstructorArguments.Single().Value);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void ClassTargetedAttributes_AcrossNamespaceDeclarations_EnforceAllowMultipleOnSharedContainer()
    {
        var firstTree = SyntaxTree.ParseText("""
import System.*

[AttributeUsage(AttributeTargets.Class)]
class MarkerAttribute : Attribute { }

namespace Samples {
    [class: Marker]

    public func First() -> int => 1
}
""");
        var secondTree = SyntaxTree.ParseText("""
namespace Samples;

[class: Marker]

public func Second() -> int => 2
""");
        var compilation = CreateCompilation([firstTree, secondTree]);

        var diagnostics = compilation.GetDiagnostics();
        var container = Assert.IsType<SynthesizedNamespaceMembersClassSymbol>(
            compilation.GetNamespaceMembersContainer(compilation.GetNamespaceSymbol("Samples")!));
        Assert.Single(container.GetAttributes());
        Assert.Single(diagnostics, static diagnostic => diagnostic.Descriptor.Id == "RAV0503");
    }

    [Fact]
    public void MissingAttributeImport_ReportsNameDiagnostics_InsteadOfCrashing()
    {
        const string source = """
import System.*
import System.Text.Json.*

[JsonPolymorphic(TypeDiscriminatorPropertyName: "type")]
class Expr { }
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();

        var unresolvedAttributeDiagnostics = diagnostics
            .Where(static d =>
                d.Descriptor == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext &&
                d.GetMessage().Contains("Json", System.StringComparison.Ordinal))
            .ToArray();

        Assert.NotEmpty(unresolvedAttributeDiagnostics);
        Assert.All(unresolvedAttributeDiagnostics, static d => Assert.True(d.Location.IsInSource));
    }
}
