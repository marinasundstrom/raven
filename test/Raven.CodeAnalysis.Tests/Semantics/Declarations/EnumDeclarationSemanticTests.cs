using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class EnumDeclarationSemanticTests : CompilationTestBase
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData("sbyte", typeof(sbyte), "127")]
    [InlineData("byte", typeof(byte), "255")]
    [InlineData("short", typeof(short), "32767")]
    [InlineData("ushort", typeof(ushort), "65535")]
    [InlineData("int", typeof(int), "2147483647")]
    [InlineData("uint", typeof(uint), "4294967295")]
    [InlineData("long", typeof(long), "9223372036854775807")]
    [InlineData("ulong", typeof(ulong), "18446744073709551615")]
    [InlineData("char", typeof(char), "65535")]
    public void ImplicitEnumValuesPreserveStorage(string underlying, Type storage, string maximum)
    {
        var source = $"enum Codes : {underlying} {{ Zero, One, Max = {underlying}.MaxValue, Reset = One, Two }}";
        var (compilation, _) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var type = compilation.GetTypeByMetadataName("Codes")!;
        foreach (var (name, value) in new[] { ("Zero", "0"), ("One", "1"), ("Max", maximum), ("Reset", "1"), ("Two", "2") })
        {
            var member = Assert.IsAssignableFrom<FieldSymbol>(Assert.Single(type.GetMembers(name)));
            Assert.Same(type, member.Type);
            var constant = member.GetConstantValue();
            Assert.IsType(storage, constant);
            Assert.Equal(ulong.Parse(value, System.Globalization.CultureInfo.InvariantCulture), Convert.ToUInt64(constant));
        }
    }

    [Theory]
    [InlineData("byte", "byte.MaxValue", "255")]
    [InlineData("uint", "uint.MaxValue", "4294967295")]
    [InlineData("ulong", "ulong.MaxValue", "18446744073709551615")]
    [InlineData("int", "int.MaxValue - 1", "2147483646")]
    [InlineData("int", "1 + 1", "2")]
    [Trait("Target", "DotNet")]
    public void EnumInitializerAcceptsMetadataConstants(string underlyingType, string initializer, string expected)
    {
        var (compilation, _) = CreateCompilation($"enum Limits : {underlyingType} {{ Maximum = {initializer} }}",
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var field = Assert.Single(compilation.GetTypeByMetadataName("Limits")!.GetMembers("Maximum").OfType<FieldSymbol>());
        Assert.Equal(expected, Convert.ToString(field.GetConstantValue(), System.Globalization.CultureInfo.InvariantCulture));
    }

    [Theory]
    [InlineData("enum Limits : byte { Maximum = 255 }", false)]
    [InlineData("enum Limits : byte { Maximum = 254, Last }", false)]
    [InlineData("enum Limits : byte { Maximum = 255, Reset = 0, Next }", false)]
    [InlineData("enum Limits : byte { Maximum = 255, Overflow }", true)]
    [Trait("Target", "Shared")]
    public void EnumAutoIncrementReportsOverflowOnlyWhenUsed(string source, bool overflow)
    {
        var (compilation, _) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        if (overflow)
        {
            var diagnostic = Assert.Single(errors);
            Assert.Equal(CompilerDiagnostics.EnumMemberValueCannotConvert, diagnostic.Descriptor);
            Assert.Equal("Overflow", source.Substring(diagnostic.Location.SourceSpan.Start, diagnostic.Location.SourceSpan.Length));
        }
        else
        {
            Assert.Empty(errors);
        }
    }

    [Fact]
    public void FieldOnlyAttributeBindsToEnumMember()
    {
        const string source = """
import System.*
[AttributeUsage(AttributeTargets.Field)]
class LabelAttribute : Attribute { }
enum Status {
    [Label] Ready
    Waiting
}
""";
        var (compilation, tree) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var member = tree.GetRoot().DescendantNodes().OfType<EnumMemberDeclarationSyntax>().First();
        var symbol = Assert.IsAssignableFrom<FieldSymbol>(compilation.GetSemanticModel(tree).GetDeclaredSymbol(member));
        Assert.Equal("LabelAttribute", Assert.Single(symbol.GetAttributes()).AttributeClass?.Name);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("enum Status : byte { Ok = 1, Error }")]
    [InlineData("func check() { enum Status : byte { Ok = 1, Error } }")]
    public void EnumMembers_UseUnderlyingTypeAndAutoIncrement(string source)
    {
        var (compilation, tree) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var enumDeclaration = tree.GetRoot().DescendantNodes().OfType<EnumDeclarationSyntax>().Single();
        var enumSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(enumDeclaration));

        Assert.Equal(SpecialType.System_Byte, enumSymbol.EnumUnderlyingType.SpecialType);

        var members = enumSymbol.GetMembers().OfType<FieldSymbol>().ToArray();
        var ok = members.Single(member => member.Name == "Ok");
        var error = members.Single(member => member.Name == "Error");

        Assert.Equal((byte)1, ok.GetConstantValue());
        Assert.Equal((byte)2, error.GetConstantValue());
    }

    [Fact]
    public void EnumUnderlyingType_MustBeIntegral()
    {
        const string source = """
enum Bad : string { Value }
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, diagnostic => diagnostic.Descriptor == CompilerDiagnostics.EnumUnderlyingTypeMustBeIntegral);
    }

    [Fact]
    public void NonEnumNamedType_HasNoEnumUnderlyingType()
    {
        var (compilation, tree) = CreateCompilation("class Sample { }");
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();

        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.GetSemanticModel(tree).GetDeclaredSymbol(declaration));

        Assert.Null(type.EnumUnderlyingType);
    }

    [Fact]
    public void EnumMemberValue_MustBeConstant()
    {
        const string source = """
enum Bad { Value = System.Environment.TickCount }
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, diagnostic => diagnostic.Descriptor == CompilerDiagnostics.EnumMemberValueMustBeConstant);
    }

    [Fact]
    public void EnumMemberValue_MustFitUnderlyingType()
    {
        const string source = """
enum Bad : byte { Value = 300 }
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, diagnostic => diagnostic.Descriptor == CompilerDiagnostics.EnumMemberValueCannotConvert);
    }

    [Fact]
    public void TargetTypedEnumMember_BindsToEnumField()
    {
        const string source = """
enum DeviceType {
    Harddrive
    Monitor
    CPU
}

func Identity(value: DeviceType) -> DeviceType {
    return value
}

func Pick() -> DeviceType {
    return .CPU
}

func Use() {
    let annotated: DeviceType = .Monitor
    let argument = Identity(.Harddrive)
}
""";

        var (compilation, tree) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var enumDeclaration = tree.GetRoot().DescendantNodes().OfType<EnumDeclarationSyntax>().Single();
        var enumSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(enumDeclaration));

        var memberBindings = tree.GetRoot()
            .DescendantNodes()
            .OfType<MemberBindingExpressionSyntax>()
            .ToArray();

        Assert.Collection(
            memberBindings,
            binding => AssertEnumMemberBinding("CPU", binding),
            binding => AssertEnumMemberBinding("Monitor", binding),
            binding => AssertEnumMemberBinding("Harddrive", binding));

        void AssertEnumMemberBinding(string expectedName, MemberBindingExpressionSyntax binding)
        {
            var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetSymbolInfo(binding).Symbol);
            Assert.Equal(expectedName, field.Name);
            Assert.Same(enumSymbol, field.ContainingType);
        }
    }

    [Fact]
    public void WildcardImportFromSourceEnum_BindsMembersBySimpleName()
    {
        const string source = """
import DeviceType.*

enum DeviceType {
    Harddrive
    Monitor
    CPU
}

func Pick() -> DeviceType {
    return Monitor
}
""";

        var (compilation, tree) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var enumDeclaration = tree.GetRoot().DescendantNodes().OfType<EnumDeclarationSyntax>().Single();
        var enumSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(enumDeclaration));

        var monitorReference = tree.GetRoot()
            .DescendantNodes()
            .OfType<ReturnStatementSyntax>()
            .Single()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "Monitor");

        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetSymbolInfo(monitorReference).Symbol);
        Assert.Equal("Monitor", field.Name);
        Assert.Same(enumSymbol, field.ContainingType);
    }

    [Fact]
    public void DirectImportFromSourceEnum_BindsMemberBySimpleName()
    {
        const string source = """
import DeviceType.Monitor

enum DeviceType {
    Harddrive
    Monitor
    CPU
}

func Pick() -> DeviceType {
    return Monitor
}
""";

        var (compilation, tree) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var enumDeclaration = tree.GetRoot().DescendantNodes().OfType<EnumDeclarationSyntax>().Single();
        var enumSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(enumDeclaration));

        var monitorReference = tree.GetRoot()
            .DescendantNodes()
            .OfType<ReturnStatementSyntax>()
            .Single()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "Monitor");

        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetSymbolInfo(monitorReference).Symbol);
        Assert.Equal("Monitor", field.Name);
        Assert.Same(enumSymbol, field.ContainingType);
    }
}
