using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class ConstBindingSemanticTests : CompilationTestBase
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void ConstLocal_QueryBeforeDiagnosticsPreservesValue(bool queryConstantFirst)
    {
        var (compilation, tree) = CreateCompilation("""
            class Example {
                static func Read() -> int {
                    const answer: int = 40 + 2
                    let copy = answer
                    return copy
                }
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var variables = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();
        if (queryConstantFirst)
        {
            var constant = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(variables[0]));
            Assert.Equal(42, constant.ConstantValue);
        }
        else
        {
            Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(variables[1]));
        }

        Assert.DoesNotContain(compilation.GetDiagnostics(), item => item.Severity == DiagnosticSeverity.Error);
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(variables[0]));
        Assert.True(local.IsConst);
        Assert.Equal(42, local.ConstantValue);
    }

    [Fact]
    public void ConstLocal_InferredStringConstant()
    {
        const string source = """
class C {
    static func Run() {
        const greeting = "Hello"
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarator));

        Assert.True(local.IsConst);
        Assert.False(local.IsMutable);
        Assert.Equal("Hello", local.ConstantValue);
        Assert.Equal(SpecialType.System_String, local.Type.SpecialType);
    }

    [Fact]
    public void ConstLocal_ExplicitNumericTypeConverts()
    {
        const string source = """
import System.*

class C {
    static func Run() {
        const total: Int64 = 1
        const small: Byte = 5
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var declarators = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();

        var total = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarators[0]));
        Assert.True(total.IsConst);
        Assert.Equal(SpecialType.System_Int64, total.Type.SpecialType);
        Assert.Equal(1L, total.ConstantValue);

        var small = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarators[1]));
        Assert.True(small.IsConst);
        Assert.Equal(SpecialType.System_Byte, small.Type.SpecialType);
        Assert.Equal((byte)5, small.ConstantValue);
    }

    [Fact]
    public void ConstLocal_StringNullRequiresNullable()
    {
        const string source = """
class C {
    static func Run() {
        const text: string = null
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        _ = compilation.GetSemanticModel(tree);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(
            diagnostics,
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CannotAssignNullToType);
    }

    [Fact]
    public void ConstLocal_NonConstantInitializerReportsDiagnostic()
    {
        const string source = """
import System.*

class C {
    static func Run() {
        const today = DateTime.Now
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.ConstLocalMustBeConstant.Id, diagnostic.Id);
    }

    [Fact]
    public void ConstLocal_ReassignmentIsRejected()
    {
        const string source = """
class C {
    static func Run() {
        const value = "Hi"
        value = "Bye"
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.ThisValueIsNotMutable.Id, diagnostic.Id);
    }

    [Fact]
    public void ConstField_InferredStringConstant()
    {
        const string source = """
class C {
    const greeting = "Hello"
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(declarator));

        Assert.True(field.IsConst);
        Assert.True(field.IsStatic);
        Assert.Equal("Hello", field.GetConstantValue());
        Assert.Equal(SpecialType.System_String, field.Type.SpecialType);
    }

    [Fact]
    public void ConstField_ExplicitNumericTypeConverts()
    {
        const string source = """
import System.*

class C {
    public const total: Int64 = 1
    public const small: Byte = 5
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var declarators = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();

        var total = Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(declarators[0]));
        Assert.True(total.IsConst);
        Assert.True(total.IsStatic);
        Assert.Equal(SpecialType.System_Int64, total.Type.SpecialType);
        Assert.Equal(1L, total.GetConstantValue());

        var small = Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(declarators[1]));
        Assert.True(small.IsConst);
        Assert.True(small.IsStatic);
        Assert.Equal(SpecialType.System_Byte, small.Type.SpecialType);
        Assert.Equal((byte)5, small.GetConstantValue());
    }

    [Fact]
    public void FieldConstantValue_NullIsDistinguishedByConstKind()
    {
        const string source = """
class C {
    const missing: string? = null
    field current: string? = null
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var declarators = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();
        var missing = Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(declarators[0]));
        var current = Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(declarators[1]));

        Assert.True(missing.IsConst);
        Assert.Null(missing.GetConstantValue());
        Assert.False(current.IsConst);
        Assert.Null(current.GetConstantValue());
    }

    [Fact]
    public void ConstField_MissingInitializerReportsDiagnostic()
    {
        const string source = """
class C {
    const value: int
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.ConstFieldRequiresInitializer.Id, diagnostic.Id);
    }

    [Fact]
    public void ConstField_NonConstantInitializerReportsDiagnostic()
    {
        const string source = """
import System.*

class C {
    const today = DateTime.Now
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.ConstFieldMustBeConstant.Id, diagnostic.Id);
    }

    [Fact]
    public void ConstField_AssignmentReportsDiagnostic()
    {
        const string source = """
class C {
    const greeting = "Hello"

    init() {
        greeting = "Hi"
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.ThisValueIsNotMutable.Id, diagnostic.Id);
    }

    [Fact]
    public void ConstField_UsesConstDeclarationSyntaxPath()
    {
        const string source = """
class C {
    const Answer: int = 42
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var root = tree.GetRoot();
        var declaration = root.DescendantNodes().OfType<ConstDeclarationSyntax>().Single();
        var declarator = declaration.Declaration.Declarators.Single();

        var model = compilation.GetSemanticModel(tree);
        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(declarator));

        Assert.Equal("Answer", field.Name);
        Assert.True(field.IsConst);
        Assert.Equal(42, field.GetConstantValue());
    }

    [Fact]
    public void ConstField_AttributeBindsFromConstDeclaration()
    {
        const string source = """
import System.*

class C {
    [Obsolete("old")]
    const OldValue: int = 1
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join(Environment.NewLine, diagnostics));

        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<ConstDeclarationSyntax>().Single();
        var declarator = declaration.Declaration.Declarators.Single();
        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(declarator));
        var attribute = Assert.Single(field.GetAttributes());

        Assert.Equal("ObsoleteAttribute", attribute.AttributeClass?.Name);
    }

    [Fact]
    public void ExternalConst_DefaultValueIsAnOrdinaryConstant()
    {
        const string source = "extern const SampleRate: int = 1000";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var field = Assert.IsAssignableFrom<FieldSymbol>(compilation.GetSemanticModel(tree).GetDeclaredSymbol(declarator));

        Assert.True(field.IsConst);
        Assert.Equal(1000, field.GetConstantValue());
    }

    [Fact]
    public void ExternalConst_SuppliedValuesOverrideDefaultsAndPreserveDeclaredTypes()
    {
        const string source = """
extern const SampleRate: int = 1000
extern const DeviceName: string = "RavenDevice"
extern const DeviceId: string
""";
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithExternalConstantValues(new Dictionary<string, string>
            {
                ["SampleRate"] = "500",
                ["DeviceId"] = "sensor-42"
            });

        var (compilation, tree) = CreateCompilation(source, options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var fields = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>()
            .Select(declarator => Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(declarator)))
            .ToDictionary(field => field.Name, StringComparer.Ordinal);

        Assert.Equal(500, fields["SampleRate"].GetConstantValue());
        Assert.Equal("RavenDevice", fields["DeviceName"].GetConstantValue());
        Assert.Equal("sensor-42", fields["DeviceId"].GetConstantValue());
        Assert.Equal(SpecialType.System_Int32, fields["SampleRate"].Type.SpecialType);
        Assert.Equal(SpecialType.System_String, fields["DeviceId"].Type.SpecialType);
    }

    [Fact]
    public void ExternalConst_RequiredValueReportsDiagnosticWhenMissing()
    {
        var (compilation, _) = CreateCompilation("extern const DeviceId: string");

        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.ExternalConstantRequiresValue.Id, diagnostic.Id);
    }

    [Fact]
    public void ExternalConst_InvalidSuppliedValueReportsTypedDiagnostic()
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithExternalConstantValues(new Dictionary<string, string> { ["SampleRate"] = "fast" });
        var (compilation, _) = CreateCompilation("extern const SampleRate: int = 1000", options);

        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.ExternalConstantCannotConvert.Id, diagnostic.Id);
        Assert.Equal("Value 'fast' cannot be converted to 'int' for external constant 'SampleRate'.", diagnostic.GetMessage());
    }

    [Fact]
    public void ExternalConst_OverriddenInitializerReportsInformationalDiagnosticWithoutValues()
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithExternalConstantValues(new Dictionary<string, string> { ["DeviceName"] = "sensitive-build-value" });
        var (compilation, _) = CreateCompilation("extern const DeviceName: string = \"source-default\"", options);

        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.ExternalConstantInitializerOverridden.Id, diagnostic.Id);
        Assert.Equal(DiagnosticSeverity.Info, diagnostic.Severity);
        Assert.Equal(
            "External constant 'DeviceName' uses a build-supplied value instead of its source initializer.",
            diagnostic.GetMessage());
        Assert.DoesNotContain("source-default", diagnostic.GetMessage(), StringComparison.Ordinal);
        Assert.DoesNotContain("sensitive-build-value", diagnostic.GetMessage(), StringComparison.Ordinal);
    }

    [Fact]
    public void ExternalConst_RequiredSuppliedValueDoesNotReportOverrideDiagnostic()
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithExternalConstantValues(new Dictionary<string, string> { ["DeviceId"] = "sensor-42" });
        var (compilation, _) = CreateCompilation("extern const DeviceId: string", options);

        Assert.DoesNotContain(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Id == CompilerDiagnostics.ExternalConstantInitializerOverridden.Id);
    }

    [Fact]
    public void ExternalConst_RequiresExplicitType()
    {
        var (compilation, _) = CreateCompilation("extern const DeviceName = \"RavenDevice\"");

        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.ExternalConstantRequiresType.Id, diagnostic.Id);
    }
}
