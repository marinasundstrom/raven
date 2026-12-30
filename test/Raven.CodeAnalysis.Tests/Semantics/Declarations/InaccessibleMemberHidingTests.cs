using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class InaccessibleMemberHidingTests
{
    [Theory]
    [InlineData("Read<T>()", "Read()", "Read<T>()", "Read()", false)]
    [InlineData("Read()", "Read<T>()", "Read()", "Read<T>()", false)]
    [InlineData("Read<T>(value: T)", "Read<U>(value: U)", "Read<T>(T value)", "Read<U>(U value)", true)]
    [InlineData("Read<T>(value: Box<T>)", "Read<U>(value: Box<U>)", "Read<T>(Box<T> value)", "Read<U>(Box<U> value)", true)]
    [InlineData("Read<T, U>(value: T)", "Read<A, B>(value: B)", "Read<T, U>(T value)", "Read<A, B>(B value)", false)]
    public void GenericMethodHidingMatchesCSharp(string inherited, string declared,
        string csharpInherited, string csharpDeclared, bool hides)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Box<T> {}
            open class Base { func {{inherited}} -> int => 1 }
            class Derived : Base { func {{declared}} -> int => 2 }
            """);
        var compilation = Compilation.Create("GenericHiding", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);

        var csharpTree = Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText($$"""
            class Box<T> {}
            class Base { public int {{csharpInherited}} => 1; }
            class Derived : Base { public int {{csharpDeclared}} => 2; }
            """);
        var oracle = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("HidingOracle", [csharpTree],
            TestMetadataReferences.Default.OfType<PortableExecutableReference>()
                .Select(reference => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(reference.FilePath)),
            new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
        var oracleDiagnostics = oracle.GetDiagnostics();
        Assert.DoesNotContain(oracleDiagnostics, d => d.Severity == Microsoft.CodeAnalysis.DiagnosticSeverity.Error);
        Assert.Equal(hides, oracleDiagnostics.Any(d => d.Id == "CS0108"));
        Assert.Equal(hides, diagnostics.Any(d => d.Id == CompilerDiagnostics.MemberHidesInheritedMember.Id));
    }

    [Theory]
    [InlineData("private", 0)]
    [InlineData("protected", 2)]
    [InlineData("internal", 2)]
    [InlineData("public", 2)]
    public void FieldAndMethodHiding_MatchesCSharpAccessibility(string accessibility, int expected)
    {
        var source = $$"""
            open class Base {
                {{accessibility}} field cache: int = 1
                {{accessibility}} func Read() -> int => cache
            }
            class Derived : Base {
                private field cache: int = 2
                func Read() -> int => cache
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("HidingAccessibility", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var warnings = diagnostics.Count(diagnostic => diagnostic.Id == CompilerDiagnostics.MemberHidesInheritedMember.Id);

        var csharpTree = Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText($$"""
            class Base {
                {{accessibility}} int cache = 1;
                {{accessibility}} int Read() => cache;
            }
            class Derived : Base {
                private int cache = 2;
                public int Read() => cache;
            }
            """);
        var oracle = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("HidingOracle", [csharpTree],
            TestMetadataReferences.Default.OfType<PortableExecutableReference>()
                .Select(reference => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(reference.FilePath)),
            new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
        var oracleDiagnostics = oracle.GetDiagnostics();
        Assert.DoesNotContain(oracleDiagnostics, diagnostic => diagnostic.Severity == Microsoft.CodeAnalysis.DiagnosticSeverity.Error);
        Assert.Equal(expected, oracleDiagnostics.Count(diagnostic => diagnostic.Id == "CS0108"));
        Assert.Equal(expected, warnings);
    }
}

[Trait("Target", "NeoCLR")]
public sealed class NeoClrInaccessibleMemberHidingTests
{
    [Fact]
    public void NeoClrWithHostReferences_HidingComparesGenericPositionsAndArity()
    {
        var tree = SyntaxTree.ParseText("""
            open class Base {
                func Same<T>(value: T) -> int => 1
                func Different<T>() -> int => 1
            }
            class Derived : Base {
                func Same<U>(value: U) -> int => 2
                func Different() -> int => 2
            }
            """);
        var compilation = Compilation.Create("NeoClrGenericHiding", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var diagnostics = compilation.GetSemanticModel(tree).GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
        var warning = Assert.Single(diagnostics.Where(d => d.Id == CompilerDiagnostics.MemberHidesInheritedMember.Id));
        Assert.Equal("Same", tree.GetText().ToString(warning.Location.SourceSpan));
    }

    [Fact]
    public void NeoClrWithHostReferences_PrivateBaseMembersDoNotProduceHidingWarnings()
    {
        var tree = SyntaxTree.ParseText("""
            open class Base {
                private field cache: int = 1
                private func Read() -> int => cache
            }
            class Derived : Base {
                private field cache: int = 2
                func Read() -> int => cache
            }
            """);
        var compilation = Compilation.Create("NeoClrHidingAccessibility", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var diagnostics = compilation.GetSemanticModel(tree).GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Id == CompilerDiagnostics.MemberHidesInheritedMember.Id);
    }
}

[Trait("Target", "Shared")]
public sealed class InheritedMethodSignatureTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void HidingFindsPartialBaseSignatureInEitherTreeOrder(bool reverseTrees)
    {
        var derived = SyntaxTree.ParseText("""
            open partial class Base {}
            class Derived : Base { func Read<U>(value: U) -> int => 2 }
            """);
        var inherited = SyntaxTree.ParseText("open partial class Base { func Read<T>(value: T) -> int => 1 }");
        SyntaxTree[] trees = reverseTrees ? [inherited, derived] : [derived, inherited];
        var compilation = Compilation.Create("PartialGenericHiding", trees, TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
        var warning = Assert.Single(diagnostics.Where(d => d.Id == CompilerDiagnostics.MemberHidesInheritedMember.Id));
        Assert.Same(derived, warning.Location.SourceTree);
    }

    [Fact]
    public void ExplicitInterfaceMethodDoesNotProvideAClassOverrideSlot()
    {
        var tree = SyntaxTree.ParseText("""
            interface Reader { func Read() -> int }
            open class Base : Reader { func Reader.Read() -> int => 1 }
            class Derived : Base { override func Read() -> int => 2 }
            """);
        var compilation = Compilation.Create("ExplicitMethodOnly", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0307", error.Id);
    }
}
