using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class LifecycleBindingTests : CompilationTestBase
{
    [Fact]
    public void InitDeclaration_BindsAsConstructor()
    {
        const string source = """
class C {
    init {
    }
}
""";

        var (compilation, tree) = CreateCompilation(
            source,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(true));
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var initDecl = tree.GetRoot().DescendantNodes().OfType<ParameterlessConstructorDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(initDecl));

        Assert.Equal(MethodKind.Constructor, symbol.MethodKind);
        Assert.Equal(".ctor", symbol.Name);
        Assert.Empty(symbol.Parameters);
    }

    [Fact]
    public void StaticInitDeclaration_BindsAsStaticConstructor()
    {
        const string source = """
class C {
    static init {
    }
}
""";

        var (compilation, tree) = CreateCompilation(
            source,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(true));
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var initDecl = tree.GetRoot().DescendantNodes().OfType<ParameterlessConstructorDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(initDecl));

        Assert.Equal(MethodKind.StaticConstructor, symbol.MethodKind);
        Assert.Equal(".cctor", symbol.Name);
        Assert.True(symbol.IsStatic);
    }

    [Fact]
    public void FinallyDeclaration_BindsAsDestructorMethodKind()
    {
        const string source = """
class C {
    finally {
    }
}
""";

        var (compilation, tree) = CreateCompilation(
            source,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(true));
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var finalDecl = tree.GetRoot().DescendantNodes().OfType<FinallyDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(finalDecl));

        Assert.Equal(MethodKind.Destructor, symbol.MethodKind);
        Assert.Equal("Finalize", symbol.Name);
        Assert.False(symbol.IsStatic);
    }

    [Fact]
    public void UnsafeLifecycleDeclarations_BindAsUnsafeMethods()
    {
        const string source = """
class C {
    unsafe static init {
    }

    unsafe init {
    }

    unsafe finally {
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var ctorDecls = tree.GetRoot().DescendantNodes().OfType<ParameterlessConstructorDeclarationSyntax>().ToArray();
        var finalDecl = tree.GetRoot().DescendantNodes().OfType<FinallyDeclarationSyntax>().Single();

        Assert.Equal(2, ctorDecls.Length);

        var staticInitDecl = Assert.Single(ctorDecls.Where(d => d.Modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword)));
        var staticInitSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(staticInitDecl));
        Assert.Equal(MethodKind.StaticConstructor, staticInitSymbol.MethodKind);
        Assert.True(staticInitSymbol.IsUnsafe);

        var instanceInitDecl = Assert.Single(ctorDecls.Where(d => !d.Modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword)));
        var instanceInitSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(instanceInitDecl));
        Assert.Equal(MethodKind.Constructor, instanceInitSymbol.MethodKind);

        var finalSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(finalDecl));
        Assert.Equal(MethodKind.Destructor, finalSymbol.MethodKind);
        Assert.True(finalSymbol.IsUnsafe);
    }

    [Fact]
    public void MultipleFinallyDeclarations_ReportDuplicateMemberDiagnostic()
    {
        const string source = """
class C {
    finally { }
    finally { }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();

        Assert.Contains(diagnostics, d => d.Id == CompilerDiagnostics.TypeAlreadyDefinesMember.Id);
    }

    [Fact]
    public void PrimaryInitializerBlock_BindsToPrimaryConstructor()
    {
        const string source = """
class C(name: string) {
    {
        let x = name
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var initBlockDecl = tree.GetRoot().DescendantNodes().OfType<InitializerBlockDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(initBlockDecl));

        Assert.Equal(MethodKind.Constructor, symbol.MethodKind);
        Assert.Equal(".ctor", symbol.Name);
        Assert.Single(symbol.Parameters);
    }

    [Fact]
    public void PrimaryInitializerBlock_WithoutPrimaryConstructor_ReportsDiagnostic()
    {
        const string source = """
class C {
    { }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();

        Assert.Contains(diagnostics, d => d.Id == CompilerDiagnostics.PrimaryInitializerRequiresPrimaryConstructor.Id);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void RebindingLifecycleMembersReusesTheirSymbols()
    {
        var (compilation, tree) = CreateCompilation("""
            class C {
                static init {}
                init {}
                finally {}
            }
            """);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var declaration = Assert.Single(tree.GetRoot().Members.OfType<ClassDeclarationSyntax>());
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        var binder = new TypeMemberBinder(model.GetBinder(declaration), type);
        foreach (var member in declaration.Members)
        {
            var expected = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(member));
            var rebound = member is FinallyDeclarationSyntax final
                ? binder.BindFinallyDeclaration(final)
                : binder.BindInitDeclaration(Assert.IsType<ParameterlessConstructorDeclarationSyntax>(member));
            Assert.Same(expected, rebound.ContainingSymbol);
        }
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("func F() {}", false)]
    [InlineData("{}", true)]
    public void PrimaryInitializerChecksEarlierMembers(string first, bool duplicate)
    {
        var (compilation, tree) = CreateCompilation($"class C(value: int) {{ {first}\n {{}} }}");
        var last = tree.GetRoot().DescendantNodes().OfType<InitializerBlockDeclarationSyntax>().Last();
        var diagnostics = compilation.GetDiagnostics();
        var misplaced = Assert.Single(diagnostics, d => d.Id == CompilerDiagnostics.PrimaryInitializerMustBeFirstMember.Id);
        Assert.Equal(last.Span, misplaced.Location.SourceSpan);
        var duplicates = diagnostics.Where(d => d.Id == CompilerDiagnostics.PrimaryInitializerOnlyOneAllowed.Id);
        if (duplicate)
            Assert.Equal(last.Span, Assert.Single(duplicates).Location.SourceSpan);
        else
            Assert.Empty(duplicates);
    }
}
