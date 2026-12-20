using System;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Raven.CodeAnalysis.Semantics.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Semantics.Binding;

public sealed class SignatureSkeletonBindingTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("partial class C { func Run(value: string) {} }")]
    [InlineData("partial class C { private func Run(value: int) {} }")]
    [InlineData("partial class C { private func Run(value: int) {} }", true)]
    public void BindingAnotherPartDoesNotClaimOrRemoveAPreliminaryMethod(string otherPart, bool predeclareBoth = false)
    {
        var first = SyntaxTree.ParseText("partial class C { func Run(value: int) {} }");
        var second = SyntaxTree.ParseText(otherPart);
        var compilation = Compilation.Create("MethodOwnership", [first, second], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceTypeDeclarationsDeclared();
        var original = first.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var other = second.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        MemberSignatureDeclarationPass.DeclareMethodSignature(compilation.GetSemanticModel(first), original);
        Assert.True(compilation.TryGetMethodSymbol(original, out var preliminary));
        if (predeclareBoth)
            MemberSignatureDeclarationPass.DeclareMethodSignature(compilation.GetSemanticModel(second), other);
        var owner = Assert.IsAssignableFrom<NamedTypeSymbol>(preliminary.ContainingType);
        var root = new GlobalBinder(compilation);
        MethodSymbol Bind(MethodDeclarationSyntax declaration)
        {
            var model = compilation.GetSemanticModel(declaration.SyntaxTree!);
            var binder = new TypeMemberBinder(new CompilationUnitBinder(root, model), owner);
            return Assert.IsAssignableFrom<MethodSymbol>(binder.BindMethodDeclaration(declaration).ContainingSymbol);
        }

        var bound = Bind(other);
        Assert.NotSame(preliminary, bound);
        Assert.Same(second, Assert.Single(bound.DeclaringSyntaxReferences).SyntaxTree);
        Assert.Contains(owner.GetMembers("Run"), member => ReferenceEquals(member, preliminary));
        Assert.Same(preliminary, Bind(original));
        Assert.Equal(SpecialType.System_Int32, Assert.Single(preliminary.Parameters).Type.SpecialType);
        Assert.Equal(2, owner.GetMembers("Run").Length);
    }

    [Fact, Trait("Target", "Shared")]
    public void PreliminaryField_RepeatedDeclarationPreservesIdentityAndModifiers()
    {
        var tree = SyntaxTree.ParseText("class Container { private static readonly field count: int }");
        var compilation = Compilation.Create("FieldContract", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceTypeDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<FieldDeclarationSyntax>().Single();
        Assert.True(compilation.TryGetDeclaredTypeSymbol(declaration.Parent!, out var owner));
        MemberSignatureDeclarationPass.DeclareFieldSignature(model, declaration);
        var field = Assert.IsAssignableFrom<FieldSymbol>(Assert.Single(owner.GetDeclaredMembersWithoutEnsuring("count")));
        Assert.Equal(SpecialType.System_Int32, field.Type.SpecialType);
        Assert.Equal(Accessibility.Private, field.DeclaredAccessibility);
        Assert.True(field.IsStatic);
        Assert.True(field.IsReadOnly);
        MemberSignatureDeclarationPass.DeclareFieldSignature(model, declaration);
        Assert.Same(field, Assert.Single(owner.GetDeclaredMembersWithoutEnsuring("count")));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("class Container { val self[val index]: int => 0 }")]
    [InlineData("class Container { val self[val index]: int { get => 0 } }")]
    [InlineData("extension Items<T> for T[] { val self[val index]: int => 0 }")]
    [InlineData("extension Items<T> for T[] { val self[val index]: int { get => 0 } }")]
    public void PreliminaryIndexer_ParameterDiagnosticsAreReportedOnce(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("IndexerContract", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceTypeDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<IndexerDeclarationSyntax>().Single();
        MemberSignatureDeclarationPass.DeclareIndexerSignature(model, declaration);
        var diagnostics = model.GetDiagnostics();
        var parameter = Assert.Single(declaration.ParameterList.Parameters);
        Assert.Equal(parameter.Identifier.Span, Assert.Single(diagnostics,
            d => d.Id == CompilerDiagnostics.ParameterTypeAnnotationRequired.Id).Location.SourceSpan);
        Assert.Equal(parameter.BindingKeyword.Span, Assert.Single(diagnostics,
            d => d.Id == CompilerDiagnostics.ParameterBindingKeywordNotAllowed.Id).Location.SourceSpan);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("class Container { val Value: int { get; init; } }")]
    [InlineData("class Container { val Value: int { private set; } }")]
    [InlineData("class Container { val Value: int { get; private set; } }")]
    [InlineData("interface Container { var Value: int }")]
    [InlineData("interface Container { val Value: int => 1 }")]
    public void PreliminaryPropertyContract_MatchesFullBinding(string source) => CheckPropertyContract(source);

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_PreliminaryPropertyContract_PreservesAsyncGetter()
        => CheckPropertyContract("import System.Threading.Tasks.*\nclass Container { val Value: Task<int> { async get => await Task.FromResult(1) } }");

    private static void CheckPropertyContract(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("PropertyContract", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceTypeDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        MemberSignatureDeclarationPass.DeclarePropertySignature(model, declaration);
        Assert.True(compilation.TryGetPropertySymbol(declaration, out var property));
        var getter = AccessorContract(property.GetMethod);
        var setter = AccessorContract(property.SetMethod);

        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var bound = Assert.IsAssignableFrom<PropertySymbol>(model.GetDeclaredSymbol(declaration));
        Assert.Equal(AccessorContract(bound.GetMethod), getter);
        Assert.Equal(AccessorContract(bound.SetMethod), setter);
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData("interface Container { event Changed: System.Action; }", true)]
    [InlineData("open class Container { virtual event Changed: System.Action; }", false)]
    public void DotNet_PreliminaryEventContract_MatchesFullBinding(string source, bool isAbstract)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("EventContract", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceTypeDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<EventDeclarationSyntax>().Single();
        MemberSignatureDeclarationPass.DeclareEventSignature(model, declaration);
        Assert.True(compilation.TryGetEventSymbol(declaration, out var symbol));
        Assert.True(symbol.AddMethod!.IsVirtual);
        Assert.True(symbol.RemoveMethod!.IsVirtual);
        Assert.Equal(isAbstract, symbol.AddMethod.IsAbstract);
        Assert.Equal(isAbstract, symbol.RemoveMethod.IsAbstract);
        var add = AccessorContract(symbol.AddMethod);
        var remove = AccessorContract(symbol.RemoveMethod);

        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var bound = Assert.IsAssignableFrom<EventSymbol>(model.GetDeclaredSymbol(declaration));
        Assert.Equal(!isAbstract, Assert.IsType<SourceEventSymbol>(bound).IsAutoEvent);
        Assert.Same(bound, bound.AddMethod!.ContainingSymbol);
        Assert.Same(bound, bound.RemoveMethod!.ContainingSymbol);
        Assert.Equal(AccessorContract(bound.AddMethod), add);
        Assert.Equal(AccessorContract(bound.RemoveMethod), remove);
    }

    private static (MethodKind Kind, Accessibility Access, bool Abstract, bool Virtual, bool Async)? AccessorContract(MethodSymbol? method)
        => method is null ? null : (method.MethodKind, method.DeclaredAccessibility, method.IsAbstract, method.IsVirtual, method.IsAsync);

    [Theory, Trait("Target", "Shared")]
    [InlineData("namespace Contracts", "class Item {}\nclass Item<T> {}", "")]
    [InlineData("namespace Contracts", "class Item<T> {}\nclass Item {}", "")]
    [InlineData("", "", "class Item {}\nclass Item<T> {}")]
    [InlineData("", "", "class Item<T> {}\nclass Item {}")]
    [InlineData("import Contracts.Item<>", "", "")]
    [InlineData("import Contracts.*", "", "")]
    [InlineData("global { import Contracts.Item<> }", "", "")]
    public void PreliminaryLookup_SelectsRequestedArity(string scope, string siblings, string nested)
    {
        var tree = SyntaxTree.ParseText($$"""
            {{scope}}
            {{siblings}}
            class Consumer {
                {{nested}}
                func Use(value: Item<int>) {}
            }
            """);
        var imports = SyntaxTree.ParseText("namespace Contracts\nclass Item {}\nclass Item<T> {}");
        var compilation = Compilation.Create("SignatureArity", scope.Contains("import", StringComparison.Ordinal)
            ? [imports, tree] : [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceTypeDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        MemberSignatureDeclarationPass.DeclareMethodSignature(model, declaration);
        Assert.True(compilation.TryGetMethodSymbol(declaration, out var method));
        var preliminary = Assert.Single(method.Parameters).Type;
        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var bound = Assert.Single(Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration)).Parameters).Type;
        var named = Assert.IsAssignableFrom<NamedTypeSymbol>(bound);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(named.TypeArguments).SpecialType);
        Assert.True(SymbolEqualityComparer.Default.Equals(bound, preliminary), $"Expected {bound}, got {preliminary}");
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void OpenGenericSourceImport_BindsOnFirstDiagnosticQuery(bool consumerFirst)
    {
        var declarations = SyntaxTree.ParseText("""
            namespace Contracts
            class Pair {}
            class Pair<T, U> {}
            """);
        var consumer = SyntaxTree.ParseText("""
            import Contracts.Pair<,>
            class Consumer {
                func Use(value: Pair<int, string>) {}
            }
            """);
        var compilation = Compilation.Create("ColdImport", consumerFirst
            ? [consumer, declarations] : [declarations, consumer], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(consumer);
        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var declaration = consumer.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));
        var pair = Assert.IsAssignableFrom<NamedTypeSymbol>(Assert.Single(method.Parameters).Type);
        Assert.Same(compilation.Assembly, pair.ContainingAssembly);
        Assert.Collection(pair.TypeArguments,
            first => Assert.Equal(SpecialType.System_Int32, first.SpecialType),
            second => Assert.Equal(SpecialType.System_String, second.SpecialType));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("class Container { func Echo<U: class>(value: U) -> U where U: Marker => value }", false)]
    [InlineData("extension Items<T> for T[] where T: struct { func Echo<U: class>(value: U) -> U where U: Marker => value }", true)]
    public void PreliminaryMethod_PreservesParameterOwnersAndConstraints(string source, bool extension)
    {
        var tree = SyntaxTree.ParseText("interface Marker {}\n" + source);
        var compilation = Compilation.Create("GenericSignatures", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceTypeDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        MemberSignatureDeclarationPass.DeclareMethodSignature(model, declaration);
        Assert.True(compilation.TryGetMethodSymbol(declaration, out var method));
        CheckSignature(method);

        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        CheckSignature(Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration)));

        void CheckSignature(MethodSymbol symbol)
        {
            Assert.Equal(extension ? 2 : 1, symbol.TypeParameters.Length);
            if (extension)
            {
                var receiver = symbol.TypeParameters[0];
                Assert.Equal(0, receiver.Ordinal);
                Assert.Same(symbol, receiver.ContainingSymbol);
                Assert.Equal(TypeParameterConstraintKind.ValueType, receiver.ConstraintKind);
                Assert.Same(receiver, Assert.IsAssignableFrom<ArrayTypeSymbol>(symbol.Parameters[0].Type).ElementType);
            }

            var parameter = symbol.TypeParameters[^1];
            Assert.Equal(extension ? 1 : 0, parameter.Ordinal);
            Assert.Same(symbol, parameter.ContainingSymbol);
            Assert.Equal(TypeParameterConstraintKind.ReferenceType | TypeParameterConstraintKind.TypeConstraint, parameter.ConstraintKind);
            Assert.Same(parameter, symbol.Parameters[^1].Type);
            Assert.Same(parameter, symbol.ReturnType);
        }
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData("callback: (int, string) -> bool")]
    [InlineData("callback: int -> string")]
    [InlineData("callback: () -> unit")]
    [InlineData("values: int ...")]
    public void DotNet_PreliminaryParameterMatchesBoundSignature(string parameter)
        => CheckParameter(parameter, TargetPlatform.DotNet);

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("callback: (int, string) -> bool")]
    [InlineData("callback: int -> string")]
    [InlineData("callback: () -> unit")]
    [InlineData("values: int ...")]
    public void NeoClrWithHostReferences_PreliminaryParameterMatchesBoundSignature(string parameter)
        => CheckParameter(parameter, TargetPlatform.NeoCLR);

    private static void CheckParameter(string parameter, TargetPlatform target)
    {
        var tree = SyntaxTree.ParseText($"class Container {{ func Run({parameter}) {{}} }}");
        var compilation = Compilation.Create("ParameterSignatures", [tree], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        compilation.EnsureSourceTypeDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        MemberSignatureDeclarationPass.DeclareMethodSignature(model, declaration);
        Assert.True(compilation.TryGetMethodSymbol(declaration, out var method));
        var preliminary = Assert.Single(method.Parameters);
        Assert.NotEqual(TypeKind.Error, preliminary.Type.TypeKind);
        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var bound = Assert.Single(Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration)).Parameters);
        Assert.Equal(bound.IsVarParams, preliminary.IsVarParams);
        Assert.True(SymbolEqualityComparer.Default.Equals(bound.Type, preliminary.Type),
            $"Expected {bound.Type}, got {preliminary.Type}");
    }

    [Theory]
    [InlineData("import Raven.CodeAnalysis.Syntax.InternalSyntax.*", "DiagnosticInfo")]
    [InlineData("import Raven.CodeAnalysis.Syntax.InternalSyntax.DiagnosticInfo", "DiagnosticInfo")]
    [InlineData("", "Raven.CodeAnalysis.Syntax.InternalSyntax.DiagnosticInfo")]
    [Trait("Target", "Shared")]
    public void ImportedSkeletonParameter_PrefersSourceOverBootstrapMetadata(string import, string typeName)
    {
        var source = SyntaxTree.ParseText("""
            namespace Raven.CodeAnalysis.Syntax.InternalSyntax
            public class DiagnosticInfo {}
            """);
        var consumer = SyntaxTree.ParseText($$"""
            namespace Port
            {{import}}
            public class Consumer {
                func Use(value: {{typeName}}?[]) {}
            }
            """);
        var references = TestMetadataReferences.Default.Append(
            MetadataReference.CreateFromFile(typeof(Raven.CodeAnalysis.Syntax.GreenNode).Assembly.Location)).ToArray();
        var compilation = Compilation.Create("SkeletonOwnership", [source, consumer], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var expected = compilation.GetTypeByMetadataName("Raven.CodeAnalysis.Syntax.InternalSyntax.DiagnosticInfo")!;
        Assert.Same(compilation.Assembly, expected.ContainingAssembly);
        var model = compilation.GetSemanticModel(consumer);
        var declaration = consumer.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var containingType = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        var parameter = declaration.DescendantNodes().OfType<ParameterSyntax>().Single();
        var type = MemberSignatureDeclarationPass.ResolveSkeletonType(model, parameter.TypeAnnotation!.Type,
            compilation.ErrorTypeSymbol, containingType);
        var array = Assert.IsAssignableFrom<ArrayTypeSymbol>(type);
        Assert.True(SymbolEqualityComparer.Default.Equals(expected, array.ElementType.GetNonNullableType()));
        Assert.Same(compilation.Assembly, array.ElementType.GetNonNullableType().ContainingAssembly);
    }

    [Fact]
    public void PrimaryConstructorMethodBody_DoesNotReportDuplicateSkeletonCandidate()
    {
        const string source = """
import System.*
import System.Threading.Tasks.*

union Optional<T> {
    case Some(value: T)
    case None
}

let foo = Foo(42)
let result = await foo(true)

class Foo(value: int) {
    async func Test(flag: bool) -> Task<Optional<int>> {
        await Task.Delay(20)

        if flag {
            return .Some(value)
        }

        return .None
    }

    func self(flag: bool) -> Task<Optional<int>> {
        return Test(flag)
    }
}
""";

        var (compilation, _) = CreateCompilation(source);

        var diagnostics = compilation.GetDiagnostics();

        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        Assert.DoesNotContain(
            diagnostics,
            diagnostic => diagnostic.ToString().Contains("ambiguous", StringComparison.OrdinalIgnoreCase));
    }
}
