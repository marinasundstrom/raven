using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class TypeSyntaxResolutionTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void NestedScopeRetainsOuterTypeParametersWhenImportsAreOverridden(bool method)
    {
        const string source = """
            class Outer<T> {
                class Inner<U> {
                    func Read<V>(value: T) -> T => value
                }
            }
            """;
        var (compilation, tree) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Last();
        var inner = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        var outer = Assert.IsAssignableFrom<NamedTypeSymbol>(inner.ContainingType);
        var read = Assert.Single(inner.GetMembers("Read").OfType<MethodSymbol>());
        var typeBinder = new ClassDeclarationBinder(model.GetBinder(declaration), inner, declaration);
        Binder binder = method ? new MethodBinder(read, typeBinder) : typeBinder;
        var syntax = SyntaxFactory.IdentifierName("T");
        var options = new Binder.TypeResolutionOptions
        {
            ImportedScopesOverride = [],
            TypeParameterSubstitutions = new Dictionary<string, TypeSymbol> { ["T"] = compilation.GetSpecialType(SpecialType.System_Int32) },
            SubstitutionPrecedence = Binder.SubstitutionPrecedence.BinderWins
        };
        Assert.Same(Assert.Single(outer.TypeParameters), binder.BindType(syntax, options).ResolvedType);
    }

    [Fact, Trait("Target", "Shared")]
    public void DirectCaseScopeDoesNotCaptureRootParameterInMethodBody()
    {
        const string source = """
            sealed interface Expr<T> {
                class Case : Expr<int> {
                    func Read() {
                        let local: T = 1
                    }
                }
            }
            """;
        var (compilation, tree) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single().TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(syntax));
        var result = binder.BindType(syntax);
        Assert.False(result.Success);
        Assert.Contains(Binder.TypeResolutionFailureKind.TypeNotFound, result.FailureKinds);
        Assert.Contains(compilation.GetDiagnostics(), diagnostic =>
            diagnostic.Severity == DiagnosticSeverity.Error && diagnostic.Location.SourceSpan == syntax.Span);
    }

    [Fact, Trait("Target", "Shared")]
    public void DirectCaseScopeRetainsItsOwnParameterInMethodBody()
    {
        const string source = """
            sealed interface Expr<T> {
                class Case<U> : Expr<U> {
                    func Read(value: U) {
                        let local: U = value
                    }
                }
            }
            """;
        var (compilation, tree) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single().TypeAnnotation!.Type;
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var owner = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        Assert.Same(Assert.Single(owner.TypeParameters), model.GetBinder(syntax).BindType(syntax).ResolvedType);
    }

    [Theory]
    [InlineData("interface Child<T> : Parent<T> {}")]
    [InlineData("class Container { interface Child<T> : Parent<T> {} }")]
    [InlineData("interface Container { interface Child<T> : Parent<T> {} }")]
    public void GenericInterfaceBaseList_UsesItsOwnTypeParameterScope(string declaration)
    {
        var (compilation, tree) = CreateCompilation(
            "interface Parent<T> {}\n" + declaration,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<InterfaceDeclarationSyntax>()
            .Single(d => d.Identifier.ValueText == "Child");
        var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(syntax));
        var parent = Assert.Single(symbol.Interfaces);
        Assert.Equal("Parent", parent.Name);
        Assert.True(SymbolEqualityComparer.Default.Equals(
            Assert.Single(symbol.TypeParameters), Assert.Single(parent.TypeArguments)));

        using var stream = new System.IO.MemoryStream();
        var emitted = compilation.Emit(stream);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        var assembly = System.Reflection.Assembly.Load(stream.ToArray());
        var child = assembly.GetTypes().Single(t => t.Name == "Child`1");
        Assert.Equal(Assert.Single(child.GetGenericArguments()),
            Assert.Single(Assert.Single(child.GetInterfaces()).GetGenericArguments()));
    }

    [Fact]
    public void BindTypeSyntaxAndReport_ResolvesPredefinedType()
    {
        const string source = "let value: int = 0";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var resolved = binder.BindTypeSyntaxAndReport(typeSyntax);

        Assert.Equal(SpecialType.System_Int32, resolved.SpecialType);
    }

    [Fact]
    public void BindTypeSyntaxAndReport_ResolvesDecimalPredefinedType()
    {
        const string source = "let value: decimal = 1m";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var resolved = binder.BindTypeSyntaxAndReport(typeSyntax);

        Assert.Equal(SpecialType.System_Decimal, resolved.SpecialType);
    }

    [Fact]
    public void BindTypeSyntaxAndReport_BindsTupleType()
    {
        const string source = """
let pair: (int, string) = (1, "x")
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var resolved = binder.BindTypeSyntaxAndReport(typeSyntax);

        Assert.Equal(TypeKind.Tuple, resolved.TypeKind);
        Assert.DoesNotContain(
            binder.Diagnostics.AsEnumerable(),
            d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void BindTypeSyntax_BindsTupleType()
    {
        const string source = """
let pair: (left: int, right: string) = (1, "x")
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var result = binder.BindTypeSyntax(typeSyntax);

        Assert.True(result.Success);
        var tupleType = Assert.IsAssignableFrom<TupleTypeSymbol>(result.ResolvedType);
        Assert.Equal(2, tupleType.TupleElements.Length);
        Assert.Equal("left", tupleType.TupleElements[0].Name);
        Assert.Equal(SpecialType.System_Int32, tupleType.TupleElements[0].Type.SpecialType);
        Assert.Equal("right", tupleType.TupleElements[1].Name);
        Assert.Equal(SpecialType.System_String, tupleType.TupleElements[1].Type.SpecialType);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetFunctionWithOneNamedTupleParameterPreservesElementNames()
    {
        const string source = """
            class Consumer {
                static func Read(callback: ((`first name`: int, second: string)) -> bool) {}
            }
            """;
        var (compilation, tree) = CreateCompilation(source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var syntax = Assert.Single(tree.GetRoot().DescendantNodes().OfType<FunctionTypeSyntax>());
        var model = compilation.GetSemanticModel(tree);
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(syntax).Type);
        var invoke = Assert.IsAssignableFrom<MethodSymbol>(type.GetDelegateInvokeMethod());
        var tuple = Assert.IsAssignableFrom<TupleTypeSymbol>(Assert.Single(invoke.Parameters).Type);
        Assert.Equal(new[] { "first name", "second" }, tuple.TupleElements.Select(element => element.Name));
        Assert.Equal(SpecialType.System_Boolean, invoke.ReturnType.SpecialType);
    }

    [Fact]
    public void BindTypeSyntax_BindsFunctionType()
    {
        const string source = "let callback: (int, string) -> bool = null";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var result = binder.BindTypeSyntax(typeSyntax);

        Assert.True(result.Success);
        var functionType = Assert.IsAssignableFrom<NamedTypeSymbol>(result.ResolvedType);
        Assert.Equal(TypeKind.Delegate, functionType.TypeKind);
        var invoke = functionType.GetDelegateInvokeMethod();
        Assert.NotNull(invoke);
        Assert.Equal(2, invoke!.Parameters.Length);
        Assert.Equal(SpecialType.System_Int32, invoke.Parameters[0].Type.SpecialType);
        Assert.Equal(SpecialType.System_String, invoke.Parameters[1].Type.SpecialType);
        Assert.Equal(SpecialType.System_Boolean, invoke.ReturnType.SpecialType);
    }

    [Fact]
    public void BindTypeSyntax_BindsUnitType()
    {
        const string source = "let value: () = ()";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var result = binder.BindTypeSyntax(typeSyntax);

        Assert.True(result.Success);
        Assert.Equal(SpecialType.System_Unit, result.ResolvedType.SpecialType);
    }

    [Fact]
    public void DeclarationBinding_BindsGenericBaseTypeAndInterfaceViaBindTypeSyntax()
    {
        const string source = """
interface Marker<T> {}
abstract class Base<T> {}
class Derived : Base<int>, Marker<string> {}
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>()
            .Single(static x => x.Identifier.ValueText == "Derived");
        var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));

        var baseType = Assert.IsAssignableFrom<NamedTypeSymbol>(symbol.BaseType);
        Assert.Equal("Base", baseType.Name);
        Assert.Single(baseType.TypeArguments);
        Assert.Equal(SpecialType.System_Int32, baseType.TypeArguments[0].SpecialType);

        var implemented = Assert.Single(symbol.Interfaces);
        Assert.Equal("Marker", implemented.Name);
        Assert.Single(implemented.TypeArguments);
        Assert.Equal(SpecialType.System_String, implemented.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void DeclarationBinding_BindsInterfaceBaseListViaBindTypeSyntax()
    {
        const string source = """
interface Parent<T> {}
interface Child : Parent<int> {}
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<InterfaceDeclarationSyntax>()
            .Single(static x => x.Identifier.ValueText == "Child");
        var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));

        var implemented = Assert.Single(symbol.Interfaces);
        Assert.Equal("Parent", implemented.Name);
        Assert.Single(implemented.TypeArguments);
        Assert.Equal(SpecialType.System_Int32, implemented.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void SemanticModel_GetTypeInfo_BindsFunctionTypeSyntax()
    {
        const string source = "let callback: (int, string) -> bool = null";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeInfo = model.GetTypeInfo(declarator.TypeAnnotation!.Type);

        var functionType = Assert.IsAssignableFrom<NamedTypeSymbol>(typeInfo.Type);
        Assert.Equal(TypeKind.Delegate, functionType.TypeKind);
        var invoke = functionType.GetDelegateInvokeMethod();
        Assert.NotNull(invoke);
        Assert.Equal(SpecialType.System_Boolean, invoke!.ReturnType.SpecialType);
        Assert.Equal(2, invoke.Parameters.Length);
        Assert.Equal(SpecialType.System_Int32, invoke.Parameters[0].Type.SpecialType);
        Assert.Equal(SpecialType.System_String, invoke.Parameters[1].Type.SpecialType);
    }

    [Fact]
    public void SemanticModel_GetSymbolInfo_OnTypeSyntax_UsesBindTypeSyntaxPath()
    {
        const string source = """
import System.Collections.Generic.*
let values: List<int> = null
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var symbolInfo = model.GetSymbolInfo(declarator.TypeAnnotation!.Type);

        var named = Assert.IsAssignableFrom<NamedTypeSymbol>(symbolInfo.Symbol);
        Assert.Equal("List", named.Name);
        Assert.Single(named.TypeArguments);
        Assert.Equal(SpecialType.System_Int32, named.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void TryResolveNamedTypeFromTypeSyntax_ReturnsFalseForNonNamedResolvedType()
    {
        const string source = "let values: int[] = []";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var ok = binder.TryResolveNamedTypeFromTypeSyntax(typeSyntax, out var namedType);

        Assert.False(ok);
        Assert.Null(namedType);
    }

    [Fact]
    public void BindTypeSyntaxAndReport_WithOptions_AppliesTypeParameterSubstitution()
    {
        const string source = "let value: T = 0";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var options = new Binder.TypeResolutionOptions
        {
            TypeParameterSubstitutions = new Dictionary<string, TypeSymbol>
            {
                ["T"] = compilation.GetSpecialType(SpecialType.System_Int32)
            }
        };

        var resolved = binder.BindTypeSyntaxAndReport(typeSyntax, options);

        Assert.Equal(SpecialType.System_Int32, resolved.SpecialType);
    }

    [Fact]
    public void TryBindNamedTypeFromTypeSyntax_WithOptions_AppliesTypeParameterSubstitution()
    {
        const string source = "let value: T = 0";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var options = new Binder.TypeResolutionOptions
        {
            TypeParameterSubstitutions = new Dictionary<string, TypeSymbol>
            {
                ["T"] = compilation.GetSpecialType(SpecialType.System_Int32)
            }
        };

        var ok = binder.TryBindNamedTypeFromTypeSyntax(typeSyntax, out var named, options);

        Assert.True(ok);
        Assert.NotNull(named);
        Assert.Equal(SpecialType.System_Int32, named!.SpecialType);
    }

    [Fact]
    public void TryBindNamedTypeFromTypeSyntax_ReportDiagnosticsFalse_DoesNotAddDiagnosticsOnFailure()
    {
        const string source = "let value: MissingType = 0";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));
        var before = binder.Diagnostics.AsEnumerable().Count();

        var ok = binder.TryBindNamedTypeFromTypeSyntax(typeSyntax, out var namedType, reportDiagnostics: false);
        var after = binder.Diagnostics.AsEnumerable().Count();

        Assert.False(ok);
        Assert.Null(namedType);
        Assert.Equal(before, after);
    }

    [Fact]
    public void TryBindNamedTypeFromTypeSyntax_ReportDiagnosticsTrue_AddsDiagnosticsOnFailure()
    {
        const string source = "let value: MissingType = 0";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));
        var before = binder.Diagnostics.AsEnumerable().Count();

        var ok = binder.TryBindNamedTypeFromTypeSyntax(typeSyntax, out var namedType, reportDiagnostics: true);
        var after = binder.Diagnostics.AsEnumerable().Count();

        Assert.False(ok);
        Assert.Null(namedType);
        Assert.True(after >= before);
    }

    [Fact]
    public void BindTypeSyntaxAndReport_MissingType_ProjectsDiagnostics()
    {
        const string source = "let value: MissingType = 0";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var resolved = binder.BindTypeSyntaxAndReport(typeSyntax);

        Assert.Equal(TypeKind.Error, resolved.TypeKind);
        Assert.Contains(
            binder.Diagnostics.AsEnumerable(),
            d => d.Descriptor == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext);
    }

    [Fact]
    public void BindTypeSyntaxAndReport_UnboundGenericIdentifier_ProjectsDiagnostics()
    {
        const string source = """
import System.Collections.Generic.*
let value: List = null
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var resolved = binder.BindTypeSyntaxAndReport(typeSyntax);

        Assert.Contains(
            binder.Diagnostics.AsEnumerable(),
            d => d.Descriptor == CompilerDiagnostics.TypeRequiresTypeArguments);
    }

    [Fact]
    public void BindTypeSyntaxAndReport_BindsTupleTypeViaBindType()
    {
        const string source = "let pair: (int, string) = (1, \"x\")";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var resolved = binder.BindTypeSyntaxAndReport(typeSyntax);

        Assert.Equal(TypeKind.Tuple, resolved.TypeKind);
        Assert.DoesNotContain(
            binder.Diagnostics.AsEnumerable(),
            d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("Container<Box>")]
    [InlineData("(Box, int)")]
    [InlineData("Box -> int")]
    [InlineData("int | Box")]
    [InlineData("int | Container<Box>")]
    public void NestedArityFailureReportsTheInnerNameAndRequiredCount(string type)
    {
        var (compilation, tree) = CreateCompilation(
            $"class Container<T> {{}}\nclass Box<A, B> {{}}\nlet value: {type} = null",
            options: new CompilationOptions(OutputKind.ConsoleApplication));
        var syntax = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single().TypeAnnotation!.Type;
        var box = syntax.DescendantNodes().OfType<IdentifierNameSyntax>().Single(n => n.Identifier.ValueText == "Box");
        var binder = compilation.GetSemanticModel(tree).GetBinder(syntax);
        var result = binder.BindTypeSyntax(syntax);
        var diagnostic = Binder.CreateTypeResolutionFailureDiagnostic(result, syntax);
        Assert.Equal(CompilerDiagnostics.TypeRequiresTypeArguments, diagnostic.Descriptor);
        Assert.Equal(box.Span, diagnostic.Location.SourceSpan);
        Assert.Equal(new object?[] { "Box", 2 }, diagnostic.GetMessageArgs());
    }

    [Fact]
    public void CreateTypeResolutionFailureDiagnostic_GenericArgumentFailure_ReportsSinglePrimaryDiagnostic()
    {
        const string source = """
import System.Collections.Generic.*
let value: List<MissingType> = null
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));
        var resolveResult = binder.BindType(typeSyntax);
        var diagnostic = Binder.CreateTypeResolutionFailureDiagnostic(resolveResult, typeSyntax);

        Assert.Equal(TypeKind.Error, resolveResult.ResolvedType.TypeKind);
        Assert.Equal(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext, diagnostic.Descriptor);
    }

    [Fact]
    public void CreateTypeResolutionFailureDiagnostic_ArrayElementFailure_ReportsSinglePrimaryDiagnostic()
    {
        const string source = "let values: MissingType[] = []";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));
        var resolveResult = binder.BindType(typeSyntax);
        var diagnostic = Binder.CreateTypeResolutionFailureDiagnostic(resolveResult, typeSyntax);

        Assert.Equal(TypeKind.Error, resolveResult.ResolvedType.TypeKind);
        Assert.Equal(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext, diagnostic.Descriptor);
    }

    [Fact]
    public void CreateTypeResolutionFailureDiagnostic_FailedResultWithoutIssues_UsesLocationlessFallback()
    {
        var (compilation, _) = CreateCompilation("let value: int = 0", options: new CompilationOptions(OutputKind.ConsoleApplication));
        var resolveResult = new Binder.ResolveTypeResult
        {
            ResolvedType = compilation.ErrorTypeSymbol,
            Failed = true
        };

        var diagnostic = Binder.CreateTypeResolutionFailureDiagnostic(resolveResult);

        Assert.Equal(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext, diagnostic.Descriptor);
        Assert.Equal(Location.None, diagnostic.Location);
    }

    [Fact]
    public void BindType_BindsMethodTypeParameterInScope()
    {
        const string source = """
class C {
    func M<T>(value: T) -> () {
        let local: T = value
    }
}
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var result = binder.BindType(typeSyntax);

        Assert.True(result.Success);
        var typeParameter = Assert.IsAssignableFrom<TypeParameterSymbol>(result.ResolvedType);
        Assert.Equal("T", typeParameter.Name);
    }

    [Fact]
    public void BindType_BindsContainingTypeParameterInScope()
    {
        const string source = """
class Box<T> {
    func M(value: T) -> () {
        let local: T = value
    }
}
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var result = binder.BindType(typeSyntax);

        Assert.True(result.Success);
        var typeParameter = Assert.IsAssignableFrom<TypeParameterSymbol>(result.ResolvedType);
        Assert.Equal("T", typeParameter.Name);
    }

    [Fact]
    public void BindType_BindsContainingTypeParameterInTypeDeclarationBinderScope()
    {
        const string source = """
class Box<T> {
    val item: T
}
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        var typeSyntax = declarator.Type.Type;
        var binder = model.GetBinder(typeSyntax);

        var result = binder.BindType(typeSyntax);

        Assert.True(result.Success);
        var typeParameter = Assert.IsAssignableFrom<TypeParameterSymbol>(result.ResolvedType);
        Assert.Equal("T", typeParameter.Name);
    }

    [Fact]
    public void BindTypeSyntax_BindsQualifiedGenericType()
    {
        const string source = "let values: System.Collections.Generic.List<int> = null";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var result = binder.BindTypeSyntax(typeSyntax);

        Assert.True(result.Success);
        var named = Assert.IsAssignableFrom<NamedTypeSymbol>(result.ResolvedType);
        Assert.Equal("List", named.Name);
        Assert.Single(named.TypeArguments);
        Assert.Equal(SpecialType.System_Int32, named.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void BindTypeSyntax_PreservesOuterArgumentsThroughNonGenericOwner()
    {
        const string source = """
            class Outer<T> {
                class Middle {
                    class Inner<U> {
                        func Echo(item: T) -> T => item
                    }
                }
            }

            func Probe(input: Outer<int>.Middle.Inner<string>) -> int {
                let value: Outer<int>.Middle.Inner<string> = input
                return value.Echo(42)
            }
            """;

        var (compilation, tree) = CreateCompilation(source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Last().TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(compilation.GetSemanticModel(tree).GetBinder(syntax));
        var result = binder.BindTypeSyntax(syntax);

        Assert.True(result.Success);
        var inner = Assert.IsAssignableFrom<NamedTypeSymbol>(result.ResolvedType);
        Assert.Equal(SpecialType.System_String, Assert.Single(inner.TypeArguments).SpecialType);
        var echo = Assert.Single(inner.GetMembers("Echo").OfType<MethodSymbol>());
        Assert.Equal(SpecialType.System_Int32, echo.ReturnType.SpecialType);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(echo.Parameters).Type.SpecialType);
        var middle = Assert.IsAssignableFrom<NamedTypeSymbol>(inner.ContainingType);
        Assert.Equal("Middle", middle.Name);
        Assert.Empty(middle.TypeArguments);
        var outer = Assert.IsAssignableFrom<NamedTypeSymbol>(middle.ContainingType);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(outer.TypeArguments).SpecialType);
    }

    [Fact]
    public void BindTypeSyntax_BindsNestedGenericTypeFromConstructedContainingType()
    {
        const string source = """
class Outer<T> {
    class Inner<U> { }
}

let value: Outer<int>.Inner<string> = null
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Last();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var result = binder.BindTypeSyntax(typeSyntax);

        Assert.True(result.Success);
        var named = Assert.IsAssignableFrom<NamedTypeSymbol>(result.ResolvedType);
        Assert.Equal("Inner", named.Name);
        Assert.NotNull(named.ContainingType);
        Assert.Equal("Outer", named.ContainingType!.Name);
        Assert.Single(named.ContainingType.TypeArguments);
        Assert.Equal(SpecialType.System_Int32, named.ContainingType.TypeArguments[0].SpecialType);
        Assert.Single(named.TypeArguments);
        Assert.Equal(SpecialType.System_String, named.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void BindTypeSyntax_SelectsNestedTypeByAuthoredArity()
    {
        const string source = """
class Outer {
    class Callback { }
    class Callback<T> { }
}

let plain: Outer.Callback = null
let generic: Outer.Callback<int> = null
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarators = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();

        var plainSyntax = declarators[0].TypeAnnotation!.Type;
        var plainBinder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(plainSyntax));
        var plainResult = plainBinder.BindTypeSyntax(plainSyntax);

        Assert.True(plainResult.Success);
        var plainType = Assert.IsAssignableFrom<NamedTypeSymbol>(plainResult.ResolvedType);
        Assert.Equal(0, plainType.Arity);

        var genericSyntax = declarators[1].TypeAnnotation!.Type;
        var genericBinder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(genericSyntax));
        var genericResult = genericBinder.BindTypeSyntax(genericSyntax);

        Assert.True(genericResult.Success);
        var genericType = Assert.IsAssignableFrom<NamedTypeSymbol>(genericResult.ResolvedType);
        Assert.Equal(1, genericType.Arity);
        Assert.Equal(SpecialType.System_Int32, genericType.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void BindTypeSyntax_SelectsReferencedNestedTypeByAuthoredArity()
    {
        const string source = """
let plain: Raven.CodeAnalysis.Semantics.Tests.NestedArityMetadataFixtures.Outer.Callback = null
let generic: Raven.CodeAnalysis.Semantics.Tests.NestedArityMetadataFixtures.Outer.Callback<int> = null
""";

        var (compilation, tree) = CreateCompilation(
            source,
            references:
            [
                .. GetMetadataReferences(),
                MetadataReference.CreateFromFile(typeof(NestedArityMetadataFixtures).Assembly.Location),
            ],
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarators = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();

        var plainSyntax = declarators[0].TypeAnnotation!.Type;
        var plainType = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(plainSyntax).Type);
        Assert.Equal(0, plainType.Arity);
        Assert.Equal("Callback", model.GetSymbolInfo(plainSyntax).Symbol?.Name);

        var genericSyntax = declarators[1].TypeAnnotation!.Type;
        var genericType = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(genericSyntax).Type);
        Assert.Equal(1, genericType.Arity);
        Assert.Equal(SpecialType.System_Int32, genericType.TypeArguments[0].SpecialType);
        Assert.Equal("Callback", model.GetSymbolInfo(genericSyntax).Symbol?.Name);
    }

    [Fact]
    public void QualifiedConstructionAndTypeOf_SelectNestedTypeByAuthoredArity()
    {
        const string source = """
class Outer {
    class Callback { }
    class Callback<T> { }
}

let plain = Outer.Callback()
let generic = Outer.Callback<int>()
let plainType = typeof(Outer.Callback)
let genericType = typeof(Outer.Callback<int>)
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var declarators = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();
        var plainType = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(declarators[0].Initializer!.Value).Type);
        var genericType = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(declarators[1].Initializer!.Value).Type);

        Assert.Equal(0, plainType.Arity);
        Assert.Equal(1, genericType.Arity);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("class Outer { public class Box<T> {} }", "Outer.Box")]
    [InlineData("", "System.Collections.Generic.List")]
    public void QualifiedMissingTypeArgumentsRetainTheDefinition(string declaration, string name)
    {
        var (compilation, tree) = CreateCompilation(
            $"{declaration}\nlet value: {name} = null",
            options: new CompilationOptions(OutputKind.ConsoleApplication));
        var syntax = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single().TypeAnnotation!.Type;
        var binder = compilation.GetSemanticModel(tree).GetBinder(syntax);
        var result = binder.BindTypeSyntax(syntax);
        Assert.Equal(Binder.TypeResolutionFailureKind.ArityMismatch, Assert.Single(result.FailureKinds));
        Assert.Equal(1, result.ResolvedNamedDefinition?.Arity);
        binder.BindTypeSyntaxAndReport(syntax);
        Assert.Contains(binder.Diagnostics.AsEnumerable(), d => d.Descriptor == CompilerDiagnostics.TypeRequiresTypeArguments);
    }

    [Fact]
    public void BindTypeSyntax_ReportsMissingNestedTypeArity()
    {
        const string source = """
class Outer {
    class Callback { }
    class Callback<T> { }
}

let invalid: Outer.Callback<int, string> = null
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));
        var result = binder.BindTypeSyntax(typeSyntax);

        Assert.False(result.Success);
        Assert.Contains(Binder.TypeResolutionFailureKind.ArityMismatch, result.FailureKinds);
    }

    [Fact]
    public void BindTypeSyntax_RejectsNestedGenericTypeFromOpenContainingType()
    {
        const string source = """
class Outer<T> {
    public class Inner<U> { }
}

let value: Outer.Inner<string> = null
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Last();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var result = binder.BindTypeSyntax(typeSyntax);

        Assert.False(result.Success);
        Assert.Contains(Binder.TypeResolutionFailureKind.ArityMismatch, result.FailureKinds);
    }

    [Fact]
    public void BindTypeSyntax_BindsArrayOfQualifiedGenericType()
    {
        const string source = "let values: System.Collections.Generic.List<int>[] = []";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var result = binder.BindTypeSyntax(typeSyntax);

        Assert.True(result.Success);
        var arrayType = Assert.IsAssignableFrom<ArrayTypeSymbol>(result.ResolvedType);
        var elementNamed = Assert.IsAssignableFrom<NamedTypeSymbol>(arrayType.ElementType);
        Assert.Equal("List", elementNamed.Name);
        Assert.Single(elementNamed.TypeArguments);
        Assert.Equal(SpecialType.System_Int32, elementNamed.TypeArguments[0].SpecialType);
    }

    [Fact]
    public void BindTypeSyntax_BindsNullablePredefinedType()
    {
        const string source = "let value: int? = null";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var result = binder.BindTypeSyntax(typeSyntax);

        Assert.True(result.Success);
        Assert.True(result.ResolvedType.IsNullable);
        var underlying = result.ResolvedType.GetNullableUnderlyingType();
        Assert.NotNull(underlying);
        Assert.Equal(SpecialType.System_Int32, underlying!.SpecialType);
    }

    [Fact]
    public void BindTypeSyntax_WithSubstitutionPrecedence_BinderWins_UsesInScopeTypeParameter()
    {
        const string source = """
class C {
    func M<T>(value: T) -> () {
        let local: T = value
    }
}
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var options = new Binder.TypeResolutionOptions
        {
            TypeParameterSubstitutions = new Dictionary<string, TypeSymbol>
            {
                ["T"] = compilation.GetSpecialType(SpecialType.System_Int32)
            },
            SubstitutionPrecedence = Binder.SubstitutionPrecedence.BinderWins
        };

        var result = binder.BindTypeSyntax(typeSyntax, options);

        Assert.True(result.Success);
        var typeParameter = Assert.IsAssignableFrom<TypeParameterSymbol>(result.ResolvedType);
        Assert.Equal("T", typeParameter.Name);
    }

    [Fact]
    public void BindTypeSyntax_WithSubstitutionPrecedence_OptionsWin_UsesOptionSubstitution()
    {
        const string source = """
class C {
    func M<T>(value: T) -> () {
        let local: T = value
    }
}
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var options = new Binder.TypeResolutionOptions
        {
            TypeParameterSubstitutions = new Dictionary<string, TypeSymbol>
            {
                ["T"] = compilation.GetSpecialType(SpecialType.System_Int32)
            },
            SubstitutionPrecedence = Binder.SubstitutionPrecedence.OptionsWin
        };

        var result = binder.BindTypeSyntax(typeSyntax, options);

        Assert.True(result.Success);
        Assert.Equal(SpecialType.System_Int32, result.ResolvedType.SpecialType);
    }

    [Fact]
    public void BindTypeSyntax_WithImportedScopesOverride_CanRestrictAndAllowLookup()
    {
        const string source = """
import System.Collections.Generic.*
let value: List<int> = null
""";

        var (compilation, tree) = CreateCompilation(
            source,
            options: new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var typeSyntax = declarator.TypeAnnotation!.Type;
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(typeSyntax));

        var restricted = binder.BindTypeSyntax(
            typeSyntax,
            new Binder.TypeResolutionOptions
            {
                ImportedScopesOverride = new[] { compilation.GlobalNamespace }
            });

        Assert.False(restricted.Success);

        var systemNs = compilation.GlobalNamespace.LookupNamespace("System");
        var collectionsNs = systemNs?.LookupNamespace("Collections");
        var genericNs = collectionsNs?.LookupNamespace("Generic");
        Assert.NotNull(genericNs);

        var allowed = binder.BindTypeSyntax(
            typeSyntax,
            new Binder.TypeResolutionOptions
            {
                ImportedScopesOverride = new[] { genericNs! }
            });

        Assert.True(allowed.Success);
        var named = Assert.IsAssignableFrom<NamedTypeSymbol>(allowed.ResolvedType);
        Assert.Equal("List", named.Name);
        Assert.Single(named.TypeArguments);
        Assert.Equal(SpecialType.System_Int32, named.TypeArguments[0].SpecialType);
    }
}
