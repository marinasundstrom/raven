using System.Linq;

using Microsoft.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class IsPatternSemanticTests : DiagnosticTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("System")]
    [InlineData("System.Collections")]
    public void NamespaceInPropertyPattern_ReportsInvalidType(string name)
    {
        var tree = Raven.CodeAnalysis.Syntax.SyntaxTree.ParseText($"func Test(value: object) -> bool => value is {name} {{ }}");
        var compilation = Compilation.Create("NamespacePattern", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0103", diagnostic.Id);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("nuint", "-1")]
    [InlineData("nuint?", "-1")]
    [InlineData("uint", "-1")]
    [InlineData("byte", "256")]
    [InlineData("short", "-32769")]
    public void ConstantPatternOutsideIntegralRangeReportsDiagnostic(string type, string literal)
    {
        var verifier = CreateVerifier(
            $"func Test(value: {type}) -> bool => value is {literal}",
            [new DiagnosticResult("RAV2102").WithAnySpan().WithArguments("int", type.Replace("nuint", "UIntPtr"))]);
        verifier.Verify();
    }

    [Fact]
    public void IsPattern_WithQualifiedMetadataType_BindsDeclaredType()
    {
        const string source = """
let member: object = 0
let result = member is System.Reflection.MethodInfo method
""";

        var verifier = CreateVerifier(source);
        var result = verifier.GetResult();

        Assert.Empty(result.UnexpectedDiagnostics);
        Assert.Empty(result.MissingDiagnostics);

        var tree = result.Compilation.SyntaxTrees.Single();
        var model = result.Compilation.GetSemanticModel(tree);

        var isPattern = tree.GetRoot()
            .DescendantNodes()
            .OfType<IsPatternExpressionSyntax>()
            .Single();

        var bound = Assert.IsType<BoundIsPatternExpression>(model.GetBoundNode(isPattern));
        var declaration = Assert.IsType<BoundDeclarationPattern>(bound.Pattern);
        var designator = Assert.IsType<BoundSingleVariableDesignator>(declaration.Designator);

        var methodInfoType = result.Compilation.GetTypeByMetadataName("System.Reflection.MethodInfo");
        Assert.NotNull(methodInfoType);

        var declaredDisplay = declaration.DeclaredType.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat);
        var expectedDisplay = methodInfoType!.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat);

        Assert.Equal(expectedDisplay, declaredDisplay); // ensure diagnostic clarity
        Assert.Equal("method", designator.Local.Name);
        Assert.False(designator.Local.IsMutable);

        var declaredAssembly = declaration.DeclaredType.ContainingAssembly;
        Assert.NotNull(declaredAssembly);

        var expectedType = declaredAssembly!.GetTypeByMetadataName("System.Reflection.MethodInfo");
        Assert.NotNull(expectedType);
        Assert.True(
            SymbolEqualityComparer.Default.Equals(expectedType, declaration.DeclaredType),
            declaredDisplay);

        var localAssembly = designator.Local.Type.ContainingAssembly;
        Assert.NotNull(localAssembly);
        Assert.Equal(declaredAssembly, localAssembly);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void ExplicitDeclarationPatternTypeParameterSurvivesInputInference()
    {
        var tree = Raven.CodeAnalysis.Syntax.SyntaxTree.ParseText("""
            class Box<U> {}
            func Check<T>(value: Box<int>) -> bool {
                return value is Box<T> capture
            }
            """);
        var compilation = Compilation.Create("ExplicitPatternArguments", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == Raven.CodeAnalysis.DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<IsPatternExpressionSyntax>().Single();
        var bound = Assert.IsType<BoundIsPatternExpression>(compilation.GetSemanticModel(tree).GetBoundNode(syntax));
        var declaration = Assert.IsType<BoundDeclarationPattern>(bound.Pattern);
        var local = Assert.IsType<BoundSingleVariableDesignator>(declaration.Designator).Local;
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(declaration.DeclaredType);
        var parameter = Assert.IsAssignableFrom<TypeParameterSymbol>(Assert.Single(type.TypeArguments));
        Assert.Equal("T", parameter.Name);
        Assert.True(SymbolEqualityComparer.Default.Equals(type, local.Type));
    }

    [Theory]
    [InlineData("object")]
    [InlineData("Other<int>")]
    public void OpenGenericDeclarationPatternWithoutMatchingInputStillRequiresArguments(string inputType)
    {
        var tree = Raven.CodeAnalysis.Syntax.SyntaxTree.ParseText($$"""
            class Box<T> { }
            class Other<T> { }
            func Test(value: {{inputType}}) -> bool {
                return value is Box box
            }
            """);
        var compilation = Compilation.Create("MissingPatternArguments", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));

        Assert.Contains(compilation.GetDiagnostics(), diagnostic =>
            diagnostic.Descriptor == CompilerDiagnostics.TypeRequiresTypeArguments);
    }

    [Fact]
    public void IsPattern_WithOpenGenericDeclarationType_InfersTypeArgumentsFromInput()
    {
        const string source = """
class Box<T> {}

func test(maybe: Box<int>) -> bool {
    if maybe is Box box {
        return true
    }

    return false
}
""";

        var verifier = CreateVerifier(source);
        var result = verifier.GetResult();

        Assert.Empty(result.UnexpectedDiagnostics);
        Assert.Empty(result.MissingDiagnostics);
        Assert.DoesNotContain(
            result.Compilation.GetDiagnostics(),
            d => d.Descriptor == CompilerDiagnostics.TypeRequiresTypeArguments);

        var tree = result.Compilation.SyntaxTrees.Single();
        var model = result.Compilation.GetSemanticModel(tree);

        var isPattern = tree.GetRoot()
            .DescendantNodes()
            .OfType<IsPatternExpressionSyntax>()
            .First();

        var bound = Assert.IsType<BoundIsPatternExpression>(model.GetBoundNode(isPattern));
        var declaration = Assert.IsType<BoundDeclarationPattern>(bound.Pattern);
        var designator = Assert.IsType<BoundSingleVariableDesignator>(declaration.Designator);

        var declaredDisplay = declaration.DeclaredType.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var localDisplay = designator.Local.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat);

        Assert.Equal("Box<int>", declaredDisplay);
        Assert.Equal("Box<int>", localDisplay);
        Assert.Equal("box", designator.Local.Name);
        Assert.False(designator.Local.IsMutable);
    }

    [Fact]
    public void IsPattern_OpenGenericWithoutMatchingInput_StillRequiresTypeArguments()
    {
        const string source = """
            class Box<T> {}
            func test(value: object) -> bool {
                return value is Box box
            }
            """;
        var compilation = CreateVerifier(source).GetResult().Compilation;
        Assert.Contains(compilation.GetDiagnostics(), diagnostic =>
            diagnostic.Descriptor == CompilerDiagnostics.TypeRequiresTypeArguments);
    }

    [Fact]
    public void IsPattern_WithCompetingNonGenericType_InfersGenericWhenNonGenericIsNotPatternCompatible()
    {
        const string source = """
class Box {}
class Box<T> {}

func test(maybe: Box<int>) -> bool {
    if maybe is Box box {
        return true
    }

    return false
}
""";

        var verifier = CreateVerifier(source);
        var result = verifier.GetResult();

        Assert.Empty(result.UnexpectedDiagnostics);
        Assert.Empty(result.MissingDiagnostics);
        Assert.DoesNotContain(
            result.Compilation.GetDiagnostics(),
            d => d.Descriptor == CompilerDiagnostics.TypeRequiresTypeArguments);

        var tree = result.Compilation.SyntaxTrees.Single();
        var model = result.Compilation.GetSemanticModel(tree);

        var isPattern = tree.GetRoot()
            .DescendantNodes()
            .OfType<IsPatternExpressionSyntax>()
            .First();

        var bound = Assert.IsType<BoundIsPatternExpression>(model.GetBoundNode(isPattern));
        var declaration = Assert.IsType<BoundDeclarationPattern>(bound.Pattern);
        var designator = Assert.IsType<BoundSingleVariableDesignator>(declaration.Designator);

        var declaredDisplay = declaration.DeclaredType.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var localDisplay = designator.Local.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat);

        Assert.Equal("Box<int>", declaredDisplay);
        Assert.Equal("Box<int>", localDisplay);
    }

    [Fact]
    public void IsPatternExpression_WithAndNotPropertyPatterns_BindsBothPropertyPatterns()
    {
        var code = """
class Box {
    var Flag: bool
}

class C {
    func Test(value: object) {
        if value is Box { Flag: true } and not Box { Flag: false } {
            ()
        }
    }
}
""";

        var verifier = CreateVerifier(code);
        var result = verifier.GetResult();

        Assert.Empty(result.UnexpectedDiagnostics);
        Assert.Empty(result.MissingDiagnostics);

        var tree = result.Compilation.SyntaxTrees.Single();
        var model = result.Compilation.GetSemanticModel(tree);
        var isPattern = tree.GetRoot().DescendantNodes().OfType<IsPatternExpressionSyntax>().Single();
        var bound = Assert.IsType<BoundIsPatternExpression>(model.GetBoundNode(isPattern));
        var andPattern = Assert.IsType<BoundAndPattern>(bound.Pattern);

        var left = Assert.IsType<BoundPropertyPattern>(andPattern.Left);
        var not = Assert.IsType<BoundNotPattern>(andPattern.Right);
        var right = Assert.IsType<BoundPropertyPattern>(not.Pattern);

        AssertBoxFlagProperty(left);
        AssertBoxFlagProperty(right);
    }

    [Fact]
    public void IsPropertyPattern_WithExplicitComparison_UsesExistingLocal()
    {
        var code = """
record class Person(Name: string)

class C {
    func Test(person: Person, name: string) {
        if person is { Name: == name } {
            name.Length
        }
    }
}
""";

        var verifier = CreateVerifier(code);
        var result = verifier.GetResult();

        Assert.Empty(result.UnexpectedDiagnostics);
        Assert.Empty(result.MissingDiagnostics);

        var tree = result.Compilation.SyntaxTrees.Single();
        var model = result.Compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var parameter = root.DescendantNodes()
            .OfType<ParameterSyntax>()
            .Single(p => p.Identifier.ValueText == "name");
        var isPattern = root.DescendantNodes()
            .OfType<IsPatternExpressionSyntax>()
            .Single();

        var parameterSymbol = Assert.IsAssignableFrom<ParameterSymbol>(model.GetDeclaredSymbol(parameter));
        var bound = Assert.IsType<BoundIsPatternExpression>(model.GetBoundNode(isPattern));
        var propertyPattern = Assert.IsType<BoundPropertyPattern>(bound.Pattern);
        var property = Assert.Single(propertyPattern.Properties);
        var comparisonPattern = Assert.IsType<BoundComparisonPattern>(property.Pattern);
        Assert.Equal(BoundComparisonPatternOperator.Equals, comparisonPattern.Operator);
        var parameterAccess = Assert.IsType<BoundParameterAccess>(comparisonPattern.Value);

        Assert.True(SymbolEqualityComparer.Default.Equals(parameterSymbol, parameterAccess.Parameter));
        Assert.Equal(SpecialType.System_String, parameterAccess.Type.SpecialType);
    }

    [Fact]
    public void IsPattern_WithBareRuntimeValue_RequiresExplicitComparison()
    {
        const string code = """
class C {
    func Test(x: int, b: int) {
        if x is b {
            return
        }
    }
}

func Main() { }
""";

        var verifier = CreateVerifier(code);
        var diagnostics = verifier.GetResult().Compilation.GetDiagnostics()
            .Where(diagnostic => diagnostic.Severity == Raven.CodeAnalysis.DiagnosticSeverity.Error)
            .ToArray();

        var diagnostic = Assert.Single(diagnostics);
        Assert.Equal("RAV1617", diagnostic.Descriptor.Id);
        Assert.Equal("b", diagnostic.Location.SourceTree!.GetText().ToString(diagnostic.Location.SourceSpan));
        Assert.Contains("use '== b'", diagnostic.GetMessage(), StringComparison.Ordinal);
    }

    [Fact]
    public void IfStatement_WithExplicitRuntimeComparisonPattern_Binds()
    {
        const string code = """
class C {
    func Test(x: int, b: int) {
        if x is == b {
            return
        }
    }
}

func Main() { }
""";

        var verifier = CreateVerifier(code);
        var result = verifier.GetResult();

        Assert.Empty(result.UnexpectedDiagnostics);
        Assert.Empty(result.MissingDiagnostics);
        Assert.DoesNotContain(
            result.Compilation.GetDiagnostics(),
            diagnostic => diagnostic.Severity == Raven.CodeAnalysis.DiagnosticSeverity.Error);

        var tree = result.Compilation.SyntaxTrees.Single();
        var model = result.Compilation.GetSemanticModel(tree);
        var isPattern = tree.GetRoot().DescendantNodes().OfType<IsPatternExpressionSyntax>().Single();
        var bound = Assert.IsType<BoundIsPatternExpression>(model.GetBoundNode(isPattern));
        var comparison = Assert.IsType<BoundComparisonPattern>(bound.Pattern);

        Assert.Equal(BoundComparisonPatternOperator.Equals, comparison.Operator);
        Assert.IsType<BoundParameterAccess>(comparison.Value);
    }

    [Fact]
    public void IfStatement_WithBareCompileTimeConstantPattern_Binds()
    {
        const string code = """
const MY_CONST: int = 42

func Test(x: int) -> bool {
    if x is MY_CONST {
        return true
    }

    return false
}

func Main() { }
""";

        var verifier = CreateVerifier(code);
        var result = verifier.GetResult();

        Assert.Empty(result.UnexpectedDiagnostics);
        Assert.Empty(result.MissingDiagnostics);
        Assert.DoesNotContain(
            result.Compilation.GetDiagnostics(),
            diagnostic => diagnostic.Severity == Raven.CodeAnalysis.DiagnosticSeverity.Error);
    }

    [Fact]
    public void IsNotPatternLocal_AfterEarlyReturn_BindsSubsequentReferences()
    {
        var code = """
class GuardedText {
    func Read(value: object) -> string {
        if value is not string text {
            return "not text"
        }

        let suffix = text + "!"
        return suffix
    }
}
""";

        var verifier = CreateVerifier(code);
        var result = verifier.GetResult();

        Assert.Empty(result.UnexpectedDiagnostics);
        Assert.Empty(result.MissingDiagnostics);

        var tree = result.Compilation.SyntaxTrees.Single();
        var model = result.Compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var designation = root.DescendantNodes()
            .OfType<SingleVariableDesignationSyntax>()
            .Single(d => d.Identifier.ValueText == "text");
        var usage = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "text");
        var isPattern = root.DescendantNodes()
            .OfType<IsPatternExpressionSyntax>()
            .Single();

        var bound = Assert.IsType<BoundIsPatternExpression>(model.GetBoundNode(isPattern));
        var notPattern = Assert.IsType<BoundNotPattern>(bound.Pattern);
        var declarationPattern = Assert.IsType<BoundDeclarationPattern>(notPattern.Pattern);
        var designator = Assert.IsType<BoundSingleVariableDesignator>(declarationPattern.Designator);

        var declared = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(designation));
        var referenced = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(usage).Symbol);

        Assert.True(SymbolEqualityComparer.Default.Equals(declared, designator.Local));
        Assert.True(SymbolEqualityComparer.Default.Equals(declared, referenced));
        Assert.Equal(SpecialType.System_String, declared.Type.SpecialType);
        Assert.False(declared.IsMutable);
    }

    [Fact]
    public void IsPatternLocal_InIfBody_BindsDeclaredLocal()
    {
        var code = """
class C {
    func Test(value: object) {
        if value is int amount {
            amount
        }
    }
}
""";

        var verifier = CreateVerifier(code);
        var result = verifier.GetResult();

        Assert.Empty(result.UnexpectedDiagnostics);
        Assert.Empty(result.MissingDiagnostics);

        var tree = result.Compilation.SyntaxTrees.Single();
        var model = result.Compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var designation = root.DescendantNodes()
            .OfType<SingleVariableDesignationSyntax>()
            .Single(d => d.Identifier.ValueText == "amount");
        var usage = root.DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "amount");
        var isPattern = root.DescendantNodes()
            .OfType<IsPatternExpressionSyntax>()
            .Single();

        var bound = Assert.IsType<BoundIsPatternExpression>(model.GetBoundNode(isPattern));
        var declarationPattern = Assert.IsType<BoundDeclarationPattern>(bound.Pattern);
        var designator = Assert.IsType<BoundSingleVariableDesignator>(declarationPattern.Designator);
        var declared = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(designation));
        var referenced = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(usage).Symbol);

        Assert.True(SymbolEqualityComparer.Default.Equals(declared, designator.Local));
        Assert.True(SymbolEqualityComparer.Default.Equals(declared, referenced));
        Assert.Equal(SpecialType.System_Int32, declared.Type.SpecialType);
        Assert.False(declared.IsMutable);
    }

    private static void AssertBoxFlagProperty(BoundPropertyPattern pattern)
    {
        Assert.Equal("Box", pattern.ReceiverType.Name);
        var subpattern = Assert.Single(pattern.Properties);
        Assert.Equal("Flag", subpattern.Member.Name);
        Assert.IsAssignableFrom<PropertySymbol>(subpattern.Member);
        Assert.IsType<BoundConstantPattern>(subpattern.Pattern);
    }
}
