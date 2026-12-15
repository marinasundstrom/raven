using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class SymbolDisplayTests : CompilationTestBase
{
    [Fact]
    public void AdHocUnionDisplay_ImportedNominalArgumentsStayCompact()
    {
        var compilation = CreateCompilation(references: TestMetadataReferences.DefaultWithRavenCore);
        var option = compilation.GetTypeByMetadataName("System.Optional`1")!;
        var left = option.Construct(compilation.GetSpecialType(SpecialType.System_Int32));
        var right = option.Construct(compilation.GetSpecialType(SpecialType.System_String));
        var union = compilation.GetTypeByMetadataName("System.Union`2")!.Construct(left, right);
        var format = SymbolDisplayFormat.RavenTooltipFormat.WithMiscellaneousOptions(
            SymbolDisplayFormat.RavenTooltipFormat.MiscellaneousOptions |
            SymbolDisplayMiscellaneousOptions.IncludeUnionMemberTypes);

        union.ToDisplayString(format).ShouldBe("Optional<int> | Optional<string>");
        left.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("Optional<int>");
    }

    [Fact]
    public void AdHocUnionDisplay_StaysStructuralWhileNominalAlternativesStayNamed()
    {
        const string source = """
union StreamError { case Closed; case InvalidPath }
union JsonError { case Syntax; case InvalidData }
class Box<T> { }
class C {
    func Test(value: Box<StreamError | JsonError>) -> unit { }
}
""";
        var (compilation, tree) = CreateCompilation(source, references: TestMetadataReferences.DefaultWithRavenCore);
        _ = compilation.GetDiagnostics();
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<UnionTypeSyntax>().Single();
        var type = model.GetTypeInfo(syntax).Type!;
        var nominal = model.GetTypeInfo(syntax.Types[0]).Type!;
        var expanded = SymbolDisplayFormat.RavenSignatureFormat.WithMiscellaneousOptions(
            SymbolDisplayFormat.RavenSignatureFormat.MiscellaneousOptions |
            SymbolDisplayMiscellaneousOptions.IncludeUnionMemberTypes);

        type.ToDisplayString().ShouldBe("StreamError | JsonError");
        type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("StreamError | JsonError");
        type.ToDisplayString(expanded).ShouldBe("StreamError | JsonError");
        nominal.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("StreamError");
        nominal.ToDisplayString(expanded).ShouldBe("union struct StreamError(Closed | InvalidPath)");
        var box = model.GetTypeInfo(syntax.Ancestors().OfType<GenericNameSyntax>().First()).Type!;
        box.ToDisplayString(expanded).ShouldBe("class Box<StreamError | JsonError>");
    }

    [Fact]
    public void TupleDisplay_CanExplicitlyRequestNominalNames()
    {
        var compilation = CreateCompilation();
        var tuple = compilation.CreateTupleTypeSymbol([
            ("count", compilation.GetSpecialType(SpecialType.System_Int32)),
            ("text", compilation.GetSpecialType(SpecialType.System_String))]);
        var format = SymbolDisplayFormat.RavenSignatureFormat
            .WithTypeQualificationStyle(SymbolDisplayTypeQualificationStyle.NameOnly)
            .WithKindOptions(SymbolDisplayKindOptions.None)
            .WithMiscellaneousOptions(SymbolDisplayMiscellaneousOptions.UseSpecialTypes |
                SymbolDisplayMiscellaneousOptions.IncludeTupleElementNames);
        var expanded = format.WithMiscellaneousOptions(format.MiscellaneousOptions |
            SymbolDisplayMiscellaneousOptions.ExpandedValueTuple);

        Assert.Equal("(count: int, text: string)", tuple.ToDisplayString(format));
        Assert.Equal("ValueTuple<int, string>", tuple.ToDisplayString(expanded));
        var comparable = compilation.GetTypeByMetadataName("System.IComparable`1")!.Construct(tuple);
        Assert.Equal("IComparable<ValueTuple<int, string>>", comparable.ToDisplayString(expanded));
        Assert.Equal("IComparable<(count: int, text: string)>", comparable.ToDisplayString(format));
    }

    [Fact]
    public void ConstField_ToDisplayString_ExcludesStaticModifier()
    {
        const string source = """
class C {
    public const MaxValue: char = 'z'
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(declarator));

        var display = field.ToDisplayString(SymbolDisplayFormat.RavenCodeGenerationFormat);

        Assert.Equal("const MaxValue: char = 'z'", display);
        Assert.True(field.IsStatic);
        Assert.True(field.IsConst);
    }

    [Fact]
    public void ExternConstField_ToDisplayString_IncludesExternModifier()
    {
        const string source = "extern const LedPin: int = 25";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(declarator));

        field.ToDisplayString(SymbolDisplayFormat.RavenSignatureFormat)
            .ShouldBe("extern const LedPin: int = 25");
    }

    [Fact]
    public void EnumField_ToDisplayString_ShowsUnderlyingConstantValue()
    {
        const string source = """
enum PinEventTypes {
    Falling
    Rising
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var enumDeclaration = tree.GetRoot()
            .DescendantNodes()
            .OfType<EnumDeclarationSyntax>()
            .Single();
        var enumType = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(enumDeclaration));
        var field = Assert.Single(enumType.GetMembers("Rising").OfType<FieldSymbol>());

        field.ToDisplayString(SymbolDisplayFormat.RavenSignatureFormat)
            .ShouldBe("const Rising: PinEventTypes = 1");
    }

    [Fact]
    public void Property_ToDisplayString_IncludesAccessorAccessibility()
    {
        const string source = """
class C {
    val Value: int { get; private set; }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var property = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<PropertySymbol>(model.GetDeclaredSymbol(property));

        var format = SymbolDisplayFormat.RavenCodeGenerationFormat
            .WithPropertyStyle(SymbolDisplayPropertyStyle.ShowReadWriteDescriptor);
        var display = symbol.ToDisplayString(format);

        Assert.Equal("Value: int { get; private set; }", display);
    }

    [Fact]
    public void Method_ToDisplayString_FormatsProtectedAccessibility()
    {
        const string source = """
class Base {
    protected func Run() -> unit { }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var method = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(method));

        var display = symbol.ToDisplayString(SymbolDisplayFormat.RavenCodeGenerationFormat);

        Assert.Equal("protected Run() -> ()", display);
    }

    [Fact]
    public void Method_ToDisplayString_FormatsAllAccessibilityModifiers()
    {
        const string source = """
class Base {
    private func PrivateRun() -> unit { }
    internal func InternalRun() -> unit { }
    protected func ProtectedRun() -> unit { }
    protected internal func ProtectedInternalRun() -> unit { }
    private protected func PrivateProtectedRun() -> unit { }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var methods = tree.GetRoot()
            .DescendantNodes()
            .OfType<MethodDeclarationSyntax>()
            .ToDictionary(
                static declaration => declaration.Identifier.ValueText,
                declaration => Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration)));

        methods["PrivateRun"].ToDisplayString(SymbolDisplayFormat.RavenCodeGenerationFormat)
            .ShouldBe("private PrivateRun() -> ()");
        methods["InternalRun"].ToDisplayString(SymbolDisplayFormat.RavenCodeGenerationFormat)
            .ShouldBe("internal InternalRun() -> ()");
        methods["ProtectedRun"].ToDisplayString(SymbolDisplayFormat.RavenCodeGenerationFormat)
            .ShouldBe("protected ProtectedRun() -> ()");
        methods["ProtectedInternalRun"].ToDisplayString(SymbolDisplayFormat.RavenCodeGenerationFormat)
            .ShouldBe("protected internal ProtectedInternalRun() -> ()");
        methods["PrivateProtectedRun"].ToDisplayString(SymbolDisplayFormat.RavenCodeGenerationFormat)
            .ShouldBe("private protected PrivateProtectedRun() -> ()");
    }

    [Fact]
    public void Method_ToDisplayString_IncludesOutParameterModifiers()
    {
        const string source = """
class MacroArgument {
    func TryParseValue<T>(out value: int) -> bool { false }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var method = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(method));

        symbol.ToDisplayString(SymbolDisplayFormat.RavenSignatureFormat)
            .ShouldBe("func TryParseValue<T>(out value: int) -> bool");
        symbol.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat)
            .ShouldBe("TryParseValue<T>(out value: int) -> bool");
    }

    [Fact]
    public void Method_ToDisplayString_IncludesParameterDefaultValues()
    {
        const string source = """
class WebApplication {
    func Run(port: int = 5000) -> unit { }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var method = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(method));

        symbol.ToDisplayString(SymbolDisplayFormat.RavenSignatureFormat)
            .ShouldBe("func Run(port: int = 5000) -> ()");
        symbol.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat)
            .ShouldBe("Run(port: int = 5000) -> ()");
    }

    [Theory]
    [InlineData("implicit(value: Number) -> string", "\"\"")]
    [InlineData("explicit(value: Number) -> string", "\"\"")]
    [InlineData("checked explicit(value: Number) -> string", "\"\"")]
    [InlineData("+(left: Number, right: Number) -> Number", "left")]
    [InlineData("checked +(left: Number, right: Number) -> Number", "left")]
    public void Operators_ToDisplayString_DoNotRepeatFunctionKeyword(string signature, string body)
    {
        var source = $$"""
class Number {
    static func {{signature}} { {{body}} }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<BaseMethodDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));

        symbol.ToDisplayString(SymbolDisplayFormat.RavenSignatureFormat)
            .ShouldBe($"static func {signature}");
    }

    [Fact]
    public void Method_ToDisplayString_PreservesDefaultLiteralParameterValue()
    {
        const string source = """
func Do(no: int = default) -> unit { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var method = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(method));
        var parameter = symbol.Parameters.Single();

        parameter.HasExplicitDefaultValue.ShouldBeTrue();
        parameter.ExplicitDefaultValue.ShouldBe(0);
        symbol.ToDisplayString(SymbolDisplayFormat.RavenSignatureFormat)
            .ShouldBe("static func Do(no: int = default) -> ()");
    }

    [Fact]
    public void Method_ToDisplayString_FormatsTargetTypedEnumParameterDefaultValue()
    {
        const string source = """
enum ServiceLifetime {
    Singleton,
    Scoped,
    Transient
}

func Configure(contextLifetime: ServiceLifetime = .Scoped) -> unit { }
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var method = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(method));
        var parameter = symbol.Parameters.Single();

        parameter.HasExplicitDefaultValue.ShouldBeTrue();
        parameter.ExplicitDefaultValue.ShouldBe(1);
        symbol.ToDisplayString(SymbolDisplayFormat.RavenSignatureFormat)
            .ShouldBe("static func Configure(contextLifetime: ServiceLifetime = .Scoped) -> ()");

        var qualifiedFormat = SymbolDisplayFormat.RavenSignatureFormat.WithMiscellaneousOptions(
            SymbolDisplayFormat.RavenSignatureFormat.MiscellaneousOptions &
            ~SymbolDisplayMiscellaneousOptions.UseTargetTypedMemberBinding);
        symbol.ToDisplayString(qualifiedFormat)
            .ShouldBe("static func Configure(contextLifetime: ServiceLifetime = ServiceLifetime.Scoped) -> ()");
    }

    [Fact]
    public void UnionType_ToDisplayString_IncludesUnionRepresentationKeyword()
    {
        const string source = """
record Cash(amount: decimal)
record Card(reference: string)

union Payment(Cash | Card)

union Response<T> {
    case Success(value: T)
    case Failure(message: string)
}

union struct ValueOption<T> {
    case Some(value: T)
    case None
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declarations = tree.GetRoot().DescendantNodes().OfType<UnionDeclarationSyntax>().ToArray();

        var payment = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declarations[0]));
        var response = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declarations[1]));
        var valueOption = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declarations[2]));

        var format = SymbolDisplayFormat.MinimallyQualifiedFormat.WithKindOptions(
            SymbolDisplayFormat.MinimallyQualifiedFormat.KindOptions |
            SymbolDisplayKindOptions.IncludeTypeKeyword);
        var declarationFormat = format.WithMiscellaneousOptions(
            format.MiscellaneousOptions | SymbolDisplayMiscellaneousOptions.IncludeUnionMemberTypes);

        payment.ToDisplayString(format).ShouldBe("union struct Payment");
        response.ToDisplayString(format).ShouldBe("union struct Response<T>");
        valueOption.ToDisplayString(format).ShouldBe("union struct ValueOption<T>");

        payment.ToDisplayString(declarationFormat).ShouldBe("union struct Payment(Cash | Card)");
        response.ToDisplayString(declarationFormat).ShouldBe("union struct Response<T>(Success<T> | Failure)");
        valueOption.ToDisplayString(declarationFormat).ShouldBe("union struct ValueOption<T>(Some<T> | None)");
    }

    [Fact]
    public void GetDeclaredSymbol_UnionCaseParameter_ReturnsConstructorParameter()
    {
        const string source = """
union Result {
    case Ok(value: string)
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var parameter = tree.GetRoot().DescendantNodes().OfType<ParameterSyntax>().Single();

        var symbol = Assert.IsAssignableFrom<ParameterSymbol>(model.GetDeclaredSymbol(parameter));

        Assert.Equal("value", symbol.Name);
        Assert.Equal(SpecialType.System_String, symbol.Type.SpecialType);
        var constructor = Assert.IsAssignableFrom<MethodSymbol>(symbol.ContainingSymbol);
        var caseSymbol = Assert.IsAssignableFrom<UnionCaseTypeSymbol>(constructor.ContainingType);
        Assert.Equal("Ok", caseSymbol.Name);
    }

    [Fact]
    public void UnionCaseSymbol_ToDisplayString_UsesCaseMemberKeyword()
    {
        const string source = """
union Result<T> {
    case Ok(value: T)
    case Error(message: string)
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var okClause = tree.GetRoot().DescendantNodes().OfType<CaseDeclarationSyntax>().First();
        var okSymbol = Assert.IsAssignableFrom<UnionCaseTypeSymbol>(model.GetDeclaredSymbol(okClause));

        var format = SymbolDisplayFormat.MinimallyQualifiedFormat.WithKindOptions(
            SymbolDisplayFormat.MinimallyQualifiedFormat.KindOptions |
            SymbolDisplayKindOptions.IncludeMemberKeyword);

        okSymbol.ToDisplayString(format).ShouldBe("case Ok(value: T)");
    }

    [Fact]
    public void UnionCaseSymbol_InsideGenericSignature_DoesNotUseCaseMemberKeyword()
    {
        const string source = """
record Box<T>(value: T)

union Result<T> {
    case Ok(value: T)
    case Error(message: string)
}

class C<T> {
    func Wrap(value: Box<Result<T>.Ok<T>>) -> unit { }
}
""";

        var (compilation, tree) = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var method = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(method));

        var format = SymbolDisplayFormat.RavenSignatureFormat.WithKindOptions(
            SymbolDisplayFormat.RavenSignatureFormat.KindOptions |
            SymbolDisplayKindOptions.IncludeMemberKeyword);

        var display = symbol.ToDisplayString(format);

        display.ShouldNotContain("case ");
        display.ShouldBe("func Wrap(value: Box<Ok<T>>) -> ()");
    }

    [Fact]
    public void GenericParenthesizedUnion_ToDisplayString_IncludesTypeArgumentsAndMemberTypes()
    {
        const string source = """
union Either<T1, T2>(T1 | T2)

func Test() {
    let value: Either<int, string> = 42
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<UnionDeclarationSyntax>().Single();
        var local = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();

        var either = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        var value = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(local));

        var format = SymbolDisplayFormat.MinimallyQualifiedFormat.WithKindOptions(
            SymbolDisplayFormat.MinimallyQualifiedFormat.KindOptions |
            SymbolDisplayKindOptions.IncludeTypeKeyword);
        var declarationFormat = format.WithMiscellaneousOptions(
            format.MiscellaneousOptions | SymbolDisplayMiscellaneousOptions.IncludeUnionMemberTypes);

        either.ToDisplayString(format).ShouldBe("union struct Either<T1, T2>");
        value.Type.ToDisplayString(format).ShouldBe("union struct Either<int, string>");

        either.ToDisplayString(declarationFormat).ShouldBe("union struct Either<T1, T2>(T1 | T2)");
        value.Type.ToDisplayString(declarationFormat).ShouldBe("union struct Either<int, string>(int | string)");
    }

    [Fact]
    public void SealedHierarchyTypes_ToDisplayString_UsesSealedModifierForClassAndInterface()
    {
        const string source = """
sealed class Expr {}
sealed interface HttpResponse {}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();

        var classSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(
            model.GetDeclaredSymbol(root.DescendantNodes().OfType<ClassDeclarationSyntax>().Single()));
        var interfaceSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(
            model.GetDeclaredSymbol(root.DescendantNodes().OfType<InterfaceDeclarationSyntax>().Single()));

        var format = SymbolDisplayFormat.MinimallyQualifiedFormat.WithKindOptions(
            SymbolDisplayFormat.MinimallyQualifiedFormat.KindOptions |
            SymbolDisplayKindOptions.IncludeTypeKeyword);

        classSymbol.ToDisplayString(format).ShouldBe("sealed class Expr");
        interfaceSymbol.ToDisplayString(format).ShouldBe("sealed interface HttpResponse");
    }
}
