using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class RecordClassSemanticTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("record Item(ref other: Item)")]
    [InlineData("record struct Item(Value: int) { init(other: Item?) : self(0) { } }")]
    public void DistinctRecordConstructorKeepsByValueCopy(string source)
    {
        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().Members.OfType<RecordDeclarationSyntax>().Single();
        var item = Assert.IsType<SourceNamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var copy = Assert.Single(item.InstanceConstructors, m => m.Parameters.Length == 1 &&
            m.Parameters[0].RefKind == RefKind.None && !m.Parameters[0].Type.IsNullable &&
            SymbolEqualityComparer.Default.Equals(m.Parameters[0].Type, item));
        Assert.True(compilation.TryGetSynthesizedMethodBody(copy, BoundTreeView.Original, out _));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("func Equals<T>(other: Entity?) -> bool => false")]
    [InlineData("func Equals(ref other: Entity) -> bool => false")]
    public void RecordSynthesis_OverridesOnlyByValueNonGenericEquality(string overload)
    {
        var (compilation, tree) = CreateCompilation($$"""
            open record Entity(Id: int) {
                {{overload}}
            }
            record Item(Id: int) : Entity(Id)
            """);
        var model = compilation.GetSemanticModel(tree);
        var declarations = tree.GetRoot().Members.OfType<RecordDeclarationSyntax>().ToArray();
        var item = Assert.IsType<SourceNamedTypeSymbol>(model.GetDeclaredSymbol(declarations[1]));
        var entity = Assert.IsType<SourceNamedTypeSymbol>(model.GetDeclaredSymbol(declarations[0]));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var bridge = Assert.Single(item.GetMembers("Equals").OfType<SourceMethodSymbol>().Where(m =>
            m.IsOverride && m.Parameters.Length == 1 &&
            SymbolEqualityComparer.Default.Equals(m.Parameters[0].Type.GetNonNullableType(), entity)));
        var target = Assert.IsAssignableFrom<MethodSymbol>(bridge.OverriddenMethod);
        Assert.False(target.IsGenericMethod);
        var parameter = Assert.Single(target.Parameters);
        Assert.Equal(RefKind.None, parameter.RefKind);
        Assert.Same(entity, parameter.Type.GetNonNullableType());
    }

    [Fact, Trait("Target", "Shared")]
    public void RecordSynthesis_ByRefConstructorDoesNotReplaceCopyConstructor()
    {
        var (compilation, tree) = CreateCompilation("""
            record Item(Value: int) {
                init(ref other: Item) : self(0) { }
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().Members.OfType<RecordDeclarationSyntax>().Single();
        var item = Assert.IsType<SourceNamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var copies = item.InstanceConstructors.Where(m => m.Parameters.Length == 1 &&
            SymbolEqualityComparer.Default.Equals(m.Parameters[0].Type.GetNonNullableType(), item)).ToArray();
        Assert.Single(copies, m => m.Parameters[0].RefKind == RefKind.Ref);
        var copy = Assert.Single(copies, m => m.Parameters[0].RefKind == RefKind.None);
        Assert.True(compilation.TryGetSynthesizedMethodBody(copy, BoundTreeView.Original, out _));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void DerivedRecordReusesInheritedPropertyInPositionalOrder(bool diagnosticsFirst)
    {
        var (compilation, tree) = CreateCompilation("""
            open record Entity(Id: int)
            record Item(Id: int, Name: string) : Entity(Id)
            """);
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var declarations = tree.GetRoot().Members.OfType<RecordDeclarationSyntax>().ToArray();
        var item = Assert.IsType<SourceNamedTypeSymbol>(model.GetDeclaredSymbol(declarations[1]));
        var entity = Assert.IsType<SourceNamedTypeSymbol>(model.GetDeclaredSymbol(declarations[0]));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var id = Assert.Single(entity.GetMembers("Id").OfType<PropertySymbol>());
        var name = Assert.Single(item.GetMembers("Name").OfType<PropertySymbol>());
        Assert.Empty(item.GetMembers("Id").OfType<PropertySymbol>());
        Assert.Collection(item.RecordProperties, p => Assert.Same(id, p), p => Assert.Same(name, p));
        Assert.Collection(item.DeconstructProperties, p => Assert.Same(id, p), p => Assert.Same(name, p));
        var method = Assert.Single(item.GetMembers("Deconstruct").OfType<MethodSymbol>());
        Assert.Equal(new[] { "Id", "Name" }, method.Parameters.Select(p => p.Name));
    }

    [Theory]
    [InlineData("class")]
    [InlineData("struct")]
    public void DotNetRecordsRetainGenericEquatableContract(string kind)
    {
        var source = $"record {kind} Key<T>(Value: T);";
        var (compilation, tree) = CreateCompilation(source);
        compilation.GetSemanticModel(tree);
        var key = Assert.IsAssignableFrom<NamedTypeSymbol>(compilation.SourceGlobalNamespace.LookupType("Key"));
        var equatable = compilation.GetTypeByMetadataName("System.IEquatable`1")!;
        Assert.Contains(key.Interfaces, i => SymbolEqualityComparer.Default.Equals(i, equatable.Construct(key)));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData("Key", "Key")]
    [InlineData("Key?", "Key?")]
    [InlineData("Key", "Key?")]
    [InlineData("Key?", "Key")]
    public void RecordClass_PreservesExplicitComparisonOperators(string leftType, string rightType)
    {
        var source = $$"""
            record class Key(Number: int) {
                static func ==(left: {{leftType}}, right: {{rightType}}) -> bool => true
                static func !=(left: {{leftType}}, right: {{rightType}}) -> bool => false
            }
            """;
        var (compilation, tree) = CreateCompilation(source);
        compilation.GetSemanticModel(tree);
        var key = Assert.IsAssignableFrom<NamedTypeSymbol>(compilation.SourceGlobalNamespace.LookupType("Key"));
        foreach (var name in new[] { "op_Equality", "op_Inequality" })
        {
            var method = Assert.Single(key.GetMembers(name).OfType<MethodSymbol>());
            Assert.False(method.DeclaringSyntaxReferences.IsDefaultOrEmpty);
            Assert.Equal(leftType.EndsWith("?"), method.Parameters[0].Type.IsNullable);
            Assert.Equal(rightType.EndsWith("?"), method.Parameters[1].Type.IsNullable);
        }
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData("Key")]
    [InlineData("Key?")]
    public void RecordClass_PreservesExplicitTypedEquals(string parameterType)
    {
        var source = $$"""
            record class Key(Number: int) {
                func Equals(other: {{parameterType}}) -> bool => true
            }
            """;
        var (compilation, tree) = CreateCompilation(source);
        compilation.GetSemanticModel(tree);
        var key = Assert.IsAssignableFrom<NamedTypeSymbol>(compilation.SourceGlobalNamespace.LookupType("Key"));
        var equals = Assert.Single(key.GetMembers("Equals").OfType<MethodSymbol>()
            .Where(m => m.Parameters.Length == 1 && m.Parameters[0].Type.GetNonNullableType().Name == "Key"));
        Assert.False(equals.DeclaringSyntaxReferences.IsDefaultOrEmpty);
        Assert.Equal(parameterType.EndsWith("?"), equals.Parameters[0].Type.IsNullable);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData("record Node(Next: Node)")]
    [InlineData("record Node(Next: Node?)")]
    [InlineData("record Node<T>(Next: Node<T>)")]
    [InlineData("record Node<T>(Next: Node<T>?)")]
    public void SelfTypedPrimaryConstructor_ReportsCopySignatureCollision(string source)
    {
        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics()
            .Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0111", diagnostic.Id);
        Assert.Contains(".ctor", diagnostic.GetMessage());
        using var output = new System.IO.MemoryStream();
        Assert.False(compilation.Emit(output).Success);
    }

    [Fact]
    public void RecursiveRecordWithDistinctConstructorSignature_RemainsValid()
    {
        var (compilation, _) = CreateCompilation("record Node(Name: string, Next: Node?)");
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void RecordClassPrimaryConstructorCreatesPropertiesAndValueMembers()
    {
        var source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.GetSemanticModel(tree);

        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.SourceGlobalNamespace.LookupType("Person"));

        var nameProperty = Assert.IsAssignableFrom<PropertySymbol>(
            Assert.Single(person.GetMembers("Name")));
        var ageProperty = Assert.IsAssignableFrom<PropertySymbol>(
            Assert.Single(person.GetMembers("Age")));

        Assert.Equal(SpecialType.System_String, nameProperty.Type.SpecialType);
        Assert.Equal(SpecialType.System_Int32, ageProperty.Type.SpecialType);
        Assert.NotNull(nameProperty.GetMethod);
        Assert.NotNull(ageProperty.GetMethod);
        Assert.NotNull(nameProperty.SetMethod);
        Assert.NotNull(ageProperty.SetMethod);
        Assert.Equal(MethodKind.InitOnly, nameProperty.SetMethod!.MethodKind);
        Assert.Equal(MethodKind.InitOnly, ageProperty.SetMethod!.MethodKind);
        Assert.False(nameProperty.IsMutable);
        Assert.False(ageProperty.IsMutable);
        Assert.Equal("val Name: string { init; }", nameProperty.ToDisplayString());
        Assert.Equal("val Age: int { init; }", ageProperty.ToDisplayString());

        Assert.Contains(
            person.GetMembers("Equals").OfType<MethodSymbol>(),
            method => method.Parameters.Length == 1 &&
                      SymbolEqualityComparer.Default.Equals(method.Parameters[0].Type.GetNonNullableType(), person));
        Assert.Contains(
            person.GetMembers("Equals").OfType<MethodSymbol>(),
            method => method.Parameters.Length == 1 &&
                      method.Parameters[0].Type.GetNonNullableType().SpecialType == SpecialType.System_Object);
        Assert.Contains(
            person.GetMembers("GetHashCode").OfType<MethodSymbol>(),
            method => method.Parameters.Length == 0 &&
                      method.ReturnType.SpecialType == SpecialType.System_Int32);
        Assert.Contains(
            person.GetMembers("op_Equality").OfType<MethodSymbol>(),
            method => method.MethodKind == MethodKind.UserDefinedOperator);
        Assert.Contains(
            person.GetMembers("op_Inequality").OfType<MethodSymbol>(),
            method => method.MethodKind == MethodKind.UserDefinedOperator);

        var deconstruct = Assert.Single(
            person.GetMembers("Deconstruct").OfType<MethodSymbol>()
                .Where(method => method.Parameters.Length == 2));
        Assert.Equal(SpecialType.System_Unit, deconstruct.ReturnType.SpecialType);
        Assert.All(deconstruct.Parameters, parameter => Assert.Equal(RefKind.Out, parameter.RefKind));

        Assert.Empty(compilation.GetDiagnostics());
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("record Item(Value: int)")]
    [InlineData("record struct Item(Value: int)")]
    [InlineData("class Item(val Value: int)")]
    [InlineData("struct Item(val Value: int)")]
    public void MatchingDeconstructUsesDeclaredMethod(string declaration)
    {
        var (compilation, tree) = CreateCompilation($$"""
            {{declaration}} {
                func Deconstruct(out result: int) {
                    result = Value + 1
                }
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().Members.OfType<TypeDeclarationSyntax>().Single();
        var owner = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(syntax));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var method = Assert.Single(owner.GetMembers("Deconstruct").OfType<MethodSymbol>());
        Assert.Equal("result", Assert.Single(method.Parameters).Name);
        Assert.IsType<MethodDeclarationSyntax>(Assert.Single(method.DeclaringSyntaxReferences).GetSyntax());
    }

    [Fact, Trait("Target", "Shared")]
    public void DifferentOutputTypeKeepsGeneratedDeconstruct()
    {
        var (compilation, tree) = CreateCompilation("""
            record Item(Value: int) {
                func Deconstruct(out text: string) {
                    text = "item"
                }
            }
            """);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().Members.OfType<RecordDeclarationSyntax>().Single();
        var owner = Assert.IsAssignableFrom<NamedTypeSymbol>(compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax));
        var methods = owner.GetMembers("Deconstruct").OfType<MethodSymbol>().ToArray();
        Assert.Equal(2, methods.Length);
        Assert.Contains(methods, m => Assert.Single(m.Parameters).Type.SpecialType == SpecialType.System_Int32);
        Assert.Contains(methods, m => Assert.Single(m.Parameters).Type.SpecialType == SpecialType.System_String);
    }

    [Theory]
    [InlineData("record Empty")]
    [InlineData("record Empty()")]
    [InlineData("sealed record Empty permits Child; record Child : Empty")]
    public void EmptyRecord_DoesNotSynthesizeDeconstruct(string source)
    {
        var (compilation, tree) = CreateCompilation(source);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        foreach (var declaration in tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>())
        {
            var record = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
            Assert.Empty(record.GetMembers("Deconstruct").OfType<MethodSymbol>());
        }
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void SingleSynthesizedBodyRejectsBothViewsEvenAfterCaching(bool warm)
    {
        var (compilation, tree) = CreateCompilation("record class Person(Name: string);");
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        var method = person.GetMembers("Deconstruct").OfType<MethodSymbol>().Single();
        if (warm)
            Assert.True(compilation.TryGetSynthesizedMethodBody(method, BoundTreeView.Original, out _));

        Assert.Throws<System.ArgumentOutOfRangeException>("view",
            () => compilation.TryGetSynthesizedMethodBody(method, BoundTreeView.Both, out _));
    }

    [Fact]
    public void RecordDeconstruct_HasSynthesizedBody()
    {
        const string source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var recordDeclaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(recordDeclaration));
        var deconstruct = person.GetMembers("Deconstruct").OfType<MethodSymbol>()
            .Single(method => method.Parameters.Length == 2);

        Assert.True(compilation.TryGetSynthesizedMethodBody(deconstruct, BoundTreeView.Original, out var body));
        Assert.NotNull(body);

        Assert.Collection(
            body!.Statements,
            statement =>
            {
                var assignment = Assert.IsType<BoundAssignmentStatement>(statement);
                var byRefAssignment = Assert.IsType<BoundByRefAssignmentExpression>(assignment.Expression);
                var parameterAccess = Assert.IsType<BoundParameterAccess>(byRefAssignment.Reference);
                Assert.Equal("Name", parameterAccess.Parameter.Name);
            },
            statement =>
            {
                var assignment = Assert.IsType<BoundAssignmentStatement>(statement);
                var byRefAssignment = Assert.IsType<BoundByRefAssignmentExpression>(assignment.Expression);
                var parameterAccess = Assert.IsType<BoundParameterAccess>(byRefAssignment.Reference);
                Assert.Equal("Age", parameterAccess.Parameter.Name);
            },
            statement => Assert.IsType<BoundReturnStatement>(statement));
    }

    [Fact]
    public void RecordToString_HasSynthesizedBody()
    {
        const string source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var recordDeclaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(recordDeclaration));
        var toString = person.GetMembers(nameof(object.ToString)).OfType<MethodSymbol>()
            .Single(method => method.Parameters.Length == 0);

        Assert.True(compilation.TryGetSynthesizedMethodBody(toString, BoundTreeView.Original, out var body));
        Assert.NotNull(body);

    }

    [Fact]
    public void GenericRecordToString_HasSynthesizedBody()
    {
        const string source = """
            record class Box<T>(Value: T);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var recordDeclaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var box = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(recordDeclaration));
        var toString = box.GetMembers(nameof(object.ToString)).OfType<MethodSymbol>()
            .Single(method => method.Parameters.Length == 0);

        Assert.True(compilation.TryGetSynthesizedMethodBody(toString, BoundTreeView.Original, out var body));
        Assert.NotNull(body);
        Assert.Contains(body!.Statements, static statement => statement is BoundLocalDeclarationStatement);
    }

    [Fact]
    public void RecordCopyConstructor_HasSynthesizedBody()
    {
        const string source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var recordDeclaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(recordDeclaration));
        var copyConstructor = person.GetMembers(".ctor").OfType<MethodSymbol>()
            .Single(method => method.Parameters.Length == 1 &&
                              SymbolEqualityComparer.Default.Equals(method.Parameters[0].Type, person));

        Assert.True(compilation.TryGetSynthesizedMethodBody(copyConstructor, BoundTreeView.Original, out var body));
        Assert.NotNull(body);

        Assert.Collection(
            body!.Statements,
            statement =>
            {
                var assignment = Assert.IsType<BoundAssignmentStatement>(statement);
                var fieldAssignment = Assert.IsType<BoundFieldAssignmentExpression>(assignment.Expression);
                Assert.Equal("<Name>k__BackingField", fieldAssignment.Field.Name);
            },
            statement =>
            {
                var assignment = Assert.IsType<BoundAssignmentStatement>(statement);
                var fieldAssignment = Assert.IsType<BoundFieldAssignmentExpression>(assignment.Expression);
                Assert.Equal("<Age>k__BackingField", fieldAssignment.Field.Name);
            },
            statement => Assert.IsType<BoundReturnStatement>(statement));
    }

    [Fact]
    public void DerivedRecordCopyConstructor_HasSynthesizedBody()
    {
        const string source = """
            abstract record class Person(Name: string);
            record class Employee(Name: string, Id: int) : Person(Name);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var recordDeclaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Last();
        var employee = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(recordDeclaration));
        var copyConstructor = employee.GetMembers(".ctor").OfType<MethodSymbol>()
            .Single(method => method.Parameters.Length == 1 &&
                              SymbolEqualityComparer.Default.Equals(method.Parameters[0].Type, employee));

        Assert.True(compilation.TryGetSynthesizedMethodBody(copyConstructor, BoundTreeView.Original, out var body));
        Assert.NotNull(body);

        Assert.Collection(
            body!.Statements,
            statement =>
            {
                var assignment = Assert.IsType<BoundAssignmentStatement>(statement);
                var fieldAssignment = Assert.IsType<BoundFieldAssignmentExpression>(assignment.Expression);
                Assert.Equal("<Id>k__BackingField", fieldAssignment.Field.Name);
            },
            statement => Assert.IsType<BoundReturnStatement>(statement));
    }

    [Fact]
    public void RecordGetHashCode_HasSynthesizedBody()
    {
        const string source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var recordDeclaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(recordDeclaration));
        var getHashCode = person.GetMembers(nameof(object.GetHashCode)).OfType<MethodSymbol>()
            .Single(method => method.Parameters.Length == 0);

        Assert.True(compilation.TryGetSynthesizedMethodBody(getHashCode, BoundTreeView.Original, out var body));
        Assert.NotNull(body);
        Assert.Contains(body!.Statements, static statement => statement is BoundLocalDeclarationStatement);
        Assert.IsType<BoundReturnStatement>(body.Statements.Last());
    }

    [Fact]
    public void RecordObjectEquals_HasSynthesizedBody()
    {
        const string source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var recordDeclaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(recordDeclaration));
        var objectEquals = person.GetMembers(nameof(object.Equals)).OfType<MethodSymbol>()
            .Single(method => method.Parameters.Length == 1 &&
                              method.Parameters[0].Type.GetNonNullableType().SpecialType == SpecialType.System_Object);

        Assert.True(compilation.TryGetSynthesizedMethodBody(objectEquals, BoundTreeView.Original, out var objectBody));
        Assert.NotNull(objectBody);
        Assert.Contains(objectBody!.Statements, static statement => statement is BoundLocalDeclarationStatement);
    }

    [Fact]
    public void RecordTypedEquals_HasSynthesizedBody()
    {
        const string source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var recordDeclaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(recordDeclaration));
        var typedEquals = person.GetMembers(nameof(object.Equals)).OfType<MethodSymbol>()
            .Single(method => method.Parameters.Length == 1 &&
                              SymbolEqualityComparer.Default.Equals(method.Parameters[0].Type.GetNonNullableType(), person));

        Assert.True(compilation.TryGetSynthesizedMethodBody(typedEquals, BoundTreeView.Original, out var typedBody));
        Assert.NotNull(typedBody);
        Assert.Contains(typedBody!.Statements, static statement => statement is BoundIfStatement);
    }

    [Fact]
    public void RecordEqualityOperator_HasSynthesizedBody()
    {
        const string source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var recordDeclaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(recordDeclaration));
        var equalityOperator = person.GetMembers("op_Equality").OfType<MethodSymbol>().Single();

        Assert.True(compilation.TryGetSynthesizedMethodBody(equalityOperator, BoundTreeView.Original, out var body));
        Assert.NotNull(body);
        Assert.Contains(body!.Statements, static statement => statement is BoundIfStatement);
        Assert.IsType<BoundReturnStatement>(body.Statements.Last());
    }

    [Fact]
    public void RecordInequalityOperator_HasSynthesizedBody()
    {
        const string source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var recordDeclaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(recordDeclaration));
        var inequalityOperator = person.GetMembers("op_Inequality").OfType<MethodSymbol>().Single();

        Assert.True(compilation.TryGetSynthesizedMethodBody(inequalityOperator, BoundTreeView.Original, out var body));
        Assert.NotNull(body);
        Assert.IsType<BoundReturnStatement>(body.Statements.Last());
    }

    [Fact]
    public void NominalDeconstructionPattern_BindsPrimaryConstructorProperties()
    {
        var source = """
            let value: object = Person("Ada", 42);

            let result = match value {
                Person(let name, let age) => name
                _ => ""
            };

            record class Person(Name: string, Age: int);
            """;

        var options = new CompilationOptions(OutputKind.ConsoleApplication);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var model = compilation.GetSemanticModel(tree);

        var recordPattern = tree.GetRoot().DescendantNodes().OfType<NominalDeconstructionPatternSyntax>().Single();
        var boundPattern = Assert.IsType<BoundDeconstructPattern>(model.GetBoundNode(recordPattern));

        Assert.Equal(2, boundPattern.Arguments.Length);
        Assert.Equal("Deconstruct", boundPattern.DeconstructMethod.Name);

        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void NominalDeconstructionPattern_AllowsNullableObjectInput()
    {
        var source = """
            func Test(value: object?) {
                if value is Person(let name, let age) {
                }
            }

            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);

        var recordPattern = tree.GetRoot().DescendantNodes().OfType<NominalDeconstructionPatternSyntax>().Single();
        var boundPattern = Assert.IsType<BoundDeconstructPattern>(model.GetBoundNode(recordPattern));

        Assert.Equal("Person", boundPattern.ReceiverType.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Id == CompilerDiagnostics.NominalDeconstructionPatternTypeMismatch.Id);
    }

    [Fact]
    public void PropertyPattern_AllowsNullableObjectInput()
    {
        var source = """
            func Test(candidate: object?) {
                if candidate is Shipment { IsPriority: true } {
                }
            }

            class Shipment {
                var IsPriority: bool

                init(isPriority: bool) {
                    IsPriority = isPriority
                }
            }
            """;

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);

        var propertyPattern = tree.GetRoot().DescendantNodes().OfType<PropertyPatternSyntax>().Single();
        var boundPattern = Assert.IsType<BoundPropertyPattern>(model.GetBoundNode(propertyPattern));

        Assert.Equal("Shipment", boundPattern.ReceiverType.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Id == CompilerDiagnostics.PropertyPatternTypeMismatch.Id);
    }

    [Fact]
    public void PositionalPattern_UsesDeconstructWhenAvailable()
    {
        var source = """
            let value: Pair = Pair(1, 2);

            let result = match value {
                (let left, let right) => left
                _ => 0
            };

            record class Pair(Left: int, Right: int);
            """;

        var options = new CompilationOptions(OutputKind.ConsoleApplication);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var model = compilation.GetSemanticModel(tree);

        var tuplePattern = tree.GetRoot().DescendantNodes().OfType<PositionalPatternSyntax>().Single();
        var boundPattern = Assert.IsType<BoundDeconstructPattern>(model.GetBoundNode(tuplePattern));

        Assert.Equal(2, boundPattern.Arguments.Length);
        Assert.Equal("Deconstruct", boundPattern.DeconstructMethod.Name);

        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void PositionalPattern_WithNamedElements_BindsDeconstructArgumentsByName()
    {
        var source = """
            let value: Person = Person("Ada", 42, ["tea"]);

            let result = match value {
                (Age: 42, Items: let items, Name: let name) => name + items[0]
                _ => ""
            };

            record class Person(Name: string, Age: int, Items: string[]);
            """;

        var options = new CompilationOptions(OutputKind.ConsoleApplication);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var model = compilation.GetSemanticModel(tree);

        var positionalPattern = tree.GetRoot().DescendantNodes().OfType<PositionalPatternSyntax>().Single();
        var boundPattern = Assert.IsType<BoundDeconstructPattern>(model.GetBoundNode(positionalPattern));

        Assert.Equal(3, boundPattern.Arguments.Length);
        Assert.IsType<BoundDeclarationPattern>(boundPattern.Arguments[0]);
        Assert.IsType<BoundConstantPattern>(boundPattern.Arguments[1]);
        Assert.IsType<BoundDeclarationPattern>(boundPattern.Arguments[2]);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void NominalDeconstructionPattern_WithNamedArguments_BindsDeconstructArgumentsByName()
    {
        var source = """
            let value: object = Person("Ada", 42, ["tea"]);

            let result = match value {
                Person(Items: let items, Name: let name, Age: 42) => name + items[0]
                _ => ""
            };

            record class Person(Name: string, Age: int, Items: string[]);
            """;

        var options = new CompilationOptions(OutputKind.ConsoleApplication);
        var (compilation, tree) = CreateCompilation(source, options: options);
        var model = compilation.GetSemanticModel(tree);

        var nominalPattern = tree.GetRoot().DescendantNodes().OfType<NominalDeconstructionPatternSyntax>().Single();
        var boundPattern = Assert.IsType<BoundDeconstructPattern>(model.GetBoundNode(nominalPattern));

        Assert.Equal(3, boundPattern.Arguments.Length);
        Assert.IsType<BoundDeclarationPattern>(boundPattern.Arguments[0]);
        Assert.IsType<BoundConstantPattern>(boundPattern.Arguments[1]);
        Assert.IsType<BoundDeclarationPattern>(boundPattern.Arguments[2]);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void RecordClass_WithPrimaryConstructorAndNoBody_Binds()
    {
        var source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.GetSemanticModel(tree);

        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.SourceGlobalNamespace.LookupType("Person"));

        Assert.Equal(["Age", "EqualityContract", "Name"],
            person.GetMembers().OfType<PropertySymbol>().Select(property => property.Name).OrderBy(name => name));
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void RecordClass_WithPrimaryConstructorAndBody_Binds()
    {
        var source = """
            record class Person(Name: string, Age: int) {}
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.GetSemanticModel(tree);

        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.SourceGlobalNamespace.LookupType("Person"));

        Assert.Equal(["Age", "EqualityContract", "Name"],
            person.GetMembers().OfType<PropertySymbol>().Select(property => property.Name).OrderBy(name => name));
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void RecordDeclaration_WithoutClassKeyword_BindsAsRecordClass()
    {
        var source = """
            record Person(Name: string, Age: int) {}
            """;

        var (compilation, tree) = CreateCompilation(source);
        compilation.GetSemanticModel(tree);

        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.SourceGlobalNamespace.LookupType("Person"));

        Assert.Equal(TypeKind.Class, person.TypeKind);
        Assert.Equal(["Age", "EqualityContract", "Name"],
            person.GetMembers().OfType<PropertySymbol>().Select(property => property.Name).OrderBy(name => name));
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void RecordClass_NamedArgsCamelCase_MatchPascalCaseParams_BindsWithoutErrors()
    {
        // Regression test: Raven convention is PascalCase params but camelCase named argument labels.
        // Named arg "x:" must resolve to parameter "X", "y:" to "Y".
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var (compilation, tree) = CreateCompilation("""
            func CreatePoint() -> Point {
                Point(x: 1, y: 2)
            }
            record class Point(X: int, Y: int)
            """, options: options);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void RecordClass_NonPublicPrimaryConstructorParameter_ParticipatesInValueSemantics()
    {
        var source = """
            record class Person(Name: string, private var Secret: int);
            """;

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var person = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        var deconstruct = person.GetMembers("Deconstruct").OfType<MethodSymbol>().Single();

        Assert.Equal(2, deconstruct.Parameters.Length);
        Assert.Equal(["Name", "Secret"], deconstruct.Parameters.Select(parameter => parameter.Name).ToArray());
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void RecordClass_PublicPromotedParameters_BindWithoutValueSemanticsWarning()
    {
        var source = """
            record class Person(Name: string, Age: int);
            """;

        var (compilation, _) = CreateCompilation(source);

        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void RecordClass_PascalCaseNamedArgs_AlsoWorkAsAlternative()
    {
        // PascalCase named args should also work (exact match on parameter names).
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var (compilation, tree) = CreateCompilation("""
            func CreatePoint() -> Point {
                Point(X: 1, Y: 2)
            }
            record class Point(X: int, Y: int)
            """, options: options);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void RecordClass_WithDuTypeInScope_CamelCaseNamedArgsDoNotShadowDuCases()
    {
        // Regression test: Primary constructor parameters with PascalCase names (e.g. Code: ErrorCode)
        // should NOT shadow DU case constructors (e.g. MissingArgument) when used as named args.
        var source = """
            import System.*

            func CreateError(code: ErrorCode) -> CustomError {
                CustomError(message: "test", code: code)
            }

            record class CustomError(
                Message: string,
                Code: ErrorCode
            )

            enum ErrorCode {
                MissingArgument
                InvalidName
            }
            """;

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var (compilation, _) = CreateCompilation(source, options: options);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void RecordClass_SynthesizedMembers_DoNotBindToUnionCasesWithSameName()
    {
        // Regression: when unqualified DU cases (Left/Right) are in scope, synthesized
        // record members must still bind Left/Right to the record's own data members.
        var source = """
            func Inspect(pair: Pair) -> int {
                let text = pair.ToString()
                let hash = pair.GetHashCode()
                let (left, right) = pair
                return left + right + text.Length + hash
            }

            record class Pair(Left: int, Right: int)

            union Either<L, R> {
                case Left(value: L)
                case Right(value: R)
            }
            """;

        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var (compilation, _) = CreateCompilation(source, options: options);
        Assert.Empty(compilation.GetDiagnostics());

        var pair = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.SourceGlobalNamespace.LookupType("Pair"));
        Assert.Contains(pair.GetMembers("ToString").OfType<MethodSymbol>(), static m => m.Parameters.Length == 0);
        Assert.Contains(pair.GetMembers("GetHashCode").OfType<MethodSymbol>(), static m => m.Parameters.Length == 0);
        Assert.Contains(pair.GetMembers("Deconstruct").OfType<MethodSymbol>(), static m => m.Parameters.Length == 2);
    }
}
