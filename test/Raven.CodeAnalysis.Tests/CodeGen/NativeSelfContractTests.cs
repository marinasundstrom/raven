using System.Reflection;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using static Raven.CodeAnalysis.Tests.NativeSelfFixture;

namespace Raven.CodeAnalysis.Tests;

public class NativeSelfContractTests
{
    const string Source = """
        public interface Cloneable { func Clone() -> Self; val Current: Self { get; } }
        public interface Comparable<T> { func Compare(other: T) -> int }
        public interface Number : Comparable<Self> {
            static val Zero: Self { get; }
            static func +(left: Self, right: Self) -> Self
            static func Add(left: Self, right: Self) -> Self
        }
        public struct Count : Number, Cloneable {
            public func Clone() -> Self => self
            public val Current: Self => self
            public var Value: int
            public func Compare(other: Self) -> int => Value - other.Value
            static val Zero: Self => Count()
            static func +(left: Self, right: Self) -> Self => Add(left, right)
            public static func Add(left: Self, right: Self) -> Self {
                var result = Count()
                result.Value = left.Value + right.Value
                return result
            }
        }
        public class Consumer {
            public static func Copy<T>(value: T) -> T where T: Cloneable => value.Clone()
            public static func Sum<T>(left: T, right: T) -> T where T: Number => T.Add(left, right) + T.Zero
        }
        """;

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClr_MetadataAdapterCanImplementImportedContracts()
    {
        foreach (var contract in new[] { typeof(IImportedAssociatedType), typeof(IImportedSelfConstraint) })
        {
            var friends = contract.Assembly.GetCustomAttributes<InternalsVisibleToAttribute>();
            Assert.Contains(friends, friend => friend.AssemblyName == "Raven.CodeAnalysis.NeoClr");
        }
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_AssociatedTypeMembersAndProjectionsReportTargetDiagnostics()
    {
        var tree = SyntaxTree.ParseText("""
            interface Source { type Item }
            class Reader {
                func Read<T>(item: T::Item) -> unit { }
            }
            """);
        var compilation = Compilation.Create("AssociatedTypeTarget", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        Assert.Contains(errors, error => error.Id == "RAV0479");
        Assert.Contains(errors, error => error.Id == "RAV0478");
        var projection = Assert.Single(tree.GetRoot().DescendantNodes().OfType<AssociatedTypeSyntax>());
        Assert.Null(compilation.GetSemanticModel(tree).GetAssociatedTypeInfo(projection));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void ExplicitReceiverTypeSuppliesAssociatedPropertyResultType()
    {
        var tree = SyntaxTree.ParseText("""
            public interface Measurement {
                type Unit
                static val Symbol: Self::Unit { get }
            }

            public struct Length : Measurement {
                type Unit = int
                static val Symbol: int => 42
            }

            func Read<T>() -> T::Unit where T: Measurement => T.Symbol

            func Main() -> int => Read<Length>()
            """);
        var compilation = Compilation.Create("AssociatedGetter", [tree], References(), SelfOptions());
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void NeoClr_AssociatedTypeBindingsKeepRequirementIdentity(bool qualified)
    {
        var name = qualified ? "Source::Item" : "Item";
        var tree = SyntaxTree.ParseText($$"""
            public interface Source {
                type Item
                type Error
            }
            public struct Text : Source {
                type Error = int
                type {{name}} = string
            }
            """);
        var compilation = Compilation.Create("AssociatedTypeBindings", [tree], References(), SelfOptions());
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        Assert.Empty(errors);
        var receiver = compilation.GetTypeByMetadataName("Text")!;
        var item = Assert.Single(compilation.GetAssociatedTypeBindings(receiver, "Item"));
        var error = Assert.Single(compilation.GetAssociatedTypeBindings(receiver, "Error"));
        Assert.Equal("Source", item.Requirement.DeclaringInterface.Name);
        Assert.Equal<string>(["Item", "Error"], AssociatedTypeRequirement.GetNames(item.Conformance));
        Assert.Empty(AssociatedTypeRequirement.GetNames(receiver));
        Assert.Equal(item.Requirement.DeclaringInterface, error.Requirement.DeclaringInterface);
        Assert.Equal(SpecialType.System_String, item.BoundType.SpecialType);
        Assert.Equal(SpecialType.System_Int32, error.BoundType.SpecialType);
        Assert.Empty(compilation.GetAssociatedTypeBindings(receiver, "Unknown"));
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("Item")]
    [InlineData("Source::Item")]
    public void NeoClr_UnionBindsAssociatedTypesInRequirementOrder(string item)
    {
        var tree = SyntaxTree.ParseText($$"""
            public interface Source {
                type Item
                type Error
            }

            public union ReadResult : Source {
                type Error = int
                type {{item}} = string
                case Empty
            }
            """);
        var compilation = Compilation.Create("UnionBindings", [tree], References(), SelfOptions());
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var receiver = compilation.GetTypeByMetadataName("ReadResult")!;
        var output = Assert.Single(compilation.GetAssociatedTypeBindings(receiver, "Item"));
        var error = Assert.Single(compilation.GetAssociatedTypeBindings(receiver, "Error"));
        Assert.Equal(SpecialType.System_String, output.BoundType.SpecialType);
        Assert.Equal(SpecialType.System_Int32, error.BoundType.SpecialType);
        Assert.Equal(output.Conformance, error.Conformance);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClr_UnionWithoutInterfacesReportsUnusedBinding()
    {
        var tree = SyntaxTree.ParseText("union Choice { type Item = int; case Empty }");
        var compilation = Compilation.Create("UnusedBinding", [tree], References(), SelfOptions());
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0479", error.Id);
        Assert.Contains("No matching interface requirement", error.GetMessage());
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_UnionBindingReportsOnlyTargetDiagnostic()
    {
        var tree = SyntaxTree.ParseText("union Choice { type Item = int; case Empty }");
        var compilation = Compilation.Create("UnsupportedBinding", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0479", error.Id);
        Assert.Contains("require the neoCLR target", error.GetMessage());
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("ValueContract")]
    [InlineData("Inherited")]
    public void NeoClr_StructReceiverRequiresValueImplementationsAndConstrainsCallers(string bound)
    {
        var tree = SyntaxTree.ParseText($$"""
            interface ValueContract where Self: struct {}
            interface Inherited : ValueContract {}
            struct Value : {{bound}} {}
            class Reference : {{bound}} {}
            class Caller {
                static func Copy<T>(item: T) -> T where T: {{bound}} => item
            }
            """);
        var compilation = Compilation.Create("ReceiverBounds", [tree], References(), SelfOptions());
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0320", error.Id);
        Assert.Contains("Reference", error.GetMessage());
        var caller = compilation.GetTypeByMetadataName("Caller")!;
        var parameter = Assert.Single(Assert.Single(caller.GetMembers("Copy").OfType<MethodSymbol>()).TypeParameters);
        Assert.True(parameter.IsValueType);
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("where Self: class")]
    [InlineData("where Self: struct where Self: struct")]
    public void NeoClr_InvalidReceiverClauseIsDiagnosed(string clauses)
    {
        var tree = SyntaxTree.ParseText($"interface Contract {clauses} {{}}");
        var compilation = Compilation.Create("InvalidReceiver", [tree], References(), SelfOptions());
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV0399");
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_StructReceiverRequiresNativeSelfButExplicitTypeParameterIsOrdinary()
    {
        var tree = SyntaxTree.ParseText("""
            interface Native where Self: struct {}
            interface Ordinary<Self> where Self: struct {}
            """);
        var compilation = Compilation.Create("ReceiverScope", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0399", diagnostic.Id);
        Assert.Equal(0, diagnostic.Location.GetLineSpan().StartLinePosition.Line);
    }

    const string InheritanceSource = """
        public interface Cloneable { func Clone() -> Self }
        public open class Base : Cloneable {
            public virtual func Clone() -> Self => self
        }
        public class Derived : Base {}
        public class Consumer {
            public static func Copy<T>(value: T) -> T where T: Cloneable => value.Clone()
            public static func Check(value: Derived) -> Base => Copy<Base>(value)
        }
        """;

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    public void SelfInheritancePreservesDeclarationResult(int variant)
    {
        var source = variant switch
        {
            1 => InheritanceSource.Replace("class Derived : Base {}", "class Derived : Base { public override func Clone() -> Base => self }"),
            2 => InheritanceSource.Replace("class Derived : Base {}", "class Derived : Base, Cloneable { func Cloneable.Clone() -> Self => self }")
                .Replace("Check(value: Derived) -> Base => Copy<Base>(value)", "Check(value: Derived) -> Derived => Copy<Derived>(value)"),
            _ => InheritanceSource
        };
        var options = SelfOptions();
        var compilation = Compilation.Create("SelfInheritance", [SyntaxTree.ParseText(source)], References(), options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join("\n", diagnostics));
        var baseType = compilation.GetTypeByMetadataName("Base")!;
        Assert.Same(baseType, baseType.GetMembers("Clone").OfType<MethodSymbol>().Single().ReturnType);
        var derived = compilation.GetTypeByMetadataName("Derived")!;
        if (variant == 1)
            Assert.Same(baseType, derived.GetMembers("Clone").OfType<MethodSymbol>().Single().ReturnType);
        if (variant == 2)
            Assert.Same(derived, derived.GetMembers().OfType<MethodSymbol>()
                .Single(method => !method.ExplicitInterfaceImplementations.IsEmpty).ReturnType);
        AssertRequiresNativeBackend(compilation);
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void InheritedSelfDoesNotPromiseDerivedResult(bool inferred)
    {
        var source = InheritanceSource.Replace("Copy<Base>(value)", inferred ? "Copy(value)" : "Copy<Derived>(value)");
        var options = SelfOptions();
        var compilation = Compilation.Create("SelfInheritance", [SyntaxTree.ParseText(source)], References(), options);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void RedeclaredSelfRejectsInheritedBaseResult(bool wrongExplicitResult)
    {
        var source = InheritanceSource.Replace("class Derived : Base {}", wrongExplicitResult
            ? "class Derived : Base, Cloneable { func Cloneable.Clone() -> Base => self }"
            : "class Derived : Base, Cloneable {}");
        var options = SelfOptions();
        var compilation = Compilation.Create("SelfInheritance", [SyntaxTree.ParseText(source)], References(), options);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void SelfPropertyRedeclarationRequiresDerivedResult(bool redeclared)
    {
        var source = """
            interface CurrentValue { val Current: Self { get; } }
            open class Base : CurrentValue { val Current: Self => self }
            class Derived : Base {}
            """;
        if (redeclared)
            source = source.Replace("Derived : Base", "Derived : Base, CurrentValue");
        var options = SelfOptions();
        var compilation = Compilation.Create("SelfPropertyInheritance", [SyntaxTree.ParseText(source)], References(), options);
        Assert.Equal(redeclared, compilation.GetDiagnostics().Any(d => d.Severity == DiagnosticSeverity.Error));
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("func Update(other: Self) -> int", "func Contract.Update(other: Self) -> int => 1")]
    [InlineData("val Current: Self { get; }", "val Contract.Current: Self => self")]
    [InlineData("val self[key: Self]: int { get; }", "val Contract.self[key: Self]: int => 1")]
    public void ExplicitSelfSignatureUsesImplementingType(string requirement, string implementation)
    {
        var source = $$"""
            interface Contract { {{requirement}} }
            class Owner : Contract { {{implementation}} }
            """;
        var compilation = Compilation.Create("ExplicitSelf", [SyntaxTree.ParseText(source)], References(), SelfOptions());
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join("\n", diagnostics));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NativeSelfKeepsInterfaceArityAndGenericResult()
    {
        var contract = new RuntimeSelfTypeContract("NativeSelfReference", "NativeSelfMarker");
        var options = SelfOptions()
            .WithAllowNullableValueTypes(false)
            .WithRuntimeSelfTypeContract(contract)
            .WithAsyncCancellationPropagation(true);
        Assert.False(options.AllowNullableValueTypes);
        Assert.Same(contract, options.WithAllowNullableValueTypes(true).RuntimeSelfTypeContract);
        var compilation = Compilation.Create("NativeSelfProbe", [SyntaxTree.ParseText(Source)], References(), options);
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(!diagnostics.Any(d => d.Severity == DiagnosticSeverity.Error), string.Join("\n", diagnostics));
        var number = compilation.GetTypeByMetadataName("Number")!;
        Assert.Empty(number.TypeParameters);
        var count = compilation.GetTypeByMetadataName("Count")!;
        var comparable = Assert.Single(number.Interfaces);
        Assert.Equal("Comparable", comparable.Name);
        Assert.Equal("NativeSelfMarker", Assert.Single(comparable.TypeArguments).Name);
        Assert.Same(count, count.GetMembers("Compare").OfType<MethodSymbol>().Single().Parameters.Single().Type);
        Assert.Same(count, count.GetMembers("Add").OfType<MethodSymbol>().Single().ReturnType);
        var consumer = compilation.GetTypeByMetadataName("Consumer")!;
        Assert.Single(consumer.GetMembers("Sum").OfType<MethodSymbol>().Single().TypeParameters);
        var copy = consumer.GetMembers("Copy").OfType<MethodSymbol>().Single();
        Assert.Same(Assert.Single(copy.TypeParameters), copy.ReturnType);
        Assert.Equal("Cloneable", copy.TypeParameters[0].ConstraintTypes.Single().Name);
        AssertRequiresNativeBackend(compilation);
    }

    private static void AssertRequiresNativeBackend(Compilation compilation)
    {
        // Native signature emission is covered by NeoClrMetadataProbe's source-core gate.
        using var output = new MemoryStream();
        output.Write([1, 2, 3]);
        var result = compilation.Emit(output);
        Assert.False(result.Success);
        Assert.Contains(result.Diagnostics, diagnostic => diagnostic.Id == "RAVT003");
        Assert.Equal(new byte[] { 1, 2, 3 }, output.ToArray());
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void ErasedSelfCallAndWrongImplementationAreRejected()
    {
        foreach (var source in new[] {
            "interface Cloneable { func Clone() -> Self } func Bad(value: Cloneable) { value.Clone() }",
            Source.Replace("public static func Add(left: Self, right: Self) -> Self", "public static func Add(left: Self, right: Self) -> string").Replace("return result", "return \"wrong\"")
        })
        {
            var options = SelfOptions()
            .WithAsyncCancellationPropagation(true);
            var compilation = Compilation.Create("NativeSelfProbe", [SyntaxTree.ParseText(source)], References(), options);
            Assert.Contains(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        }
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetRejectsConfiguredSelfBeforeLoadingReferencesOrWritingOutput()
    {
        var options = CompilationOptions.DotNet.WithRuntimeSelfTypeContract(new("Missing", "Self"));
        var compilation = Compilation.Create("InvalidSelf", [], [], options);
        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal("RAVT003", diagnostic.Id);
        Assert.Contains("native Self requires TargetPlatform.NeoCLR", diagnostic.GetMessage());
        using var output = new MemoryStream();
        output.Write([1, 2, 3]);
        Assert.False(compilation.Emit(output).Success);
        Assert.Equal(new byte[] { 1, 2, 3 }, output.ToArray());
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetSemanticQueriesKeepUserDefinedSelfOrdinaryEvenWithInvalidContract()
    {
        var tree = SyntaxTree.ParseText("class Self {}\nclass Example { val Value: Self { get; } }");
        var compilation = Compilation.Create("OrdinarySelf", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithRuntimeSelfTypeContract(new("Missing", "Marker")));
        var identifier = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Single(node => node.Identifier.ValueText == "Self");
        var type = compilation.GetSemanticModel(tree).GetTypeInfo(identifier).Type;
        Assert.Equal("Self", type?.Name);
        Assert.Equal("OrdinarySelf", type?.ContainingAssembly?.Name);
        Assert.False(compilation.HasNativeSelfContract);
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void NeoClrWithoutSelfMappingKeepsUserDefinedSelfOrdinary(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("class Self {}\nclass Example { val Value: Self { get; } }");
        var compilation = Compilation.Create("OrdinaryNeoSelf", [tree], References(),
            SelfOptions().WithRuntimeSelfTypeContract(null));
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var identifier = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Single(node => node.Identifier.ValueText == "Self");
        var type = compilation.GetSemanticModel(tree).GetTypeInfo(identifier).Type;
        Assert.Equal("Self", type?.Name);
        Assert.Equal("OrdinaryNeoSelf", type?.ContainingAssembly?.Name);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void OrdinaryClrCompilationDoesNotEnableNativeSelf()
    {
        var compilation = Compilation.Create("Ordinary", [SyntaxTree.ParseText(Source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }
}
