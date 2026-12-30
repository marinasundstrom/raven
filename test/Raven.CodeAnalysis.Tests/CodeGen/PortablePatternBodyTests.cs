using System.Reflection;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public class PortablePatternBodyTests
{
    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("[1, ...let segment, 9]", "[4, 5]")]
    [InlineData("[...let segment, 9]", "[]")]
    [InlineData("[1, ...let segment]", "[4, 5]")]
    [InlineData("[..., ..2 let segment, 9]", "[4, 5]")]
    public void NeoClrCapturedArraySegmentCanBeMatchedAgain(string pattern, string nested)
    {
        var tree = SyntaxTree.ParseText($$"""
            public static class Consumer {
                public static func Read(input: int[]) -> bool {
                    if input is {{pattern}} {
                        return segment is {{nested}}
                    }
                    return false
                }
            }
            """);
        var compilation = Compilation.Create("NativeArraySegment", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR)
                .WithMetadataImportOptions(new MetadataImportOptions()));
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = (MethodSymbol)model.GetDeclaredSymbol(syntax)!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsArrays: true, allowsCasePatterns: true);
        Assert.True(SourceCallablePlan.TryCreate(symbol, out var plan, capabilities));
        Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("== expected", true, false, false, true)]
    [InlineData("!= expected", false, true, true, false)]
    [InlineData("\"same\"", true, false, false, false)]
    public void DotNetStringPatternsPreserveContentAndNullSemantics(string pattern, bool equal, bool different,
        bool nullSubject, bool bothNull)
    {
        var tree = SyntaxTree.ParseText($$"""
            public static class Consumer {
                public static func Read(input: string, expected: string) -> bool {
                    if input is {{pattern}} { return true }
                    return false
                }
            }
            """);
        var compilation = Compilation.Create("PatternComparison", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsExternalReferenceSignatures: true, allowsCasePatterns: true);
        Assert.True(SourceCallablePlan.TryCreate(symbol, out var plan, capabilities));
        Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);

        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, TestMetadataReferences.Default);
        var read = loaded.Assembly.GetType("Consumer")!.GetMethod("Read")!.CreateDelegate<Func<string?, string?, bool>>();
        Assert.Equal(equal, read(new string("same".AsSpan()), "same"));
        Assert.Equal(different, read("other", "same"));
        Assert.Equal(nullSubject, read(null, "same"));
        Assert.Equal(bothNull, read(null, null));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrDeconstructionStoresUseSharedLocationAndConversionLowering()
    {
        var tree = SyntaxTree.ParseText("""
            public record class Pair(Left: int, Right: int)
            public class Consumer {
                public field First: int = 0
                public field Second: int = 0
                public func Assign(pair: Pair) -> int {
                    (First, self.Second) = pair
                    return First + Second
                }
            }
            """);
        var compilation = Compilation.Create("NativeDeconstructionTargets", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR)
                .WithMetadataImportOptions(new MetadataImportOptions()));
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single(m => m.Identifier.ValueText == "Assign");
        var symbol = (MethodSymbol)model.GetDeclaredSymbol(syntax)!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsRootClassLocals: true, allowsRootClassSignatures: true, allowsManagedReferences: true,
            allowsImportedCompositionCalls: true, allowsCasePatterns: true);
        Assert.True(SourceCallablePlan.TryCreate(symbol, out var plan, capabilities));
        Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("Result<Route, int>")]
    [InlineData("Optional<Route>")]
    public void ConditionalChainRequiresCarrierCaseSupport(string carrier)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*
            public class Route {
                func Step(value: {{carrier}}) -> {{carrier}} => value
                public static func Configure(input: {{carrier}}) -> {{carrier}} {
                    return input?
                        .Step(input)?
                        .Step(input)
                }
            }
            """);
        var compilation = Compilation.Create("CarrierChain", [tree], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Last();
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var method = (MethodSymbol)model.GetDeclaredSymbol(syntax)!;

        bool CanLower(bool cases, out string? detail)
        {
            var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
                Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
                allowsRootClassLocals: true, allowsRootClassSignatures: true, allowsGenericClassOwners: true,
                allowsExternalReferenceSignatures: true, allowsExternalValueSignatures: true, allowsNestedExternalTypes: true,
                allowsExternalInstanceCalls: true, allowsExternalValueInstanceCalls: true, allowsManagedReferences: true, allowsCasePatterns: cases);
            var success = LinearMethodBody.TryLower(method, model, syntax.Body!, _ => false,
                out _, out var failure, capabilities);
            detail = failure?.Detail;
            return success;
        }

        Assert.True(CanLower(true, out var detail), detail);
        Assert.False(CanLower(false, out _));
    }

    [Theory]
    [InlineData("")]
    [InlineData(" _")]
    [InlineData(" matched")]
    public void GenericTypePatternPreservesClrBehavior(string designator)
    {
        var tree = SyntaxTree.ParseText($$"""
            public static class Consumer {
                public static func Matches<T>(value: object?) -> bool => value is T{{designator}}
            }
            """);
        var compilation = Compilation.Create("GenericPattern" + Guid.NewGuid().ToString("N"), [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsRootClassLocals: true, allowsRootClassSignatures: true, allowsGenericMethods: true, allowsExternalReferenceSignatures: true,
            allowsManagedReferences: true, allowsCasePatterns: true);
        Assert.True(SourceCallablePlan.TryCreate(symbol, out var plan, capabilities));
        Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        var method = Assembly.Load(image.ToArray()).GetType("Consumer")!.GetMethod("Matches")!;
        Assert.Equal(true, method.MakeGenericMethod(typeof(int)).Invoke(null, [42]));
        Assert.Equal(false, method.MakeGenericMethod(typeof(bool)).Invoke(null, [42]));
        Assert.Equal(true, method.MakeGenericMethod(typeof(object)).Invoke(null, [new object()]));
        Assert.Equal(false, method.MakeGenericMethod(typeof(object)).Invoke(null, [null]));
    }

    [Theory]
    [InlineData("Response { Value: let value } => value")]
    [InlineData("Response { Value: 42 } => 42")]
    public void NativeUnionPropertyPatternExtractsValueReceiver(string arm)
    {
        var tree = SyntaxTree.ParseText($$"""
            public struct Response {
                val Value: int
                init(value: int) { Value = value }
            }
            public static class Consumer {
                public static func Read(input: Response | int) -> int {
                    return match input {
                        {{arm}}
                        _ => -1
                    }
                }
            }
            """);
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithTargetPlatform(TargetPlatform.NeoCLR)
            .WithMetadataImportOptions(new MetadataImportOptions());
        var compilation = Compilation.Create("NativePropertyPattern", [tree], TestMetadataReferences.Default, options);
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single(m => m.Identifier.ValueText == "Read");
        var symbol = (MethodSymbol)model.GetDeclaredSymbol(syntax)!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsRootClassLocals: true, allowsRootClassSignatures: true, allowsManagedReferences: true,
            allowsImportedCompositionCalls: true, allowsCasePatterns: true);
        Assert.True(SourceCallablePlan.TryCreate(symbol, out var plan, capabilities));
        Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
    }

    [Fact]
    public void PortableReferenceFieldReturnUsesEmptyStackBoundary()
    {
        const string source = """
        public class Cell {
            public field Value: int
        }
        public static class Consumer {
            public static func Read(input: Cell?) -> int {
                let cell = Cell()
                cell.Value = {
                    if input is null { return 42 }
                    1
                }
                return cell.Value
            }
            public static func Run() -> int {
                if Read(Cell()) != 1 { return 0 }
                return Read(null)
            }
        }
        """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("FieldReturn", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single(m => m.Identifier.ValueText == "Read");
        var symbol = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsRootClassLocals: true, allowsRootClassSignatures: true, allowsCasePatterns: true);
        Assert.True(SourceCallablePlan.TryCreate(symbol, out var plan, capabilities));
        Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
    }

    [Theory]
    [InlineData("""
        public class Cell {
            val Value: int
            init(value: int) { Value = value }
        }
        public static class Consumer {
            public static func Read(input: Cell?) -> int {
                let first = if input is Cell value { value.Value } else { 1 }
                let second = if input is Cell value { value.Value } else { 1 }
                return first + second
            }
            public static func Run() -> int {
                if Read(null) != 2 { return 0 }
                return Read(Cell(21))
            }
        }
        """)]
    [InlineData("""
        public class Cell {
            val Value: int
            init(value: int) { Value = value }
        }
        public static class Consumer {
            public static func Read(value: Cell?) -> int {
                let copy: Cell? = value
                if copy is not null {
                    if copy is Cell cell { return cell.Value }
                }
                return 1
            }
            public static func Run() -> int {
                if Read(null) != 1 { return 0 }
                return Read(Cell(42))
            }
        }
        """)]
    [InlineData("""
        import Outcome.*
        public union Outcome<T> {
            case Completed(T)
            case Cancelled
        }
        public static class Consumer {
            public static func Read(value: Outcome<int>) -> int {
                if value is Cancelled { return 42 }
                return 0
            }
            public static func Run() -> int => Read(.Cancelled)
        }
        """)]
    [InlineData("""
        public static class Consumer {
            public static func Read(value: long) -> int {
                if value is 4294967296L { return 42 }
                if value is 0L { return 1 }
                return 2
            }
            public static func Run() -> int {
                if Read(0L) != 1 || Read(4294967297L) != 2 { return 0 }
                return Read(4294967296L)
            }
        }
        """)]
    [InlineData("""
        public static class Consumer {
            public static func Read(value: string?) -> int {
                if value is "hello" { return 42 }
                if value is "" { return 1 }
                return 2
            }
            public static func Run() -> int {
                if Read(null) != 2 || Read("other") != 2 || Read("") != 1 { return 0 }
                return Read(string.Concat("hel", "lo"))
            }
        }
        """)]
    [InlineData("""
        public static class Consumer {
            public static func Read(input: int) -> int {
                if ({
                    if input == 0 { return 42 }
                    1
                } is 1) { return 42 }
                return 0
            }
            public static func Run() -> int => Read(0)
        }
        """)]
    [InlineData("""
        public static class Consumer {
            public static func Read(input: int) -> int {
                let matched = ({
                    if input == 0 { return 42 }
                    1
                } is 1)
                return if matched { 42 } else { 0 }
            }
            public static func Run() -> int => Read(0)
        }
        """)]
    [InlineData("""
        public static class Consumer {
            static var log: int = 0
            static func Record(value: int) -> int { log = log * 10 + value; return value }
            static func Pair(first: int, second: int) -> int => first + second + 39
            public static func Read(input: int) -> int {
                return Pair(Record(1), {
                    if input == 0 { return 42 }
                    Record(2)
                })
            }
            public static func Run() -> int {
                if Read(0) != 42 || log != 1 { return 0 }
                log = 0
                if Read(1) != 42 || log != 12 { return 0 }
                return 42
            }
        }
        """)]
    [InlineData("""
        public static class Consumer {
            public static func Read(value: long) -> int {
                if value is 42 { return 42 }
                return 0
            }
            public static func Run() -> int {
                if Read(4294967338L) != 0 { return 0 }
                if Read(-42L) != 0 { return 0 }
                return Read(42L)
            }
        }
        """)]
    public void PortablePatternsPreserveOrdinaryDotNetResults(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("PortablePatterns" + Guid.NewGuid().ToString("N"), [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single(m => m.Identifier.ValueText == "Read");
        var symbol = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsRootClassLocals: true, allowsRootClassSignatures: true, allowsGenericClassOwners: true,
            allowsGenericStaticOwners: true, allowsGenericInstanceMethods: true, allowsConstructedFieldReferences: true,
            allowsManagedReferences: true, allowsCasePatterns: true);
        Assert.True(SourceCallablePlan.TryCreate(symbol, out var plan, capabilities));
        Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        Assert.Equal(42, Assembly.Load(image.ToArray()).GetType("Consumer")!.GetMethod("Run")!.Invoke(null, null));
    }
}
