using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class AbstractMemberImplementationTests : DiagnosticTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("class", "interface Contract { func Run() -> unit }")]
    [InlineData("interface", "interface Contract { func Run() -> unit }")]
    [InlineData("class", "abstract class Contract { abstract func Run() -> unit }")]
    [InlineData("interface", "abstract class Contract { abstract func Run() -> unit }")]
    public void NestedClassMustImplementRequiredMember(string container, string contract)
    {
        var source = $$"""
            {{contract}}
            {{container}} Outer {
                class Inner : Contract { }
            }
            """;

        CreateVerifier(source, [
            new DiagnosticResult(CompilerDiagnostics.TypeDoesNotImplementAbstractMember.Id)
                .WithSpan(3, 11, 3, 16)
                .WithArguments("Inner", "Run()", "Contract")
        ]).Verify();
    }

    [Fact]
    public void DerivedClassWithoutAbstractMember_ReportsWarning()
    {
        const string source = """
abstract class Base {
    abstract func Bar() -> unit
}

class Derived : Base {
}
""";

        var verifier = CreateVerifier(
            source,
            [
                new DiagnosticResult(CompilerDiagnostics.TypeDoesNotImplementAbstractMember.Id)
                    .WithSpan(5, 7, 5, 14)
                    .WithArguments("Derived", "Bar()", "Base")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void ClassWithoutSourceInterfaceMethod_ReportsDiagnostic()
    {
        const string source = """
interface IResource {
    func Dispose() -> unit
}

class Resource : IResource {
}
""";

        var verifier = CreateVerifier(
            source,
            [
                new DiagnosticResult(CompilerDiagnostics.TypeDoesNotImplementAbstractMember.Id)
                    .WithSpan(5, 7, 5, 15)
                    .WithArguments("Resource", "Dispose()", "IResource")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void ClassWithoutStaticInterfaceMethod_ReportsDiagnostic()
    {
        const string source = """
interface IFactory<TSelf, TValue> {
    static func Create(value: TValue) -> TSelf
}

class Factory : IFactory<Factory, int> {
}
""";

        var verifier = CreateVerifier(
            source,
            [
                new DiagnosticResult(CompilerDiagnostics.TypeDoesNotImplementAbstractMember.Id)
                    .WithSpan(5, 7, 5, 14)
                    .WithArguments("Factory", "Create(value: int)", "IFactory<Factory, int>")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void StaticInterfaceMethod_SatisfiesInterfaceContract()
    {
        const string source = """
interface IFactory<TSelf, TValue> {
    static func Create(value: TValue) -> TSelf
}

class Factory : IFactory<Factory, int> {
    init() {}
    static func Create(value: int) -> Factory => Factory()
}
""";

        CreateVerifier(source).Verify();
    }

    [Fact]
    public void ClassWithoutMetadataInterfaceMethod_ReportsDiagnostic()
    {
        const string source = """
import System.*

class Resource : IDisposable {
}
""";

        var verifier = CreateVerifier(
            source,
            [
                new DiagnosticResult(CompilerDiagnostics.TypeDoesNotImplementAbstractMember.Id)
                    .WithSpan(3, 7, 3, 15)
                    .WithArguments("Resource", "Dispose()", "IDisposable")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void MetadataBaseClassInterfaceImplementation_IsInherited()
    {
        const string source = """
import System.IO.*

class Buffer : MemoryStream {
}
""";

        CreateVerifier(source).Verify();
    }

    [Fact]
    public void ExplicitInterfaceProperty_SatisfiesInterfaceContract()
    {
        const string source = """
interface IError {
    val Cause: IError? => null
}

class Error : IError {
    val IError.Cause: IError? => null
}
""";

        CreateVerifier(source).Verify();
    }

    [Fact]
    public void ExplicitInterfaceMethod_SatisfiesInterfaceContract()
    {
        const string source = """
interface ILogger {
    func Log(message: string) -> unit
}

class Logger : ILogger {
    func ILogger.Log(message: string) -> unit { }
}
""";

        CreateVerifier(source).Verify();
    }

    [Fact]
    public void DefaultInterfaceProperty_DoesNotRequireImplementation()
    {
        const string source = """
interface IMacroDefinition {
    val AcceptsArguments: bool => false
}

class ObservableMacro : IMacroDefinition {
}
""";

        CreateVerifier(source).Verify();
    }

    [Fact]
    public void DefaultInterfaceMethod_DoesNotRequireImplementation()
    {
        const string source = """
interface ILogger {
    func Log(message: string) -> unit { }
}

class Logger : ILogger {
}
""";

        CreateVerifier(source).Verify();
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("Left, Right")]
    [InlineData("Right, Left")]
    public void DiamondInheritanceReportsOnlyTheMissingRequirement(string parents)
    {
        var source = $$"""
            interface Root {
                func Required() -> unit
                func Defaulted() -> unit { }
            }
            interface Left : Root { func Provided() -> unit }
            interface Right : Root { }
            interface Combined : {{parents}} { }
            class Consumer : Combined {
                func Provided() -> unit { }
            }
            """;

        CreateVerifier(source, [
            new DiagnosticResult(CompilerDiagnostics.TypeDoesNotImplementAbstractMember.Id)
                .WithSpan(8, 7, 8, 15)
                .WithArguments("Consumer", "Required()", "Root")
        ]).Verify();
    }

    [Fact]
    public void InheritedMetadataDefaultInterfaceMethod_DoesNotRequireImplementation()
    {
        const string source = """
import Raven.CodeAnalysis.Macros.*

class TypedMacro : IMacroDefinition {
    val Name: string => "typed"

    func Expand(context: TokenTreeMacroContext) -> FreestandingMacroExpansionResult {
        FreestandingMacroExpansionResult.Empty
    }
}
""";

        var verifier = CreateVerifier(source);
        verifier.Test.State.AdditionalReferences =
        [
            MetadataReference.CreateFromFile(typeof(IMacroDefinition).Assembly.Location)
        ];
        verifier.Verify();
    }
}
