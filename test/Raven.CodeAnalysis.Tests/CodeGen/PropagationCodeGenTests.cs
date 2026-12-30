using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class PropagationCodeGenTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("checked", false, false)]
    [InlineData("unchecked", false, false)]
    [InlineData("checked", true, false)]
    [InlineData("unchecked", true, false)]
    [InlineData("checked", false, true)]
    [InlineData("unchecked", false, true)]
    [InlineData("checked", true, true)]
    [InlineData("unchecked", true, true)]
    public void DotNet_PropagationPreservesNumericConversionContext(string context, bool fail, bool expression)
    {
        var body = expression
            ? $"let value = {context}((byte)(Read(fail)?))\nreturn .Ok(value)"
            : $"{context} {{\nlet value = (byte)Read(fail)?\nreturn .Ok(value)\n}}";
        var code = $$"""
            import System.*

            class Harness {
                private static func Read(fail: bool) -> Result<int, string> {
                    if fail {
                        return .Failure("failed")
                    }
                    return .Ok(256)
                }

                private static func Run(fail: bool) -> Result<byte, string> {
                    {{body}}
                }

                static func Check(fail: bool) -> bool {
                    let result = Run(fail)
                    if fail {
                        return result is .Failure("failed")
                    }
                    return result is .Ok(let x) && x == 0
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("checked-propagation", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        var check = loaded.Assembly.GetType("Harness")!.GetMethod("Check")!;
        if (context == "checked" && !fail)
        {
            var error = Assert.Throws<TargetInvocationException>(() => check.Invoke(null, [fail]));
            Assert.IsType<OverflowException>(error.InnerException);
        }
        else
        {
            Assert.Equal(true, check.Invoke(null, [fail]));
        }
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void CallArgumentPropagationPreservesReceiverAndArgumentOrder(bool fail, bool grouped)
    {
        var argument = grouped ? "(Read(fail)? == 7)" : "Read(fail)? == 7";
        var code = $$"""
            import System.*
            class Harness {
                private static var count: int = 0
                private static func Target() -> Harness {
                    count = count * 10 + 1
                    return Harness()
                }
                private static func Mark(value: int) -> int {
                    count = count * 10 + value
                    return value
                }
                private static func Read(fail: bool) -> Result<int, string> {
                    _ = Mark(3)
                    if fail { return .Failure("failed") }
                    return .Ok(7)
                }
                private func Use(first: int, matched: bool, last: int) {
                    if first == 2 && matched && last == 4 { _ = Mark(5) }
                }
                private static func Run(fail: bool) -> Result<int, string> {
                    Target().Use(Mark(2), {{argument}}, Mark(4))
                    return .Ok(count)
                }
                public static func Check(fail: bool) -> bool {
                    let result = Run(fail)
                    if fail { return count == 123 && result is .Failure("failed") }
                    return count == 12345 && result is .Ok(12345)
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("call-propagation", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        Assert.Equal(true, loaded.Assembly.GetType("Harness")!.GetMethod("Check")!.Invoke(null, [fail]));
    }

    [Theory]
    [InlineData(false, false, false)]
    [InlineData(false, false, true)]
    [InlineData(false, true, false)]
    [InlineData(false, true, true)]
    [InlineData(true, false, false)]
    [InlineData(true, false, true)]
    [InlineData(true, true, false)]
    [InlineData(true, true, true)]
    public void ConditionPropagationPreservesShortCircuitAndResidual(bool skip, bool fail, bool conjunction)
    {
        const string code = """
            import System.*
            class Harness {
                private static var count: int = 0
                private static func Read(fail: bool) -> Result<int, string> {
                    count += 1
                    if fail { return .Failure("failed") }
                    return .Ok(7)
                }
                private static func Run(skip: bool, fail: bool, conjunction: bool) -> Result<int, string> {
                    if conjunction {
                        if !skip && 7 == Read(fail)? {
                            count += 10
                            return .Ok(42)
                        }
                        return .Ok(9)
                    }
                    if skip || Read(fail)? != 7 {
                        return .Ok(9)
                    }
                    count += 10
                    return .Ok(42)
                }
                public static func Check(skip: bool, fail: bool, conjunction: bool) -> bool {
                    let result = Run(skip, fail, conjunction)
                    if skip { return count == 0 && result is .Ok(9) }
                    if fail { return count == 1 && result is .Failure("failed") }
                    return count == 11 && result is .Ok(42)
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("condition-propagation", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        Assert.Equal(true, loaded.Assembly.GetType("Harness")!.GetMethod("Check")!.Invoke(null, [skip, fail, conjunction]));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void BinaryPropagationPreservesEvaluationAndEarlyReturn(bool fail)
    {
        const string code = """
            import System.*
            class Harness {
                private static var count: int = 0
                private static func Left() -> int {
                    count = count * 10 + 1
                    return 10
                }
                private static func Read(fail: bool) -> Result<int, string> {
                    count = count * 10 + 2
                    if fail { return .Failure("failed") }
                    return .Ok(7)
                }
                private static func Right() -> int {
                    count = count * 10 + 3
                    return 2
                }
                private static func Run(fail: bool) -> Result<int, string> {
                    let value = Left() + Read(fail)? * Right()
                    count = count * 10 + 4
                    return .Ok(value)
                }
                public static func Check(fail: bool) -> bool {
                    let result = Run(fail)
                    if fail { return count == 12 && result is .Failure("failed") }
                    return count == 1234 && result is .Ok(24)
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("binary-propagation", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        Assert.Equal(true, loaded.Assembly.GetType("Harness")!.GetMethod("Check")!.Invoke(null, [fail]));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void LocalAssignmentPropagationEvaluatesOnceAndReturnsBeforeFollowingMutation(bool fail)
    {
        const string code = """
            import System.*
            class Harness {
                private static var count: int = 0
                private static func Read(fail: bool) -> Result<int, string> {
                    count += 1
                    if fail { return .Failure("failed") }
                    return .Ok(7)
                }
                private static func Run(fail: bool) -> Result<int, string> {
                    var value = 3
                    value = value + Read(fail)?
                    count += 10
                    return .Ok(value)
                }
                public static func Check(fail: bool) -> bool {
                    let result = Run(fail)
                    if fail { return count == 1 && result is .Failure("failed") }
                    return count == 11 && result is .Ok(10)
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("assignment-propagation", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        Assert.Equal(true, loaded.Assembly.GetType("Harness")!.GetMethod("Check")!.Invoke(null, [fail]));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void ConditionalPropagationPreservesSelectedBranchAndEarlyReturn(bool chooseFirst, bool fail)
    {
        const string code = """
            import System.*
            class Harness {
                private static var count: int = 0
                private static func Read(fail: bool, value: int) -> Result<int, string> {
                    count = count * 10 + value
                    if fail { return .Failure("failed") }
                    return .Ok(value)
                }
                private static func Run(chooseFirst: bool, fail: bool) -> Result<int, string> {
                    let value = 10 + if chooseFirst {
                        count = 1
                        Read(fail, 2)?
                    } else {
                        count = 3
                        Read(fail, 4)?
                    }
                    count = count * 10 + 5
                    return .Ok(value)
                }
                public static func Check(chooseFirst: bool, fail: bool) -> bool {
                    let result = Run(chooseFirst, fail)
                    if fail {
                        let expected = if chooseFirst { 12 } else { 34 }
                        return count == expected && result is .Failure("failed")
                    }
                    if chooseFirst { return count == 125 && result is .Ok(12) }
                    return count == 345 && result is .Ok(14)
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("conditional-propagation", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        Assert.Equal(true, loaded.Assembly.GetType("Harness")!.GetMethod("Check")!.Invoke(null, [chooseFirst, fail]));
    }

    [Fact]
    public void DiscardedPropagationEvaluatesOnceAndStopsOnError()
    {
        const string code = """
            import System.*
            class Harness {
                private static var count: int = 0
                private static func Read(fail: bool) -> Result<int, string> {
                    count += 1
                    if fail { return .Failure("failed") }
                    return .Ok(7)
                }
                private static func Run(fail: bool) -> Result<int, string> {
                    _ = Read(fail)?
                    count += 10
                    return .Ok(42)
                }
                public static func Check() -> bool {
                    let ok = Run(false)
                    if count != 11 || !(ok is .Ok(42)) { return false }
                    let error = Run(true)
                    return count == 12 && error is .Failure("failed")
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("discard-propagation", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        Assert.Equal(true, loaded.Assembly.GetType("Harness")!.GetMethod("Check")!.Invoke(null, null));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CustomCarrier_PropagationUsesContractForEarlyReturn(bool validCarrier)
    {
        const string code = """
import System.*

record struct IntAttempt(Value: int, Error: string?, IsSuccess: bool)
    : System.IPropagatable<IntAttempt, int, string> {
    static func Success(value: int) -> IntAttempt => IntAttempt(value, null, true)
    static func Failure(error: string) -> IntAttempt => IntAttempt(default, error, false)

    func TryGetOutput(out output: int) -> bool {
        output = Value
        return IsSuccess
    }

    func TryGetResidual(out residual: string) -> bool {
        residual = ""
        if Error is string error {
            residual = error
        }
        return !IsSuccess
    }

    static func FromResidual(residual: string) -> IntAttempt => Failure(residual)
}

class Harness {
    private static func Failure() -> IntAttempt => IntAttempt.Failure("stopped")

    private static func Propagate() -> IntAttempt {
        let value = Failure()?
        return IntAttempt.Success(value + 1)
    }

    public static func Check() -> bool {
        let result = Propagate()
        return !result.IsSuccess && result.Error == "stopped"
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(validCarrier ? code : code.Replace("return !IsSuccess", "return false"));
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create(
            "custom-carrier-propagation",
            [syntaxTree],
            references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var harnessType = loaded.Assembly.GetType("Harness", throwOnError: true)!;
        var check = harnessType.GetMethod("Check", BindingFlags.Public | BindingFlags.Static)!;

        if (validCarrier)
            Assert.Equal(true, check.Invoke(null, null));
        else
            Assert.IsType<NullReferenceException>(Assert.Throws<TargetInvocationException>(() => check.Invoke(null, null)).InnerException);
    }

    [Fact]
    public void CustomCarrier_QuestionDotPropagatesBeforeMemberAccess()
    {
        const string code = """
import System.*

record struct StringAttempt(Value: string?, Error: string?, IsSuccess: bool)
    : System.IPropagatable<StringAttempt, string, string> {
    static func Success(value: string) -> StringAttempt => StringAttempt(value, null, true)
    static func Failure(error: string) -> StringAttempt => StringAttempt(null, error, false)

    func TryGetOutput(out output: string) -> bool {
        output = ""
        if Value is string value {
            output = value
        }
        return IsSuccess
    }

    func TryGetResidual(out residual: string) -> bool {
        residual = ""
        if Error is string error {
            residual = error
        }
        return !IsSuccess
    }

    static func FromResidual(residual: string) -> StringAttempt => Failure(residual)
}

record struct IntAttempt2(Value: int, Error: string?, IsSuccess: bool)
    : System.IPropagatable<IntAttempt2, int, string> {
    static func Success(value: int) -> IntAttempt2 => IntAttempt2(value, null, true)
    static func Failure(error: string) -> IntAttempt2 => IntAttempt2(default, error, false)

    func TryGetOutput(out output: int) -> bool {
        output = Value
        return IsSuccess
    }

    func TryGetResidual(out residual: string) -> bool {
        residual = ""
        if Error is string error {
            residual = error
        }
        return !IsSuccess
    }

    static func FromResidual(residual: string) -> IntAttempt2 => Failure(residual)
}

class Harness {
    private static func Length(value: StringAttempt) -> IntAttempt2 {
        let length = value?.Length
        return IntAttempt2.Success(length)
    }

    public static func CheckSuccess() -> bool {
        let result = Length(StringAttempt.Success("raven"))
        return result.IsSuccess && result.Value == 5
    }

    public static func CheckFailure() -> bool {
        let result = Length(StringAttempt.Failure("stopped"))
        return !result.IsSuccess && result.Error == "stopped"
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create(
            "custom-carrier-question-dot-propagation",
            [syntaxTree],
            references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var harnessType = loaded.Assembly.GetType("Harness", throwOnError: true)!;

        Assert.Equal(true, harnessType.GetMethod("CheckSuccess", BindingFlags.Public | BindingFlags.Static)!.Invoke(null, null));
        Assert.Equal(true, harnessType.GetMethod("CheckFailure", BindingFlags.Public | BindingFlags.Static)!.Invoke(null, null));
    }

    [Fact]
    public void InterfaceConformingGenericStructUnion_PropagationMaterializesEmptyCaseCarrier()
    {
        const string code = """
interface IOptional {}

union Optional<T>: IOptional {
    case Some(value: T)
    case None
}

class Harness {
    private static func NoneValue() -> Optional<int> {
        return .None
    }

    private static func PropagateNone() -> Optional<int> {
        let value = NoneValue()?
        return .Some(value)
    }

    public static func Check() -> bool {
        return PropagateNone() is .None
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create(
            "struct-union-propagation",
            [syntaxTree],
            references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var runtimeAssembly = loaded.Assembly;
        var harnessType = runtimeAssembly.GetType("Harness", throwOnError: true)!;
        var check = harnessType.GetMethod("Check", BindingFlags.Public | BindingFlags.Static)!;

        Assert.Equal(true, check.Invoke(null, null));
    }
}
