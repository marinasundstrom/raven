using System;
using System.Linq;

using Raven.CodeAnalysis;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class ResultPropagationImplicitErrorConversionDiagnosticTests : CompilationTestBase
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("int", "long", true)]
    [InlineData("long", "int", false)]
    public void PropagationRequiresImplicitResidualConversion(string sourceType, string targetType, bool accepted)
    {
        var source = $$"""
            union Result<T, E> {
                case Ok(value: T)
                case Error(data: E)
            }

            func execute(input: Result<int, {{sourceType}}>) -> Result<int, {{targetType}}> {
                let value = input?
                return .Ok(value)
            }
            """;

        var (compilation, _) = CreateCompilation(source);
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        if (accepted)
            Assert.Empty(errors);
        else
        {
            var diagnostic = Assert.Single(errors);
            Assert.Equal(CompilerDiagnostics.CannotConvertFromTypeToType, diagnostic.Descriptor);
            Assert.Equal(source.IndexOf('?', StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        }
    }

    [Fact]
    public void ResultPropagation_UserDefinedImplicitErrorConversion_ReportsInfoDiagnostic()
    {
        const string source = """
public union Result<T, E> {
    case Ok(value: T)
    case Error(data: E)
}

public extension ResultExtensions<T, E> for Result<T, E> {
    func UnwrapError() -> E {
        return default
    }
}

public class ParserError { }
public class DomainError { }

public extension ErrorConverters for ParserError {
    static func implicit(value: ParserError) -> DomainError {
        return default
    }
}

public class Pipeline {
    static func Parse(text: string) -> Result<int, ParserError> {
        return .Error(default)
    }

    static func Execute(text: string) -> Result<int, DomainError> {
        let value = Pipeline.Parse(text)?
        return .Ok(value)
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();

        var conversionDiagnostic = Assert.Single(
            diagnostics.Where(diagnostic => diagnostic.Descriptor == CompilerDiagnostics.ResultPropagationImplicitErrorConversion));
        Assert.Equal(DiagnosticSeverity.Info, conversionDiagnostic.Severity);
        Assert.Contains("ParserError", conversionDiagnostic.GetMessage(), StringComparison.Ordinal);
        Assert.Contains("DomainError", conversionDiagnostic.GetMessage(), StringComparison.Ordinal);
    }

    [Fact]
    public void ResultPropagation_IdentityErrorType_DoesNotReportInfoDiagnostic()
    {
        const string source = """
public union Result<T, E> {
    case Ok(value: T)
    case Error(data: E)
}

public extension ResultExtensions<T, E> for Result<T, E> {
    func UnwrapError() -> E {
        return default
    }
}

public class ParserError { }

public class Pipeline {
    static func Parse(text: string) -> Result<int, ParserError> {
        return .Error(default)
    }

    static func Execute(text: string) -> Result<int, ParserError> {
        let value = Pipeline.Parse(text)?
        return .Ok(value)
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();

        Assert.DoesNotContain(
            diagnostics,
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.ResultPropagationImplicitErrorConversion);
    }

    [Fact]
    public void CarrierConditionalAccess_UserDefinedImplicitErrorConversion_ReportsInfoDiagnostic()
    {
        const string source = """
public union Result<T, E> {
    case Ok(value: T)
    case Error(data: E)
}

public class ParserError { }
public class DomainError { }

public extension ErrorConverters for ParserError {
    static func implicit(value: ParserError) -> DomainError {
        return default
    }
}

public class Pipeline {
    static func Parse(text: string) -> Result<int, ParserError> {
        return .Error(default)
    }

    static func Execute(text: string) -> Result<string, DomainError> {
        return Parse(text)?.ToString()
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(
            diagnostics,
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType);

        var conversionDiagnostic = Assert.Single(
            diagnostics.Where(diagnostic => diagnostic.Descriptor == CompilerDiagnostics.ResultPropagationImplicitErrorConversion));
        Assert.Equal(DiagnosticSeverity.Info, conversionDiagnostic.Severity);
        Assert.Contains("ParserError", conversionDiagnostic.GetMessage(), StringComparison.Ordinal);
        Assert.Contains("DomainError", conversionDiagnostic.GetMessage(), StringComparison.Ordinal);
    }

    [Fact]
    public void CarrierConditionalAccess_IdentityErrorType_DoesNotReportInfoDiagnostic()
    {
        const string source = """
public union Result<T, E> {
    case Ok(value: T)
    case Error(data: E)
}

public class ParserError { }

public class Pipeline {
    static func Parse(text: string) -> Result<int, ParserError> {
        return .Error(default)
    }

    static func Execute(text: string) -> Result<string, ParserError> {
        return Parse(text)?.ToString()
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();

        Assert.DoesNotContain(
            diagnostics,
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.ResultPropagationImplicitErrorConversion);
    }
}
