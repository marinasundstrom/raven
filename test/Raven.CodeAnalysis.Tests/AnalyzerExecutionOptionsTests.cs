namespace Raven.CodeAnalysis.Tests;

public sealed class AnalyzerExecutionOptionsTests
{
    private sealed class DerivedOptions() : CompilationWithAnalyzersOptions(concurrentAnalysis: false);

    [Fact, Trait("Target", "Shared")]
    public void DefaultsAndNamedArgumentsAreAvailableToConsumers()
    {
        AssertFlags(new(), false, false, true);
        AssertFlags(new DerivedOptions(), false, false, false);
        AssertFlags(new(logAnalyzerExecutionTime: true), false, true, true);
        AssertFlags(new(reportSuppressedDiagnostics: true), true, false, true);
    }

    [Fact, Trait("Target", "Shared")]
    public void CopiesOnlyChangeTheRequestedFlag()
    {
        var original = new CompilationWithAnalyzersOptions(true, true, false);
        AssertFlags(original.WithReportSuppressedDiagnostics(false), false, true, false);
        AssertFlags(original.WithLogAnalyzerExecutionTime(false), true, false, false);
        AssertFlags(original.WithConcurrentAnalysis(true), true, true, true);
        AssertFlags(original, true, true, false);
    }

    [Fact, Trait("Target", "DotNet")]
    public void OptionalParametersAndGetOnlyPropertiesSurviveEmission()
    {
        var type = typeof(CompilationWithAnalyzersOptions);
        var parameters = Assert.Single(type.GetConstructors()).GetParameters();
        Assert.All(parameters, parameter => Assert.True(parameter.IsOptional && parameter.HasDefaultValue));
        Assert.Equal(new object[] { false, false, true }, parameters.Select(parameter => parameter.DefaultValue));
        var properties = type.GetProperties();
        Assert.Equal(3, properties.Length);
        Assert.All(properties, property => Assert.False(property.CanWrite));
    }

    private static void AssertFlags(CompilationWithAnalyzersOptions options, bool report, bool log, bool concurrent)
    {
        Assert.Equal(report, options.ReportSuppressedDiagnostics);
        Assert.Equal(log, options.LogAnalyzerExecutionTime);
        Assert.Equal(concurrent, options.ConcurrentAnalysis);
    }
}
