using System.Reflection;

using Raven.CodeAnalysis.Diagnostics;

namespace Raven.CodeAnalysis;

/// <summary>Represents a reference to one or more analyzers.</summary>
public class AnalyzerReference
{
    private readonly Func<IEnumerable<DiagnosticAnalyzer>> _factory;

    /// <summary>Reuse the supplied analyzer instance.</summary>
    public AnalyzerReference(DiagnosticAnalyzer analyzer)
    {
        ArgumentNullException.ThrowIfNull(analyzer);
        _factory = () => [analyzer];
    }

    /// <summary>Create a new analyzer from a concrete type on each request.</summary>
    public AnalyzerReference(Type analyzerType)
    {
        _factory = ExtensionCatalog.FromType<DiagnosticAnalyzer>(analyzerType, nameof(analyzerType));
    }

    /// <summary>Discover analyzer types lazily from the assembly.</summary>
    public AnalyzerReference(Assembly assembly)
    {
        Extensions = new ExtensionCatalog(assembly);
        _factory = Extensions.Create<DiagnosticAnalyzer>;
    }

    internal ExtensionCatalog? Extensions { get; }

    internal IEnumerable<DiagnosticAnalyzer> GetAnalyzers() => _factory();
}
