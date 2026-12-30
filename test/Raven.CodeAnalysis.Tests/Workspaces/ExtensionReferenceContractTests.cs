using System.Reflection;

using Raven.CodeAnalysis.Diagnostics;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ExtensionReferenceContractTests
{
    private sealed class TestAssembly(bool partial, params Type[] types) : Assembly
    {
        public int Scans;

        public override Type[] GetTypes()
        {
            Interlocked.Increment(ref Scans);
            if (partial)
                throw new ReflectionTypeLoadException([.. types, null!], [new TypeLoadException()]);
            return types;
        }
    }

    public class Analyzer : DiagnosticAnalyzer
    {
        public override void Initialize(AnalysisContext context) { }
    }

    public sealed class OtherAnalyzer : Analyzer { }
    public sealed class GenericAnalyzer<T> : Analyzer { }
    public abstract class AbstractAnalyzer : Analyzer { }

    public class Generator : ISourceGenerator
    {
        public void Initialize(GeneratorInitializationContext context) { }
        public void Execute(GeneratorExecutionContext context) { }
    }

    public sealed class OtherGenerator : Generator { }
    public sealed class GenericGenerator<T> : Generator { }
    public abstract class AbstractGenerator : Generator { }
    public sealed class NoDefaultConstructor : Generator
    {
        public NoDefaultConstructor(int value) { }
    }

    [Fact]
    public void AssemblyRolesShareOneScanAndActivateSeparately()
    {
        var assembly = new TestAssembly(true, typeof(Generator), typeof(Analyzer));
        var reference = new AnalyzerReference(assembly);
        Assert.IsType<Analyzer>(Assert.Single(reference.GetAnalyzers()));
        Assert.IsType<Generator>(Assert.Single(reference.Extensions!.Create<ISourceGenerator>()));
        Assert.Equal(1, assembly.Scans);
        Assert.Null(new AnalyzerReference(new Analyzer()).Extensions);
        Assert.Null(new AnalyzerReference(typeof(Analyzer)).Extensions);
    }

    [Fact]
    public void InstancesKeepTheirIdentity()
    {
        var analyzer = new Analyzer();
        var generator = new Generator();
        var analyzers = new AnalyzerReference(analyzer);
        var generators = new GeneratorReference(generator);
        Assert.Same(analyzer, Assert.Single(analyzers.GetAnalyzers()));
        Assert.Same(generator, Assert.Single(generators.GetGenerators()));
    }

    [Fact]
    public void TypesCreateNewInstances()
    {
        var analyzers = new AnalyzerReference(typeof(Analyzer));
        var generators = new GeneratorReference(typeof(GenericGenerator<int>));
        Assert.NotSame(Assert.Single(analyzers.GetAnalyzers()), Assert.Single(analyzers.GetAnalyzers()));
        Assert.NotSame(Assert.Single(generators.GetGenerators()), Assert.Single(generators.GetGenerators()));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GeneratorDiscoveryIsLazyAndOrdered(bool partial)
    {
        var assembly = new TestAssembly(partial, typeof(OtherGenerator), typeof(Analyzer), typeof(AbstractGenerator),
            typeof(Generator), typeof(NoDefaultConstructor), typeof(GenericGenerator<>));
        var reference = new GeneratorReference(assembly);
        Assert.Equal(0, assembly.Scans);
        var first = reference.GetGenerators().ToArray();
        Assert.Collection(first, g => Assert.IsType<Generator>(g), g => Assert.IsType<OtherGenerator>(g));
        Assert.NotSame(first[0], reference.GetGenerators().First());
        Assert.Equal(1, assembly.Scans);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AnalyzerDiscoveryIsLazyAndOrdered(bool partial)
    {
        var assembly = new TestAssembly(partial, typeof(OtherAnalyzer), typeof(Generator), typeof(AbstractAnalyzer),
            typeof(Analyzer), typeof(GenericAnalyzer<>));
        var reference = new AnalyzerReference(assembly);
        Assert.Equal(0, assembly.Scans);
        var first = reference.GetAnalyzers().ToArray();
        Assert.Collection(first, a => Assert.IsType<Analyzer>(a), a => Assert.IsType<OtherAnalyzer>(a));
        Assert.NotSame(first[0], reference.GetAnalyzers().First());
        Assert.Equal(1, assembly.Scans);
    }

    [Theory]
    [InlineData(typeof(string))]
    [InlineData(typeof(AbstractGenerator))]
    [InlineData(typeof(GenericGenerator<>))]
    [InlineData(typeof(NoDefaultConstructor))]
    public void RejectsUnusableGeneratorTypes(Type type) =>
        Assert.Throws<ArgumentException>("generatorType", () => new GeneratorReference(type));

    [Theory]
    [InlineData(typeof(string))]
    [InlineData(typeof(AbstractAnalyzer))]
    [InlineData(typeof(GenericAnalyzer<>))]
    public void RejectsUnusableAnalyzerTypes(Type type) =>
        Assert.Throws<ArgumentException>("analyzerType", () => new AnalyzerReference(type));

    [Fact]
    public void RejectsNullInputs()
    {
        Assert.Throws<ArgumentNullException>("generator", () => new GeneratorReference((ISourceGenerator)null!));
        Assert.Throws<ArgumentNullException>("analyzer", () => new AnalyzerReference((DiagnosticAnalyzer)null!));
        Assert.Throws<ArgumentNullException>("assembly", () => new GeneratorReference((Assembly)null!));
        Assert.Throws<ArgumentNullException>("assembly", () => new AnalyzerReference((Assembly)null!));
        Assert.Throws<ArgumentNullException>("generatorType", () => new GeneratorReference((Type)null!));
        Assert.Throws<ArgumentNullException>("analyzerType", () => new AnalyzerReference((Type)null!));
    }
}
