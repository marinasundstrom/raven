using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class RuntimeCompilationTests
{
    [Fact]
    public void NullExpressionIsRejectedBeforeCompilation()
    {
        Assert.Throws<ArgumentNullException>("expression", () => RavenCompiler.Compile<Func<int>>(null!));
    }

    [Fact]
    public void ArrayArgumentAndExplicitReferencesReachDelegate()
    {
        var expression = SyntaxFactory.ParseExpression("values => values[0]");
        var first = RavenCompiler.Compile<Func<int[], int>>(expression,
            [MetadataReference.CreateFromFile(typeof(int).Assembly.Location)]);
        Assert.Equal(42, first([42, 17]));
    }

    [Fact]
    public void NestedTypeKeepsGenericArgumentsOnItsDeclaringType()
    {
        var expression = SyntaxFactory.ParseExpression("value => value");
        var identity = RavenCompiler.Compile<Func<List<int>.Enumerator, List<int>.Enumerator>>(expression);
        var iterator = identity(new List<int> { 42 }.GetEnumerator());
        Assert.True(iterator.MoveNext());
        Assert.Equal(42, iterator.Current);
    }

    [Fact]
    public void FailedCompilationIncludesErrorDescriptions()
    {
        var expression = SyntaxFactory.ParseExpression("value => missingName");
        var failure = Assert.Throws<RavenCompilationException>(() => RavenCompiler.Compile<Func<int, int>>(expression));
        var errors = failure.Diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        Assert.NotEmpty(errors);
        Assert.Equal("The Raven code could not be compiled." + Environment.NewLine +
            string.Join(Environment.NewLine, errors.Select(d => d.GetDescription())), failure.Message);
    }
}
