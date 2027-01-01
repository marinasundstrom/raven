using System.Reflection;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax.InternalSyntax;
using Raven.CodeAnalysis.Text;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

namespace Raven.CompilerParity.Tests;

[Trait("Target", "DotNet")]
public sealed class ImplementationIdentityTests
{
    [Fact]
    public void DotNet_CompilerAssemblyDoesNotReferenceTheOtherImplementation()
    {
        Assert.DoesNotContain(typeof(TextSpan).Assembly.GetReferencedAssemblies(),
            reference => reference.Name is "Raven.CodeAnalysis" or "Raven.CodeAnalysis.Raven");
    }

    [Fact]
    public void DotNet_LoadsTheSelectedImplementation()
    {
        var expected = typeof(ImplementationIdentityTests).Assembly
            .GetCustomAttributes<AssemblyMetadataAttribute>()
            .Single(attribute => attribute.Key == "CompilerImplementationAssembly").Value;
        Assert.Equal(expected, typeof(TextSpan).Assembly.GetName().Name);
        Assert.Same(typeof(TextSpan).Assembly, typeof(TargetFrameworkResolver).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(SymbolDisplayFormat).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Documentation.DocumentationComment).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Documentation.DocumentationTag).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Documentation.DocumentationTagKind).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(LinePosition).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(LinePositionSpan).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(FileLinePositionSpan).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(SourceText).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(TextLine).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(TextLineCollection).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(AnsiColor).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(AnsiExtensions).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(SeekableTextSource).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Lexer).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(LexerFlags).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Syntax.GraphemeLiteralValue).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(ILexer).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(IMacroBodyScanner).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Syntax.SyntaxAnnotation).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(ConditionalDirectiveParser).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(ConditionalDirectiveInfo).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Syntax.ConditionalDirectiveKind).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Syntax.SyntaxFacts).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(ParameterSyntaxUtilities).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(SemanticFacts).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Compilation.IncrementalCompilationPlan).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(IncrementalExecutableOwnerAnalyzer).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(IncrementalBindingStateTransferPolicy).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(DeclarationTable).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(DeclKey).Assembly);
        Assert.True(typeof(DeclKey).IsSealed);
        Assert.Same(typeof(TextSpan).Assembly, typeof(EmitResult).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(SourceDiagnosticSuppressionMap).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Metadata.DotNetInterfaceMetadata).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Metadata.DotNetMetadataSession).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Metadata.DotNetMetadataInputSnapshot).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Metadata.DotNetMetadataReferenceSet).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(Raven.CodeAnalysis.Metadata.DotNetMetadataContextFactory).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(DiagnosticSeverity).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(DiagnosticDescriptor).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(DiagnosticInfo).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(LocalizableString).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(LocalizableStringImpl).Assembly);
        Assert.Same(typeof(TextSpan).Assembly, typeof(LocalizableResourceString).Assembly);
        Assert.True(typeof(LocalizableString).IsAbstract);
        Assert.False(typeof(LocalizableStringImpl).IsSealed);
        Assert.False(typeof(DiagnosticDescriptor).IsSealed);
        Assert.True(typeof(SeekableTextSource).IsSealed);
        Assert.False(typeof(SeekableTextSource).IsAbstract);
        Assert.Empty(typeof(SeekableTextSource).GetFields(
            BindingFlags.Public | BindingFlags.Instance | BindingFlags.Static | BindingFlags.DeclaredOnly));
    }
}
