using Raven.CodeAnalysis.Diagnostics;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "Shared")]
public sealed class BuiltInProviderTests
{
    [Fact]
    public void DefaultCodeFixesPreserveRegistrationOrderAndSupportBatchEdits()
    {
        var providers = BuiltInCodeFixProviders.CreateDefault();
        Type[] expected =
        [
            typeof(ImplementInterfaceMembersCodeFixProvider),
            typeof(MissingReturnTypeAnnotationCodeFixProvider),
            typeof(VarCanBeLetCodeFixProvider),
            typeof(MemberCanBePrivateCodeFixProvider),
            typeof(MemberCanBeStaticCodeFixProvider),
            typeof(UnusedPropertyCodeFixProvider),
            typeof(PreferOptionOverNullableCodeFixProvider),
            typeof(PreferDuLinqExtensionsCodeFixProvider),
            typeof(PreferIsNullOverEqualityCodeFixProvider),
            typeof(ConversionCastCodeFixProvider),
            typeof(MatchExhaustivenessCodeFixProvider),
            typeof(RemoveRedundantImportCodeFixProvider),
            typeof(PragmaWarningSuppressionCodeFixProvider),
        ];

        Assert.Equal(expected, providers.Select(provider => provider.GetType()));
        Assert.All(providers, provider =>
        {
            Assert.NotEmpty(provider.FixableDiagnosticIds);
            Assert.Same(WellKnownFixAllProviders.BatchFixer, provider.GetFixAllProvider());
        });
    }
}
