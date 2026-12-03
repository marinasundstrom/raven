using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class CallableRecordPolicyTests
{
    [Fact]
    public void RecordCloneAdmissionUsesSourceServicesWithoutCompilation()
    {
        var services = Make<SourceContainerServices>(SymbolKind.Assembly, "Services");
        Set(services, "get_RecordCloneMethodName", "CopyRecord");
        var assembly = new SourceAssemblySymbol(services, "Owner", []);
        var module = new SourceModuleSymbol("Main", assembly, [], [], []);
        var syntax = SyntaxTree.ParseText("record Owner()").GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var root = Named("Core", "System.Object");
        Set(root, "get_SpecialType", SpecialType.System_Object);
        var owner = new SourceNamedTypeSymbol("Owner", root, TypeKind.Class, module.GlobalNamespace, null,
            module.GlobalNamespace, [], [syntax.GetReference()], declaredAccessibility: Accessibility.Public);
        owner.RegisterRecordModifier(true);
        var integer = Named("Core", "System.Int32");
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        var clone = new SourceMethodSymbol("CopyRecord", integer, [], owner, owner, module.GlobalNamespace, [], [],
            declaredAccessibility: Accessibility.Public);
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), [],
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>());
        Assert.True(SourceCallablePlan.TryCreate(clone, out var plan, capabilities, syntax));
        Assert.Same(clone, plan!.Symbol);
        Assert.Same(syntax, plan.Body);
        Set(services, "get_RecordCloneMethodName", "DifferentCopy");
        Assert.False(SourceCallablePlan.TryCreate(clone, out plan, capabilities, syntax));
        Assert.Null(plan);
    }
}
