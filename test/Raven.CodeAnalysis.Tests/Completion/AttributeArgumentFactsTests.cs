using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public class AttributeArgumentFactsTests
{
    [Fact]
    public void PositionSkipsNamedArgumentsAndRejectsNestedArguments()
    {
        var tree = SyntaxTree.ParseText("[Choice(42, Label: \"test\", Other(1))]\nclass Host {}");
        var attribute = tree.GetRoot().DescendantNodes().OfType<AttributeSyntax>().Single();
        var arguments = attribute.ArgumentList!.Arguments;
        Assert.Equal(0, AttributeArgumentTargets.GetPosition(attribute, arguments[0]));
        Assert.Equal(-1, AttributeArgumentTargets.GetPosition(attribute, arguments[1]));
        Assert.Equal(1, AttributeArgumentTargets.GetPosition(attribute, arguments[2]));
        var otherTree = SyntaxTree.ParseText(tree.GetText().ToString());
        var unrelated = otherTree.GetRoot().DescendantNodes().OfType<ArgumentSyntax>().First();
        Assert.Equal(-1, AttributeArgumentTargets.GetPosition(attribute, unrelated));
        var nested = arguments[2].DescendantNodes().OfType<ArgumentSyntax>().Single();
        Assert.Equal(-1, AttributeArgumentTargets.GetPosition(attribute, nested));
    }

    [Theory]
    [InlineData("System.String", "System.DayOfWeek", null, "DayOfWeek")]
    [InlineData("System.DayOfWeek", "System.String", null, "DayOfWeek")]
    [InlineData("System.DayOfWeek", "System.DayOfWeek", "DayOfWeek", "DayOfWeek")]
    [InlineData("System.DayOfWeek", "System.AttributeTargets", null, null)]
    [InlineData("System.String", "System.String", "String", null)]
    [InlineData("System.String", "System.Int32", null, null)]
    public void ResolvesGeneralAndEnumTargetsInOnePass(string first, string second, string? target, string? enumTarget)
    {
        var compilation = Compilation.Create("test", [SyntaxTree.ParseText("")],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var type = Named("Core", "Example.ChoiceAttribute");
        var initializer = Make<MethodSymbol>(SymbolKind.Method, ".cctor");
        Set(initializer, "get_IsStatic", true);
        Set(type, "get_Constructors", ImmutableArray.Create(initializer, Constructor(), Constructor(first), Constructor(second)));
        ((IdentityProxy)(object)type).ReadOnce.Add("get_Constructors");

        Assert.Equal(default, AttributeArgumentTargets.Resolve(type, -1));
        var targets = AttributeArgumentTargets.Resolve(type, 0);
        Assert.Equal(target, targets.Target?.Name);
        Assert.Equal(enumTarget, targets.EnumTarget?.Name);

        MethodSymbol Constructor(string? name = null)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
            Set(method, "get_IsStatic", false);
            var parameters = ImmutableArray<ParameterSymbol>.Empty;
            if (name is not null)
            {
                var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
                Set(parameter, "get_Type", compilation.GetTypeByMetadataName(name)!);
                parameters = ImmutableArray.Create(parameter);
            }
            Set(method, "get_Parameters", parameters);
            ((IdentityProxy)(object)method).ReadOnce.Add("get_Parameters");
            return method;
        }
    }
}
