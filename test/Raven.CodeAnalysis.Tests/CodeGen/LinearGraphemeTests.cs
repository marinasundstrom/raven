using System.Collections.Immutable;
using System.Text;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearGraphemeTests
{
    [Fact]
    public void TextPreservesLiteralPayloadWithoutNormalization()
    {
        Assert.Equal("A", LinearGrapheme.Text('A'));
        Assert.Equal("🌍", LinearGrapheme.Text(new Rune(0x1F30D)));
        Assert.Equal("e\u0301", LinearGrapheme.Text(new GraphemeLiteralValue("e\u0301")));
        Assert.Equal("👨‍👩‍👧‍👦", LinearGrapheme.Text(new GraphemeLiteralValue("👨‍👩‍👧‍👦")));
        Assert.Null(LinearGrapheme.Text("A"));
        Assert.Null(LinearGrapheme.Text(null));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RuntimeContractRequiresOneMatchingMethod(bool factory)
    {
        var owner = Named("Core", "System.Character");
        var name = factory ? "FromString" : "Equals";
        MethodSymbol Candidate(RefKind kind)
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
            var input = Named("Core", factory ? "System.String" : "System.Character");
            Set(input, "get_SpecialType", factory ? SpecialType.System_String : SpecialType.System_Char);
            Set(parameter, "get_Type", input);
            Set(parameter, "get_RefKind", kind);
            var result = Named("Core", factory ? "System.Character" : "System.Boolean");
            Set(result, "get_SpecialType", factory ? SpecialType.System_Char : SpecialType.System_Boolean);
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_IsStatic", factory);
            Set(method, "get_Arity", 0);
            Set(method, "get_DeclaredAccessibility", Accessibility.Public);
            Set(method, "get_Parameters", ImmutableArray.Create(parameter));
            Set(method, "get_ReturnType", result);
            return method;
        }

        MethodSymbol? Resolve(params Symbol[] candidates)
        {
            Set(owner, "GetMembers", new Func<object?[]?, object?>(args =>
            {
                Assert.Equal(name, Assert.Single(args!));
                return candidates.ToImmutableArray();
            }));
            return factory ? LinearGrapheme.Factory(owner) : LinearGrapheme.Equality(owner);
        }

        var valid = Candidate(RefKind.None);
        var unrelated = Candidate(RefKind.Out);
        Assert.Null(Resolve());
        Assert.Null(Resolve(unrelated));
        Assert.Same(valid, Resolve(unrelated, valid));
        Assert.Null(Resolve(valid, Candidate(RefKind.None)));
    }
}
