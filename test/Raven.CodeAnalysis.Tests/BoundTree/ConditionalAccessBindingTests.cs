using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ConditionalAccessBindingTests
{
    [Theory]
    [InlineData("Ok")]
    [InlineData("Ok`2")]
    [InlineData("Result_Ok`2")]
    [InlineData("ResultOk`2")]
    public void ExtractionRequiresExactCaseAndUsableInstanceMethod(string metadataName)
    {
        var carrier = Named("A", "Result");
        var expected = Variant(metadataName);
        var selected = Extractor(expected);
        Set(carrier, "GetMembers", ImmutableArray.Create<Symbol>(
            Extractor(Variant("Okay")), Extractor(expected, isStatic: true),
            Extractor(expected, kind: RefKind.None), selected));
        ((IdentityProxy)(object)carrier).ReadOnce.Add("GetMembers");

        var match = ConditionalAccessBinding.FindCase(carrier, "Ok");

        Assert.Same(expected, match.Type);
        Assert.Same(selected, match.Extractor);
    }

    [Theory]
    [InlineData("Optional", "Some", "None", false)]
    [InlineData("Result", "Ok", "Failure", false)]
    [InlineData("Result", "Ok", "Error", false)]
    [InlineData("Optional", "Some", "None", true)]
    [InlineData("Result", "Ok", "Failure", true)]
    public void MemberAccessExtractsFromReceiverAndReturnsExpectedCarrier(string name, string success, string failure, bool compose)
    {
        var host = new Services();
        var input = Named("A", "Input");
        Set(input, "get_IsNullable", false);
        var error = Named("A", "Error");
        var carrier = Make<UnionSymbol>(SymbolKind.Type, name, TypeKind.Class);
        var optional = name == "Optional";
        Set(carrier, "get_Arity", optional ? 1 : 2);
        Set(carrier, "get_IsUnion", true);
        Set(carrier, "get_IsNullable", false);
        Set(carrier, "get_TypeArguments", optional ? ImmutableArray.Create<TypeSymbol>(input) : ImmutableArray.Create<TypeSymbol>(input, error));
        var read = Extractor(Variant(success));
        var readError = Extractor(Variant(failure));
        Members(carrier, read, readError);
        var mapped = Named("A", name);
        if (compose)
        {
            Set(mapped, "get_OriginalDefinition", carrier);
            Set(mapped, "get_Arity", optional ? 1 : 2);
            Set(mapped, "get_TypeArguments", optional ? ImmutableArray.Create(host.Output) : ImmutableArray.Create(host.Output, error));
            host.Output = mapped;
        }
        var mappedSuccess = Variant(success);
        var mappedFailure = Variant(failure);
        Members(mapped, Extractor(mappedSuccess), Extractor(mappedFailure));
        Set(carrier, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.False(compose);
            var types = Assert.IsType<TypeSymbol[]>(Assert.Single(args!));
            Assert.Equal(optional ? 1 : 2, types.Length);
            Assert.Same(host.Output, types[0]);
            if (!optional)
                Assert.Same(error, types[1]);
            return mapped;
        }));

        var receiver = new BoundTypeExpression(carrier);
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundCarrierConditionalAccessExpression>(
            ConditionalAccessBinding.Bind(host, diagnostics, Syntax(), receiver));

        Assert.True(diagnostics.IsEmpty);
        Assert.Same(input, ConditionalAccessBinding.LookupType(carrier));
        Assert.Same(receiver, result.Receiver);
        Assert.Same(input, result.PayloadType);
        Assert.Same(mapped, result.Type);
        Assert.Same(host.Output, result.WhenPresent.Type);
        Assert.Same(result.PayloadLocal, Assert.IsType<BoundLocalAccess>(host.Receiver).Local);
        Assert.Same(read, optional ? result.OptionTryGetValueMethod : result.ResultTryGetValueForOkCaseMethod);
        Assert.Same(mappedSuccess, optional ? result.OptionSomeCaseType : result.ResultOkCaseType);
        Assert.Same(mappedFailure, optional ? result.OptionNoneCaseType : result.ResultErrorCaseType);
        if (!optional)
            Assert.Same(readError, result.ResultTryGetValueForErrorCaseMethod);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MixedErrorsSelectSharedOrNestedResult(bool hasCommonError)
    {
        var common = hasCommonError ? Named("A", "Diagnostic") : null;
        var host = new Services { CommonError = common };
        var input = Named("A", "Input");
        Set(input, "get_IsNullable", false);
        var left = Named("A", "Left");
        var right = Named("A", "Right");
        var carrier = Make<UnionSymbol>(SymbolKind.Type, "Result", TypeKind.Class);
        Set(carrier, "get_Arity", 2);
        Set(carrier, "get_IsUnion", true);
        Set(carrier, "get_IsNullable", false);
        Set(carrier, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(input, left));
        Members(carrier, Extractor(Variant("Ok")), Extractor(Variant("Error")));
        var output = host.Output;
        var member = Named("A", "Result");
        Set(member, "get_OriginalDefinition", carrier);
        Set(member, "get_Arity", 2);
        Set(member, "get_TypeArguments", ImmutableArray.Create(output, right));
        host.Output = member;
        var mapped = Named("A", "Result");
        Members(mapped, Extractor(Variant("Ok")), Extractor(Variant("Error")));
        Set(carrier, "Construct", (Func<object?[]?, object?>)(args =>
        {
            var types = Assert.IsType<TypeSymbol[]>(Assert.Single(args!));
            Assert.Same(hasCommonError ? output : member, types[0]);
            Assert.Same(common ?? left, types[1]);
            return mapped;
        }));

        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundCarrierConditionalAccessExpression>(
            ConditionalAccessBinding.Bind(host, diagnostics, Syntax(), new BoundTypeExpression(carrier)));

        Assert.True(diagnostics.IsEmpty);
        Assert.Same(mapped, result.Type);
        Assert.Same(member, result.WhenPresent.Type);
    }

    [Fact]
    public void ReferenceReceiverUsesPlaceholderAndKeepsAlreadyNullableResult()
    {
        var host = new Services();
        Set(host.Output, "get_IsNullable", true);
        var input = Named("A", "Input");
        Set(input, "get_IsNullable", false);
        Set(input, "get_IsReferenceType", true);
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundConditionalAccessExpression>(
            ConditionalAccessBinding.Bind(host, diagnostics, Syntax(), new BoundTypeExpression(input)));

        Assert.True(diagnostics.IsEmpty);
        Assert.Same(input, Assert.IsType<BoundConditionalReceiverExpression>(host.Receiver).Type);
        Assert.Same(host.Output, result.Type);
    }

    private static ConditionalAccessExpressionSyntax Syntax() =>
        SyntaxTree.ParseText("let y = x?.Member").GetRoot().DescendantNodes().OfType<ConditionalAccessExpressionSyntax>().Single();

    private static NamedTypeSymbol Variant(string name)
    {
        var variant = Named("A", name);
        Set(variant, "get_IsNullable", false);
        Set(variant, "GetMembers", ImmutableArray<Symbol>.Empty);
        Set(variant, "get_Constructors", ImmutableArray<MethodSymbol>.Empty);
        return variant;
    }

    private static void Members(NamedTypeSymbol carrier, MethodSymbol success, MethodSymbol failure)
    {
        Set(carrier, "GetMembers", (Func<object?[]?, object?>)(args => (string)args![0]! == "TryGetValue"
            ? ImmutableArray.Create<Symbol>(success, failure) : ImmutableArray<Symbol>.Empty));
        Set(carrier, "get_Constructors", ImmutableArray<MethodSymbol>.Empty);
        Set(carrier, "GetTypeMembers", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(carrier, "get_Variants", ImmutableArray<TypeSymbol>.Empty);
        if (carrier is not UnionSymbol)
            Set(carrier, "get_IsUnion", false);
    }

    private static MethodSymbol Extractor(NamedTypeSymbol variant, bool isStatic = false, RefKind kind = RefKind.Out)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "TryGetValue");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        var boolean = Named("A", "Boolean");
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        Set(parameter, "get_Type", variant);
        Set(parameter, "get_RefKind", kind);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        Set(method, "get_ReturnType", boolean);
        Set(method, "get_IsStatic", isStatic);
        return method;
    }

    private sealed class Services : ConditionalAccessServices
    {
        public Services() => Set(Output, "get_IsNullable", false);

        public TypeSymbol Output { get; set; } = Named("A", "Output");
        public BoundExpression? Receiver { get; private set; }
        public TypeSymbol ErrorType => throw new InvalidOperationException();
        public TypeSymbol UnitType => throw new InvalidOperationException();
        public NamedTypeSymbol? CommonError { get; init; }
        public NamedTypeSymbol? CommonResultError(NamedTypeSymbol carrier, TypeSymbol left, TypeSymbol right) => CommonError;
        public NamedTypeSymbol? EnclosingCarrier => throw new InvalidOperationException();
        public PropagationInfo? Resolve(NamedTypeSymbol carrier) => null;
        public Conversion Classify(TypeSymbol source, TypeSymbol target) => throw new InvalidOperationException();
        public BoundExpression UnwrapFailure() => throw new InvalidOperationException();
        public BoundExpression EventReceiver(EventSymbol symbol, BoundMemberAccessExpression access, ExpressionSyntax syntax)
            => throw new InvalidOperationException();

        public LocalSymbol Temp(string name, TypeSymbol type, SyntaxNode syntax)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            return local;
        }

        public BoundExpression BindContinuation(ExpressionSyntax syntax, BoundExpression receiver, TypeSymbol? lookup)
        {
            Assert.Null(Receiver);
            Assert.Same(lookup, receiver.Type);
            Receiver = receiver;
            return new BoundTypeExpression(Output);
        }
    }
}
