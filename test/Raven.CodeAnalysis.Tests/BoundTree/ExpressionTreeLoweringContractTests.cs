using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Macros;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ExpressionTreeLoweringContractTests
{
    private sealed class Runtime : ExpressionTreeLoweringServices
    {
        public NamedTypeSymbol Expression { get; } = Named("Core", "Expression");
        public NamedTypeSymbol Parameter { get; } = Named("Core", "ParameterExpression");
        public NamedTypeSymbol Callback { get; } = Named("Core", "Callback");
        public NamedTypeSymbol Target { get; } = Named("Core", "Tree");
        public NamedTypeSymbol Number { get; } = Named("Core", "Int32");
        public NamedTypeSymbol Box { get; } = Named("Core", "Object");
        public NamedTypeSymbol Type { get; } = Named("Core", "Type");
        public NamedTypeSymbol Text { get; } = Named("Core", "String");
        public NamedTypeSymbol Array { get; } = Named("Core", "Array");
        public Dictionary<string, ImmutableArray<Symbol>> Factories { get; } = [];
        public List<string> Lookups { get; } = [];
        public List<LocalSymbol> Locals { get; } = [];
        public int Boxes { get; private set; }

        public Runtime()
        {
            Set(Number, "get_SpecialType", SpecialType.System_Int32);
            Set(Expression, "GetMembers", (Func<object?[]?, object?>)(args =>
            {
                var name = (string)args![0]!;
                Lookups.Add(name);
                return Factories.GetValueOrDefault(name, ImmutableArray<Symbol>.Empty);
            }));
            Add("Parameter", Parameter, Type, Text);
            Add("Constant", Expression, Box, Type);
            Add("Lambda", Target, Expression, Array);
        }

        public MethodSymbol Add(string name, NamedTypeSymbol result, params TypeSymbol[] types)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_IsStatic", true);
            Set(method, "get_IsGenericMethod", name == "Lambda");
            Set(method, "get_Parameters", types.Select(type => Argument("arg", type)).ToImmutableArray());
            Set(method, "get_ReturnType", result);
            Set(result, "get_IsValueType", false);
            Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
            if (name == "Lambda")
            {
                Set(method, "get_TypeParameters", ImmutableArray.Create(MetadataParameter()));
                Set(method, "Construct", (Func<object?[]?, object?>)(args =>
                {
                    Assert.Same(Callback, Assert.Single((TypeSymbol[])args![0]!));
                    return method;
                }));
            }
            Factories[name] = [method];
            return method;
        }

        private static TypeParameterSymbol MetadataParameter() => Make<TypeParameterSymbol>(SymbolKind.Type, "TDelegate");

        public LocalSymbol ParameterLocal(string name, TypeSymbol type)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            Locals.Add(local);
            return local;
        }

        public TypeSymbol ArrayOf(TypeSymbol element) => Array;

        public Conversion Classify(TypeSymbol source, TypeSymbol target)
        {
            if (ReferenceEquals(source, target))
                return new Conversion(isIdentity: true);
            if (ReferenceEquals(source, Parameter) && ReferenceEquals(target, Expression))
                return new Conversion(isReference: true);
            if (!ReferenceEquals(source, Number) || !ReferenceEquals(target, Box))
                return Conversion.None;
            Boxes++;
            return new Conversion(isBoxing: true);
        }

        public BoundExpression? Lower(BoundExpression body, params ParameterSymbol[] parameters)
        {
            var lambda = new BoundFunctionExpression(parameters, Number, body, Make<MethodSymbol>(SymbolKind.Method, "F"),
                Callback, [], []);
            return new ExpressionTreeLowering(this, Expression, Parameter, Type, Text, Number).Lower(lambda, Callback, Target);
        }
    }

    private static ParameterSymbol Argument(string name, TypeSymbol type)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
        Set(parameter, "get_Type", type);
        Set(parameter, "get_MacroRole", MacroParameterRole.None);
        Set(parameter, "get_RefKind", RefKind.None);
        return parameter;
    }

    [Fact]
    public void RepeatedParameterDeclarationDeclinesTheConversionWithoutThrowing()
    {
        var runtime = new Runtime();
        var parameter = Argument("x", runtime.Number);
        Assert.Null(runtime.Lower(new BoundParameterAccess(parameter), parameter, parameter));
        Assert.DoesNotContain("Lambda", runtime.Lookups);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CapturedValuesAreBoxedOnceAndRetainTheirSourceType(bool parameter)
    {
        var runtime = new Runtime();
        BoundExpression value = parameter
            ? new BoundParameterAccess(Argument("outer", runtime.Number))
            : new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, runtime.Number);
        var output = runtime.Lower(value);
        Assert.Same(runtime.Target, output!.Type);
        Assert.Equal(1, runtime.Boxes);
        Assert.Equal(new[] { "Constant", "Lambda" }, runtime.Lookups);
        var result = Assert.IsType<BoundBlockExpression>(output);
        var statement = Assert.IsType<BoundExpressionStatement>(Assert.Single(result.Statements));
        var constructor = Assert.IsType<BoundInvocationExpression>(statement.Expression);
        var constant = Assert.IsType<BoundInvocationExpression>(constructor.Arguments.First());
        Assert.Same(value, Assert.IsType<BoundConversionExpression>(constant.Arguments.First()).Expression);
        Assert.Same(runtime.Number, Assert.IsType<BoundTypeOfExpression>(constant.Arguments.Last()).OperandType);
    }

    [Theory]
    [InlineData((int)(BinaryOperatorKind.Addition | BinaryOperatorKind.Checked), "AddChecked")]
    [InlineData((int)(BinaryOperatorKind.Subtraction | BinaryOperatorKind.Checked), "SubtractChecked")]
    [InlineData((int)(BinaryOperatorKind.Multiplication | BinaryOperatorKind.Checked), "MultiplyChecked")]
    [InlineData((int)BinaryOperatorKind.Addition, "Add")]
    [InlineData((int)BinaryOperatorKind.Subtraction, "Subtract")]
    [InlineData((int)BinaryOperatorKind.LogicalAnd, "AndAlso")]
    [InlineData((int)BinaryOperatorKind.LogicalOr, "OrElse")]
    public void RepeatedParameterUsesOneLocalAndTheSelectedFactory(int kind, string name)
    {
        var runtime = new Runtime();
        runtime.Add(name, runtime.Expression, runtime.Expression, runtime.Expression);
        var parameter = Argument("x", runtime.Number);
        var op = (BoundBinaryOperator)typeof(BoundBinaryOperator).GetConstructors(BindingFlags.Instance | BindingFlags.NonPublic)
            .Single().Invoke([(BinaryOperatorKind)kind, runtime.Number, runtime.Number, runtime.Number, null]);
        var body = new BoundBinaryExpression(new BoundParameterAccess(parameter), op, new BoundParameterAccess(parameter));
        var tree = Assert.IsType<BoundBlockExpression>(runtime.Lower(body, parameter));
        Assert.Same(runtime.Target, tree.Type);
        Assert.Single(runtime.Locals);
        Assert.Equal(new[] { "Parameter", name, "Lambda" }, runtime.Lookups);
    }

    [Fact]
    public void MissingOrInstanceFactoriesCannotConstructAnExpressionTree()
    {
        var runtime = new Runtime();
        var value = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, runtime.Number);
        Set(runtime.Factories["Constant"][0], "get_IsStatic", false);
        Assert.Null(runtime.Lower(value));
        runtime.Factories.Remove("Constant");
        Assert.Null(runtime.Lower(value));
        Assert.Equal(new[] { "Constant", "Constant" }, runtime.Lookups);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NumericConversionSelectsTheCheckedFactoryOnlyWhenRequested(bool check)
    {
        var runtime = new Runtime();
        var name = check ? "ConvertChecked" : "Convert";
        runtime.Add(name, runtime.Expression, runtime.Expression, runtime.Type);
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, runtime.Number);
        var conversion = new BoundConversionExpression(literal, runtime.Number, new Conversion(isNumeric: true), false, check);
        Assert.Same(runtime.Target, runtime.Lower(conversion)!.Type);
        Assert.Equal(new[] { "Constant", name, "Lambda" }, runtime.Lookups);
    }
}
