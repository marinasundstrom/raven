using System.Linq;
using System.Threading.Tasks;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class ClassifyConversionTests : CompilationTestBase
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNetDefaultConversionPolicyUsesCompilationOptions()
    {
        var compilation = Compilation.Create("DefaultPolicy", new CompilationOptions()
            .WithAllowArrayCovariance(false).WithGraphemeChar(true));
        CompilationConversionServices policy = compilation;
        Assert.False(policy.AllowArrayCovariance);
        Assert.True(policy.UseGraphemeChar);
        Assert.False(policy.SupportsFunctionReturnTypeProjection);
        Assert.Null(policy.ErasedValueCarrierMetadataName);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrConversionPolicyUsesRuntimeProjectionAndErasedCarrier()
    {
        var compilation = Compilation.Create("NativePolicy", new CompilationOptions()
            .WithTargetPlatform(TargetPlatform.NeoCLR).WithAllowArrayCovariance(true).WithGraphemeChar(false));
        CompilationConversionServices policy = compilation;
        Assert.True(policy.AllowArrayCovariance);
        Assert.False(policy.UseGraphemeChar);
        Assert.True(policy.SupportsFunctionReturnTypeProjection);
        Assert.Equal("System.Runtime.Value", policy.ErasedValueCarrierMetadataName);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(SpecialType.System_Int64, false)]
    [InlineData(SpecialType.System_Int64, true)]
    [InlineData(SpecialType.System_Object, false)]
    [InlineData(SpecialType.System_Object, true)]
    public void NullableDestinationPreservesExplicitConversion(SpecialType sourceType, bool nullable)
    {
        var compilation = CreateCompilation();
        TypeSymbol source = compilation.GetSpecialType(sourceType);
        if (nullable)
            source = source.GetNullableType();
        var target = compilation.GetSpecialType(SpecialType.System_Int32).GetNullableType();
        var conversion = compilation.ClassifyConversion(source, target);
        Assert.True(conversion.IsExplicit);
        Assert.True(conversion.IsLifted);
        Assert.Equal(sourceType == SpecialType.System_Object, conversion.IsUnboxing);
        Assert.Equal(sourceType == SpecialType.System_Int64, conversion.IsNumeric);
        Assert.False(conversion.IsReference);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void ClassConstrainedParameter_DoesNotConvertToUnrelatedClass()
    {
        var (compilation, tree) = CreateCompilation("""
            open class Root {}
            open class Other {}
            class Probe { static func Keep<T>(value: T) -> T where T: Root => value }
            """);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetDeclaredSymbol(
            tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single()));
        var other = compilation.GetTypeByMetadataName("Other")!;
        Assert.False(compilation.ClassifyConversion(method.Parameters[0].Type, other, includeUserDefined: false).IsImplicit);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    [Trait("Target", "Shared")]
    public void ClassConstrainedParameter_ConvertsToEffectiveBase(bool cast, bool chained)
    {
        var source = $$"""
            open class Root {}
            open class Node : Root {}
            class Probe {
                static func Up<{{(chained ? "T, U" : "T")}}>(value: T) -> Root
                    where T: {{(chained ? "U" : "Node")}} {{(chained ? "where U: Node" : "")}} => {{(cast ? "(Root)value" : "value")}}
            }
            """;
        var (compilation, tree) = CreateCompilation(source);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var declaration = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetDeclaredSymbol(declaration));
        var conversion = compilation.ClassifyConversion(method.Parameters[0].Type, method.ReturnType, includeUserDefined: false);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsReference);
    }

    [Theory]
    [InlineData(SpecialType.System_Int32, SpecialType.System_IntPtr, true)]
    [InlineData(SpecialType.System_UInt32, SpecialType.System_IntPtr, false)]
    [InlineData(SpecialType.System_UInt32, SpecialType.System_UIntPtr, true)]
    [InlineData(SpecialType.System_Int32, SpecialType.System_UIntPtr, false)]
    [InlineData(SpecialType.System_IntPtr, SpecialType.System_Int64, true)]
    [InlineData(SpecialType.System_UIntPtr, SpecialType.System_UInt64, true)]
    [InlineData(SpecialType.System_UIntPtr, SpecialType.System_Int64, false)]
    [InlineData(SpecialType.System_Int64, SpecialType.System_IntPtr, false)]
    [InlineData(SpecialType.System_IntPtr, SpecialType.System_UIntPtr, false)]
    public void NativeIntegralConversionsAreBuiltIn(SpecialType from, SpecialType to, bool implicitConversion)
    {
        var compilation = CreateCompilation();
        var conversion = compilation.ClassifyConversion(compilation.GetSpecialType(from), compilation.GetSpecialType(to), includeUserDefined: false);
        Assert.True(conversion.Exists);
        Assert.True(conversion.IsNumeric);
        Assert.Equal(implicitConversion, conversion.IsImplicit);
    }

    [Fact]
    public void FixedWidthNumericConversions_MatchCSharpRangeRules()
    {
        var compilation = CreateCompilation();
        NumericConversionTests.AssertFixedWidth((from, to) => compilation.ClassifyConversion(
            compilation.GetSpecialType(from), compilation.GetSpecialType(to), includeUserDefined: false));
    }

    [Theory]
    [InlineData(SpecialType.System_Int32)]
    [InlineData(SpecialType.System_String)]
    [InlineData(SpecialType.System_Boolean)]
    public void IdentityConversions_AreImplicitAndIdentity(SpecialType specialType)
    {
        var compilation = CreateCompilation();
        var type = compilation.GetSpecialType(specialType);

        var conversion = compilation.ClassifyConversion(type, type);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsIdentity);
        Assert.False(conversion.IsNumeric);
        Assert.False(conversion.IsReference);
        Assert.False(conversion.IsBoxing);
        Assert.False(conversion.IsUnboxing);
        Assert.False(conversion.IsUserDefined);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("System.Func`1", "", false)]
    [InlineData("System.Func`1", "where T: Root", true)]
    [InlineData("System.Action`1", "", false)]
    [InlineData("System.Action`1", "where T: Root", true)]
    [InlineData("array", "", false)]
    [InlineData("array", "where T: Root", true)]
    public void VarianceRequiresKnownReference(string shape, string constraint, bool expected)
    {
        var (compilation, tree) = CreateCompilation($$"""
            open class Root {}
            class Probe {
                static func Keep<T>(value: T) -> T {{constraint}} => value
            }
            """);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetDeclaredSymbol(
            tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single()));
        var parameter = method.Parameters[0].Type;
        var obj = compilation.GetSpecialType(SpecialType.System_Object);
        var from = shape == "System.Action`1" ? obj : parameter;
        var to = shape == "System.Action`1" ? parameter : obj;
        TypeSymbol Construct(TypeSymbol type) => shape == "array"
            ? compilation.CreateArrayTypeSymbol(type)
            : compilation.GetTypeByMetadataName(shape)!.Construct(type);

        Assert.Equal(expected, compilation.ClassifyConversion(Construct(from), Construct(to)).IsImplicit);
    }

    [Theory]
    [InlineData("System.Func`1", SpecialType.System_String, SpecialType.System_Object, true)]
    [InlineData("System.Func`1", SpecialType.System_Object, SpecialType.System_String, false)]
    [InlineData("System.Action`1", SpecialType.System_Object, SpecialType.System_String, true)]
    [InlineData("System.Action`1", SpecialType.System_String, SpecialType.System_Object, false)]
    [InlineData("System.Func`1", SpecialType.System_Int32, SpecialType.System_Object, false)]
    [InlineData("System.Action`1", SpecialType.System_Object, SpecialType.System_Int32, false)]
    public void DelegateVariance_RequiresReferenceConversion(
        string metadataName, SpecialType sourceArgument, SpecialType targetArgument, bool expected)
    {
        var compilation = CreateCompilation();
        var definition = Assert.IsAssignableFrom<NamedTypeSymbol>(compilation.GetTypeByMetadataName(metadataName));
        var source = definition.Construct(compilation.GetSpecialType(sourceArgument));
        var target = definition.Construct(compilation.GetSpecialType(targetArgument));

        var conversion = compilation.ClassifyConversion(source, target);

        Assert.Equal(expected, conversion.Exists && conversion.IsImplicit);
        if (expected)
            Assert.True(conversion.IsReference);
    }

    [Theory]
    [InlineData(false, true)]
    [InlineData(true, false)]
    public void DelegateCovariance_AllowsNullableReturnWideningOnly(bool reverse, bool expected)
    {
        var compilation = CreateCompilation();
        var definition = Assert.IsAssignableFrom<NamedTypeSymbol>(compilation.GetTypeByMetadataName("System.Func`1"));
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var nonNullable = definition.Construct(text);
        var nullable = definition.Construct(text.GetNullableType());

        var conversion = reverse
            ? compilation.ClassifyConversion(nullable, nonNullable)
            : compilation.ClassifyConversion(nonNullable, nullable);

        Assert.Equal(expected, conversion.Exists && conversion.IsImplicit);
    }

    [Fact]
    public void Null_ConvertsToNullableReference()
    {
        var compilation = CreateCompilation();
        var stringType = compilation.GetSpecialType(SpecialType.System_String);
        var nullableString = stringType.GetNullableType();

        var conversion = compilation.ClassifyConversion(compilation.NullTypeSymbol, nullableString);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsReference);
        Assert.False(conversion.IsIdentity);
    }

    [Fact]
    public void ValueType_LiftsToNullableImplicitly()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var nullableInt = intType.GetNullableType();

        var conversion = compilation.ClassifyConversion(intType, nullableInt);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.False(conversion.IsIdentity);
        Assert.False(conversion.IsReference);
        Assert.False(conversion.IsBoxing);
    }

    [Fact]
    public void NullableValueType_ToUnderlying_IsExplicit()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var nullableInt = intType.GetNullableType();

        var conversion = compilation.ClassifyConversion(nullableInt, intType);

        Assert.True(conversion.Exists);
        Assert.False(conversion.IsImplicit);
        Assert.True(conversion.IsIdentity);
        Assert.True(conversion.IsLifted);
    }

    [Fact]
    public void NullableValueType_ToNullableDestination_IsLiftedNumericConversion()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var longType = compilation.GetSpecialType(SpecialType.System_Int64);
        var nullableInt = intType.GetNullableType();
        var nullableLong = longType.GetNullableType();

        var conversion = compilation.ClassifyConversion(nullableInt, nullableLong);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsNumeric);
        Assert.True(conversion.IsLifted);
        Assert.False(conversion.IsIdentity);
    }

    [Fact]
    public void NullableValueType_ToNullableReference_DoesNotConvert()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var stringType = compilation.GetSpecialType(SpecialType.System_String);
        var nullableInt = intType.GetNullableType();
        var nullableString = stringType.GetNullableType();

        var conversion = compilation.ClassifyConversion(nullableInt, nullableString);

        Assert.False(conversion.Exists);
    }

    [Fact]
    public void ArrayElementNullability_DoesNotChangeRuntimeConversionIdentity()
    {
        var compilation = CreateCompilation();
        var objectType = compilation.GetSpecialType(SpecialType.System_Object);
        var source = compilation.CreateArrayTypeSymbol(objectType);
        var destination = compilation.CreateArrayTypeSymbol(objectType.GetNullableType());

        var conversion = compilation.ClassifyConversion(source, destination);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
    }

    [Fact]
    public void ArrayValueElements_DoNotUseElementNumericConversions()
    {
        var compilation = CreateCompilation();
        var source = compilation.CreateArrayTypeSymbol(compilation.GetSpecialType(SpecialType.System_Int32));
        var destination = compilation.CreateArrayTypeSymbol(compilation.GetSpecialType(SpecialType.System_Int64));

        var conversion = compilation.ClassifyConversion(source, destination);

        Assert.False(conversion.Exists);
    }

    [Theory]
    [InlineData(SpecialType.System_Int32, SpecialType.System_Int64)]
    [InlineData(SpecialType.System_Int32, SpecialType.System_Double)]
    [InlineData(SpecialType.System_Single, SpecialType.System_Double)]
    public void ImplicitNumericConversions_AreMarkedNumeric(SpecialType sourceSpecialType, SpecialType destinationSpecialType)
    {
        var compilation = CreateCompilation();
        var source = compilation.GetSpecialType(sourceSpecialType);
        var destination = compilation.GetSpecialType(destinationSpecialType);

        var conversion = compilation.ClassifyConversion(source, destination);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsNumeric);
        Assert.False(conversion.IsIdentity);
    }

    [Theory]
    [InlineData(SpecialType.System_Double, SpecialType.System_Int32)]
    [InlineData(SpecialType.System_Int64, SpecialType.System_Int32)]
    public void ExplicitNumericConversions_AreMarkedNumeric(SpecialType sourceSpecialType, SpecialType destinationSpecialType)
    {
        var compilation = CreateCompilation();
        var source = compilation.GetSpecialType(sourceSpecialType);
        var destination = compilation.GetSpecialType(destinationSpecialType);

        var conversion = compilation.ClassifyConversion(source, destination);

        Assert.True(conversion.Exists);
        Assert.False(conversion.IsImplicit);
        Assert.True(conversion.IsNumeric);
    }

    [Theory]
    [InlineData(SpecialType.System_Byte)]
    [InlineData(SpecialType.System_Int32)]
    [InlineData(SpecialType.System_UInt64)]
    [InlineData(SpecialType.System_Char)]
    public void EnumConversions_ToAndFromIntegralTypes_AreExplicitNumeric(SpecialType integralSpecialType)
    {
        const string source = """
enum Status : byte {
    Ready
}
""";

        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics());

        var model = compilation.GetSemanticModel(tree);
        var enumDeclaration = tree.GetRoot().DescendantNodes().OfType<EnumDeclarationSyntax>().Single();
        var enumType = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(enumDeclaration));
        var integralType = compilation.GetSpecialType(integralSpecialType);

        var enumToIntegral = compilation.ClassifyConversion(enumType, integralType);
        Assert.True(enumToIntegral.Exists);
        Assert.False(enumToIntegral.IsImplicit);
        Assert.True(enumToIntegral.IsNumeric);

        var integralToEnum = compilation.ClassifyConversion(integralType, enumType);
        Assert.True(integralToEnum.Exists);
        Assert.False(integralToEnum.IsImplicit);
        Assert.True(integralToEnum.IsNumeric);
    }

    [Fact]
    public void EnumConversions_BetweenEnumTypes_AreExplicitNumeric()
    {
        const string source = """
enum SourceKind : byte {
    A
}

enum DestinationKind : long {
    B
}
""";

        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics());

        var model = compilation.GetSemanticModel(tree);
        var enumTypes = tree.GetRoot()
            .DescendantNodes()
            .OfType<EnumDeclarationSyntax>()
            .Select(declaration => Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration)))
            .ToArray();

        var conversion = compilation.ClassifyConversion(enumTypes[0], enumTypes[1]);

        Assert.True(conversion.Exists);
        Assert.False(conversion.IsImplicit);
        Assert.True(conversion.IsNumeric);
    }

    [Fact]
    public void ReferenceConversion_ToBaseType_IsImplicit()
    {
        var source = """
        open class Animal {}
        class Dog : Animal {}
        """;

        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics());
        var model = compilation.GetSemanticModel(tree);
        var classes = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().ToArray();
        var animal = (NamedTypeSymbol)model.GetDeclaredSymbol(classes[0])!;
        var dog = (NamedTypeSymbol)model.GetDeclaredSymbol(classes[1])!;

        var conversion = compilation.ClassifyConversion(dog, animal);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsReference);
        Assert.False(conversion.IsIdentity);
    }

    [Fact]
    public void ReferenceConversion_ToImplementedInterface_IsImplicit()
    {
        var source = """
import System.*

class Foo : IDisposable {
    init() {}

    func Dispose() -> unit {}
}
""";

        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics());
        var model = compilation.GetSemanticModel(tree);
        var classDeclaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var foo = (NamedTypeSymbol)model.GetDeclaredSymbol(classDeclaration)!;
        var disposable = compilation.GetTypeByMetadataName("System.IDisposable")!;

        var conversion = compilation.ClassifyConversion(foo, disposable);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsReference);
        Assert.False(conversion.IsIdentity);
    }

    [Theory]
    [InlineData(false, false, false, true)]
    [InlineData(false, false, true, true)]
    [InlineData(false, true, true, true)]
    [InlineData(false, true, false, false)]
    [InlineData(true, false, false, true)]
    [InlineData(true, true, false, true)]
    [InlineData(true, true, true, true)]
    [InlineData(true, false, true, false)]
    public void InterfaceVariance_PreservesNullableReferenceDirection(
        bool contravariant, bool fromNullable, bool toNullable, bool expected)
    {
        var compilation = CreateCompilation();
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var root = compilation.GetSpecialType(SpecialType.System_Object);
        TypeSymbol from = contravariant ? root : text;
        TypeSymbol to = contravariant ? text : root;
        if (fromNullable) from = from.GetNullableType();
        if (toNullable) to = to.GetNullableType();
        var definition = (NamedTypeSymbol)compilation.GetTypeByMetadataName(contravariant
            ? "System.Collections.Generic.IComparer`1"
            : "System.Collections.Generic.IEnumerable`1")!;
        var conversion = compilation.ClassifyConversion(definition.Construct(from), definition.Construct(to));
        Assert.Equal(expected, conversion.IsImplicit);
        if (expected) Assert.True(conversion.IsReference);
    }

    [Fact]
    public void ReferenceConversion_HandlesInterfaceCovariance()
    {
        var compilation = CreateCompilation();
        var stringType = compilation.GetSpecialType(SpecialType.System_String);
        var objectType = compilation.GetSpecialType(SpecialType.System_Object);

        var listDefinition = (NamedTypeSymbol)compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        var listOfString = (NamedTypeSymbol)listDefinition.Construct(stringType);
        var enumerableDefinition = (NamedTypeSymbol)compilation.GetTypeByMetadataName("System.Collections.Generic.IEnumerable`1")!;
        var enumerableOfObject = (NamedTypeSymbol)enumerableDefinition.Construct(objectType);

        var conversion = compilation.ClassifyConversion(listOfString, enumerableOfObject);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsReference);
    }

    [Fact]
    public void ReferenceConversion_ArrayToGenericIEnumerable_IsImplicit()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var arrayType = compilation.CreateArrayTypeSymbol(intType);
        var enumerableDefinition = (NamedTypeSymbol)compilation.GetTypeByMetadataName("System.Collections.Generic.IEnumerable`1")!;
        var enumerableOfInt = (NamedTypeSymbol)enumerableDefinition.Construct(intType);

        var conversion = compilation.ClassifyConversion(arrayType, enumerableOfInt);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsReference);
    }

    [Fact]
    public void ReferenceConversion_ArrayToNonGenericIEnumerable_IsImplicit()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var arrayType = compilation.CreateArrayTypeSymbol(intType);
        var enumerableType = compilation.GetSpecialType(SpecialType.System_Collections_IEnumerable);

        var conversion = compilation.ClassifyConversion(arrayType, enumerableType);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsReference);
    }

    [Fact]
    public void ReferenceConversion_FixedArrayToOpenArray_IsImplicit()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var fixedArray = compilation.CreateArrayTypeSymbol(intType, fixedLength: 3);
        var openArray = compilation.CreateArrayTypeSymbol(intType);

        var conversion = compilation.ClassifyConversion(fixedArray, openArray);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsReference);
    }

    [Fact]
    public void ReferenceConversion_OpenArrayToFixedArray_DoesNotExist()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var fixedArray = compilation.CreateArrayTypeSymbol(intType, fixedLength: 3);
        var openArray = compilation.CreateArrayTypeSymbol(intType);

        var conversion = compilation.ClassifyConversion(openArray, fixedArray);

        Assert.False(conversion.Exists);
    }

    [Fact]
    public void ClassifyConversion_IsStableUnderConcurrentAccess()
    {
        var compilation = CreateCompilation();
        var source = compilation.GetSpecialType(SpecialType.System_Int32);
        var destination = compilation.GetSpecialType(SpecialType.System_Int64);
        var results = new Conversion[256];

        Parallel.For(0, results.Length, i =>
        {
            results[i] = compilation.ClassifyConversion(source, destination);
        });

        Assert.All(results, conversion =>
        {
            Assert.True(conversion.Exists);
            Assert.True(conversion.IsImplicit);
            Assert.True(conversion.IsNumeric);
        });
    }

    [Fact]
    public void ReferenceConversion_SourceInterfaceVariance_IsImplicit()
    {
        var source = """
interface Producer<out T> {}

class Widget : Producer<string> {}
""";

        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics());

        var model = compilation.GetSemanticModel(tree);
        var interfaceSyntax = tree.GetRoot().DescendantNodes().OfType<InterfaceDeclarationSyntax>().Single();
        var classSyntax = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();

        var producerDefinition = (NamedTypeSymbol)model.GetDeclaredSymbol(interfaceSyntax)!;
        var widget = (NamedTypeSymbol)model.GetDeclaredSymbol(classSyntax)!;
        var producerOfObject = (NamedTypeSymbol)producerDefinition.Construct(compilation.GetSpecialType(SpecialType.System_Object));

        var conversion = compilation.ClassifyConversion(widget, producerOfObject);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsReference);
    }

    [Fact]
    public void ReferenceConversion_HandlesInterfaceContravariance()
    {
        var source = """
    import System.Collections.Generic.*

class Comparer : IComparer<object>
{
    init() {}

    func Compare(x: object?, y: object?) -> int => 0
}
""";

        var (compilation, tree) = CreateCompilation(source);
        Assert.Empty(compilation.GetDiagnostics());
        var model = compilation.GetSemanticModel(tree);
        var comparerDeclaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var comparer = (NamedTypeSymbol)model.GetDeclaredSymbol(comparerDeclaration)!;
        var comparerDefinition = (NamedTypeSymbol)compilation.GetTypeByMetadataName("System.Collections.Generic.IComparer`1")!;
        var comparerOfString = (NamedTypeSymbol)comparerDefinition.Construct(compilation.GetSpecialType(SpecialType.System_String));

        var conversion = compilation.ClassifyConversion(comparer, comparerOfString);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsReference);
    }

    [Fact]
    public void BoxingConversion_ValueTypeToObject_IsImplicit()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var objectType = compilation.GetSpecialType(SpecialType.System_Object);

        var conversion = compilation.ClassifyConversion(intType, objectType);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsBoxing);
        Assert.False(conversion.IsReference);
        Assert.False(conversion.IsIdentity);
    }

    [Fact]
    public void UnboxingConversion_ObjectToValueType_IsExplicit()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var objectType = compilation.GetSpecialType(SpecialType.System_Object);

        var conversion = compilation.ClassifyConversion(objectType, intType);

        Assert.True(conversion.Exists);
        Assert.False(conversion.IsImplicit);
        Assert.True(conversion.IsUnboxing);
    }

    [Fact]
    public void BoxingConversion_ValueTypeToImplementedInterface_IsImplicit()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var comparableType = compilation.GetTypeByMetadataName("System.IComparable")!;

        var conversion = compilation.ClassifyConversion(intType, comparableType);

        Assert.True(conversion.Exists);
        Assert.True(conversion.IsImplicit);
        Assert.True(conversion.IsBoxing);
        Assert.False(conversion.IsReference);
    }

    [Fact]
    public void UnboxingConversion_InterfaceToImplementingValueType_IsExplicit()
    {
        var compilation = CreateCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var comparableType = compilation.GetTypeByMetadataName("System.IComparable")!;

        var conversion = compilation.ClassifyConversion(comparableType, intType);

        Assert.True(conversion.Exists);
        Assert.False(conversion.IsImplicit);
        Assert.True(conversion.IsUnboxing);
    }

}
