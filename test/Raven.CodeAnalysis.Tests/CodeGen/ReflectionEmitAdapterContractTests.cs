using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class ReflectionEmitAdapterContractTests
{
    [Fact]
    public void PrimitiveMappingDelegatesEverySupportedTypeAndRejectsUnknownValues()
    {
        var observed = new List<SpecialType>();
        var mapper = new ReflectionEmitTypeMapper(type => { observed.Add(type); return typeof(int); });
        foreach (var primitive in Enum.GetValues<EmissionPrimitiveType>())
        {
            Assert.Same(typeof(int), mapper.Map(primitive));
            var name = primitive == EmissionPrimitiveType.NoResult ? "Void" : primitive.ToString();
            Assert.Equal(Enum.Parse<SpecialType>("System_" + name), observed[^1]);
        }
        var count = observed.Count;
        Assert.Equal("type", Assert.Throws<ArgumentOutOfRangeException>(() => mapper.Map((EmissionPrimitiveType)(-1))).ParamName);
        Assert.Equal(count, observed.Count);
    }

    [Fact]
    public void DeclarationAdaptersPreserveCallerFlagsAndPhysicalSignatures()
    {
        var assembly = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("Adapter" + Guid.NewGuid().ToString("N")), AssemblyBuilderAccess.Run);
        var module = assembly.DefineDynamicModule("Main");
        var typeFlags = TypeAttributes.Public | TypeAttributes.Abstract;
        var owner = new ReflectionEmitTypeDefinitionBuilder(module, typeFlags)
            .DefineType(new SourceTypePlan(Named("Source", "Logical"), "Example", "Physical"));
        var nominal = Named("Source", "Nominal");
        var parameter = Parameter("T", 0);
        var intSymbol = Named("Core", "System.Int32");
        Set(intSymbol, "get_SpecialType", SpecialType.System_Int32);
        Set(intSymbol, "get_IsNullable", false);
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "int[]", TypeKind.Array);
        Set(array, "get_ElementType", intSymbol);
        var flags = MethodAttributes.Public | MethodAttributes.Virtual | MethodAttributes.Abstract;
        var resolved = new List<TypeSymbol>();
        var builder = new ReflectionEmitCallableDefinitionBuilder(owner, flags,
            special => special == SpecialType.System_Int32 ? typeof(int) : throw new Exception(special.ToString()),
            symbol => { resolved.Add(symbol); return ReferenceEquals(symbol, nominal) ? typeof(DateTime) : typeof(string); });
        var signature = new CallableSignature(new(Primitive: EmissionPrimitiveType.Int32),
            [new(Primitive: EmissionPrimitiveType.Int32, IsByReference: true), new(Array: array), new(Nominal: nominal), new(OwnerParameter: parameter)]);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Logical");
        var syntax = SyntaxTree.ParseText("").GetRoot();
        builder.DefineMethod("PhysicalCall", new SourceCallablePlan(method, syntax, null, null, "Logical", signature));
        var created = owner.CreateType()!;
        Assert.Equal("Example.Physical", created.FullName);
        Assert.Equal(typeFlags, created.Attributes);
        var reflected = created.GetMethod("PhysicalCall")!;
        Assert.Equal(flags, reflected.Attributes);
        Assert.Equal(typeof(int), reflected.ReturnType);
        Assert.Equal(new[] { typeof(int).MakeByRefType(), typeof(int[]), typeof(DateTime), typeof(string) }, reflected.GetParameters().Select(p => p.ParameterType));
        Assert.Equal(new TypeSymbol[] { nominal, parameter }, resolved);
    }

    [Fact]
    public void SharedProfileRetainsItsBoundedCliAdmission()
    {
        var profile = ReflectionEmitCapabilities.Shared;
        Assert.Same(profile, ReflectionEmitCapabilities.Shared);
        Assert.True(profile.Allows(EmissionPrimitiveType.Int32));
        Assert.False(profile.Allows(EmissionPrimitiveType.Double));
        Assert.True(profile.Allows(LinearInstructionKind.InterfaceCall));
        Assert.False(profile.Allows(LinearInstructionKind.PointerCast));
        Assert.True(profile.Allows(EmissionDeclarationKind.InterfaceImplementation));
        Assert.True(profile.AllowsManagedReferences);
        Assert.True(profile.AllowsArrays);
        Assert.True(profile.AllowsGenericClassOwners);
    }
}
