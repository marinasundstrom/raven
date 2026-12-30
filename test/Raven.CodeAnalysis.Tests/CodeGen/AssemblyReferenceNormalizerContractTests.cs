using System.Collections.Immutable;

using Mono.Cecil;
using Mono.Cecil.Cil;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class AssemblyReferenceNormalizerContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NormalizationPreservesSymbolsAndRequiredCoreScopes(bool keepCoreType)
    {
        using var fixture = Create(true, out var module, out var holder);
        if (keepCoreType)
            holder.Fields.Add(new FieldDefinition("Monitor", FieldAttributes.Public,
                new TypeReference("System.Threading", "Monitor", module, module.TypeSystem.CoreLibrary)));
        using var input = new MemoryStream();
        using var pdb = new MemoryStream();
        fixture.Write(input, new WriterParameters { WriteSymbols = true, SymbolWriterProvider = new PortablePdbWriterProvider(), SymbolStream = pdb });
        using var output = new MemoryStream();
        using var outputPdb = new MemoryStream();
        using var resolver = new NoResolution();

        AssemblyReferenceNormalizer.NormalizeCoreLibReference(input, output, resolver, pdbInput: pdb, pdbOutput: outputPdb);

        output.Position = outputPdb.Position = 0;
        using var result = AssemblyDefinition.ReadAssembly(output, new ReaderParameters
        {
            ReadSymbols = true,
            SymbolReaderProvider = new PortablePdbReaderProvider(),
            SymbolStream = outputPdb
        });
        var image = result.MainModule;
        var type = image.GetType("Fixture.Holder");
        Assert.Equal("System.Runtime", type.BaseType.Scope.Name);
        Assert.Equal("System.Runtime", type.Fields.Single(field => field.Name == "Error").FieldType.Scope.Name);
        Assert.Equal(keepCoreType, image.AssemblyReferences.Any(reference => reference.Name == "System.Private.CoreLib"));
        if (keepCoreType)
            Assert.Equal("System.Private.CoreLib", type.Fields.Single(field => field.Name == "Monitor").FieldType.Scope.Name);
        var point = Assert.Single(type.Methods.Single(method => method.Name == "Run").DebugInformation.SequencePoints);
        Assert.Equal("fixture.rvn", point.Document.Url);
        Assert.Equal(7, point.StartLine);
        var runtime = Assert.Single(image.AssemblyReferences, reference => reference.Name == "System.Runtime");
        Assert.Equal(new byte[] { 0xb0, 0x3f, 0x5f, 0x7f, 0x11, 0xd5, 0x0a, 0x3a }, runtime.PublicKeyToken);
    }

    [Fact]
    public void UnchangedImageCopiesPeAndPortableSymbolsExactly()
    {
        using var fixture = Create(false, out _, out _);
        using var input = new MemoryStream();
        using var pdb = new MemoryStream();
        fixture.Write(input, new WriterParameters { WriteSymbols = true, SymbolWriterProvider = new PortablePdbWriterProvider(), SymbolStream = pdb });
        using var output = new MemoryStream();
        using var outputPdb = new MemoryStream();
        AssemblyReferenceNormalizer.NormalizeCoreLibReference(input, output, pdbInput: pdb, pdbOutput: outputPdb);
        Assert.Equal(input.ToArray(), output.ToArray());
        Assert.Equal(pdb.ToArray(), outputPdb.ToArray());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ResolvedScopesPersistWithoutACoreLibraryReference(bool resolve)
    {
        using var fixture = Create(false, out var module, out var holder);
        var source = new AssemblyNameReference("System.Private.Xml", new Version(10, 0, 0, 0));
        module.AssemblyReferences.Add(source);
        holder.Fields.Add(new FieldDefinition("Document", FieldAttributes.Public, new TypeReference("System.Xml", "XmlDocument", module, source)));
        using var input = new MemoryStream();
        fixture.Write(input);
        using var output = new MemoryStream();
        var target = new AssemblyNameReference("System.Xml.ReaderWriter", new Version(10, 0, 0, 0));
        var called = false;
        AssemblyReferenceNormalizer.NormalizeCoreLibReference(input, output, resolveTargetTypeScope: name =>
        {
            if (name != "System.Xml.XmlDocument") return null;
            called = true;
            return resolve ? target : null;
        });
        Assert.True(called);
        output.Position = 0;
        using var result = AssemblyDefinition.ReadAssembly(output);
        var field = result.MainModule.GetType("Fixture.Holder").Fields.Single(field => field.Name == "Document");
        Assert.Equal(resolve ? target.FullName : source.FullName, Assert.IsType<AssemblyNameReference>(field.FieldType.Scope).FullName);
        if (!resolve) Assert.Equal(input.ToArray(), output.ToArray());
    }

    [Fact]
    public void ExplicitCoreRetargetingPreservesSignatureWrappers()
    {
        using var fixture = Create(true, out var module, out var holder);
        var element = new TypeReference("System.Collections", "IList", module, module.TypeSystem.CoreLibrary);
        var shape = new ByReferenceType(new ArrayType(element, 2));
        var method = new MethodDefinition("Consume", MethodAttributes.Public | MethodAttributes.Abstract | MethodAttributes.Virtual, module.TypeSystem.Void);
        method.Parameters.Add(new ParameterDefinition(shape));
        holder.Methods.Add(method);
        using var input = new MemoryStream();
        fixture.Write(input);
        using var output = new MemoryStream();
        var target = new AssemblyNameReference("Target.Core", new Version(42, 0, 0, 0));
        AssemblyReferenceNormalizer.RetargetCoreLibraryReference(input, output, target);
        output.Position = 0;
        using var result = AssemblyDefinition.ReadAssembly(output);
        var parameter = result.MainModule.GetType("Fixture.Holder").Methods.Single(m => m.Name == "Consume").Parameters.Single();
        var array = Assert.IsType<ArrayType>(Assert.IsType<ByReferenceType>(parameter.ParameterType).ElementType);
        Assert.Equal(2, array.Rank);
        Assert.Equal(target.FullName, Assert.IsType<AssemblyNameReference>(array.ElementType.Scope).FullName);
        Assert.DoesNotContain(result.MainModule.AssemblyReferences, reference => reference.Name is "System.Runtime" or "System.Private.CoreLib");
    }

    [Fact]
    public void AssemblyIdentityRetargetingPreservesVersionCultureAndToken()
    {
        using var fixture = Create(false, out var module, out _);
        var source = Assert.IsType<AssemblyNameReference>(module.TypeSystem.CoreLibrary);
        var target = new AssemblyNameReference(source.Name, new Version(42, 3, 2, 1))
        {
            Culture = "sv-SE",
            PublicKeyToken = [1, 2, 3, 4, 5, 6, 7, 8],
            IsRetargetable = true
        };
        using var input = new MemoryStream();
        fixture.Write(input);
        using var output = new MemoryStream();
        AssemblyReferenceNormalizer.RetargetAssemblyReferences(input, output,
            new Dictionary<string, AssemblyNameReference> { [source.Name] = target });
        output.Position = 0;
        using var result = AssemblyDefinition.ReadAssembly(output);
        var reference = Assert.Single(result.MainModule.AssemblyReferences, reference => reference.Name == source.Name);
        Assert.Equal(target.Version, reference.Version);
        Assert.Equal(target.Culture, reference.Culture);
        Assert.Equal(target.PublicKeyToken, reference.PublicKeyToken);
        Assert.True(reference.IsRetargetable);
    }

    [Fact]
    public void MethodProxyReplacementPreservesTargetIdentityAndRemovesPlaceholder()
    {
        using var fixture = Create(false, out var module, out var holder);
        var proxyType = new TypeDefinition("", "<RavenMetadataMethodReferences>", TypeAttributes.Public, module.TypeSystem.Object);
        module.Types.Add(proxyType);
        var placeholder = new MethodDefinition("slot", MethodAttributes.Public | MethodAttributes.Static, module.TypeSystem.Int32);
        placeholder.Body.Instructions.Add(Instruction.Create(OpCodes.Ldc_I4_0));
        placeholder.Body.Instructions.Add(Instruction.Create(OpCodes.Ret));
        proxyType.Methods.Add(placeholder);
        var run = holder.Methods.Single();
        run.Body.Instructions.Insert(0, Instruction.Create(OpCodes.Call, placeholder));
        run.Body.Instructions.Insert(1, Instruction.Create(OpCodes.Pop));
        var assembly = MetadataSymbolFixture.Make<AssemblySymbol>(SymbolKind.Assembly, "Target.Library");
        var owner = MetadataSymbolFixture.Named("Target.Library", "Fixture.Api");
        MetadataSymbolFixture.Set(owner, "get_ContainingAssembly", assembly);
        MetadataSymbolFixture.Set(owner, "get_IsValueType", false);
        var resultType = MetadataSymbolFixture.Named("Core", "System.Int32");
        MetadataSymbolFixture.Set(resultType, "get_SpecialType", SpecialType.System_Int32);
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "GetValue");
        MetadataSymbolFixture.Set(method, "get_ReturnType", resultType);
        MetadataSymbolFixture.Set(method, "get_ContainingType", owner);
        MetadataSymbolFixture.Set(method, "get_IsStatic", true);
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var target = new AssemblyNameReference("Target.Library", new Version(8, 0, 0, 0));
        var proxy = new MetadataMethodProxy(method, ImmutableDictionary<RuntimeTypeParameterKey, GenericSlot>.Empty);
        using var input = new MemoryStream();
        fixture.Write(input);
        using var output = new MemoryStream();
        AssemblyReferenceNormalizer.NormalizeCoreLibReference(input, output,
            targetReferences: new Dictionary<string, AssemblyNameReference> { [target.Name] = target },
            metadataMethodProxies: new Dictionary<string, MetadataMethodProxy> { ["slot"] = proxy });
        output.Position = 0;
        using var result = AssemblyDefinition.ReadAssembly(output);
        Assert.DoesNotContain(result.MainModule.Types, type => type.Name == proxyType.Name);
        var call = Assert.Single(result.MainModule.GetMemberReferences().OfType<MethodReference>(), method => method.Name == "GetValue");
        Assert.Equal("Fixture.Api", call.DeclaringType.FullName);
        Assert.Equal(target.FullName, Assert.IsType<AssemblyNameReference>(call.DeclaringType.Scope).FullName);
        Assert.Equal("System.Int32", call.ReturnType.FullName);
    }

    [Fact]
    public void NestedGenericSignatureNormalizesEnclosingAndLocalPrimitiveArguments()
    {
        using var fixture = Create(false, out var module, out _);
        var outer = Construct("Outer", null, SpecialType.System_Int32);
        var nested = Construct("Nested", outer, SpecialType.System_Byte);
        var definition = new TypeReference("", "Nested`1", module, module)
        {
            DeclaringType = new TypeReference("Example", "Outer`1", module, module)
        };
        var signature = new GenericInstanceType(definition);
        // Reflection can import a primitive as a named value type instead of its CLI element.
        signature.GenericArguments.Add(new TypeReference("System", "Int32", module, module.TypeSystem.CoreLibrary, true));
        signature.GenericArguments.Add(new TypeReference("System", "Byte", module, module.TypeSystem.CoreLibrary, true));

        Assert.All(signature.GenericArguments, argument => Assert.Equal(MetadataType.ValueType, argument.MetadataType));
        var normalized = Assert.IsType<GenericInstanceType>(
            AssemblyReferenceNormalizer.NormalizeImportedSignature(module, signature, nested));
        Assert.Equal([MetadataType.Int32, MetadataType.Byte], normalized.GenericArguments.Select(argument => argument.MetadataType));

        static NamedTypeSymbol Construct(string name, NamedTypeSymbol? parent, SpecialType kind)
        {
            var definition = MetadataSymbolFixture.Named("Types", name);
            MetadataSymbolFixture.Set(definition, "get_TypeParameters", ImmutableArray.Create(MetadataSymbolFixture.Parameter("T", 0)));
            MetadataSymbolFixture.Set(definition, "get_ContainingType", parent);
            var argument = MetadataSymbolFixture.Named("System.Runtime", kind.ToString());
            MetadataSymbolFixture.Set(argument, "get_SpecialType", kind);
            return new Raven.CodeAnalysis.Symbols.ConstructedNamedTypeSymbol(definition, [argument]);
        }
    }

    [Fact]
    public void ImportedInitSetterPreservesRequiredReturnModifier()
    {
        var owner = MetadataSymbolFixture.Named(typeof(InitSetterFixture).Assembly.GetName().Name!, "InitSetterFixture");
        MetadataSymbolFixture.Set(owner.ContainingNamespace!, "get_ContainingModule", MetadataSymbolFixture.Make<ModuleSymbol>(SymbolKind.Module, "Fixture"));
        MetadataSymbolFixture.Set(owner, "get_ContainingAssembly", MetadataSymbolFixture.Make<AssemblySymbol>(SymbolKind.Assembly, typeof(InitSetterFixture).Assembly.GetName().Name!));
        MetadataSymbolFixture.Set(owner, "get_IsValueType", true);
        var setter = new Raven.CodeAnalysis.Symbols.PEMethodSymbol(new InitSetterTypes(),
            typeof(InitSetterFixture).GetProperty(nameof(InitSetterFixture.Number))!.SetMethod!, owner, [], addAsMember: false);
        Assert.Equal(MethodKind.InitOnly, setter.MethodKind);

        using var fixture = Create(false, out var module, out var holder);
        var proxyType = new TypeDefinition("", "<RavenMetadataMethodReferences>", TypeAttributes.Public, module.TypeSystem.Object);
        module.Types.Add(proxyType);
        var placeholder = new MethodDefinition("slot", MethodAttributes.Public | MethodAttributes.Static, module.TypeSystem.Void);
        placeholder.Body.Instructions.Add(Instruction.Create(OpCodes.Ret));
        proxyType.Methods.Add(placeholder);
        holder.Methods.Single().Body.Instructions.Insert(0, Instruction.Create(OpCodes.Call, placeholder));
        using var input = new MemoryStream();
        fixture.Write(input);
        using var output = new MemoryStream();
        AssemblyReferenceNormalizer.NormalizeCoreLibReference(input, output,
            metadataMethodProxies: new Dictionary<string, MetadataMethodProxy>
            {
                ["slot"] = new(setter, ImmutableDictionary<RuntimeTypeParameterKey, GenericSlot>.Empty)
            });
        output.Position = 0;
        using var result = AssemblyDefinition.ReadAssembly(output);
        var reference = Assert.Single(result.MainModule.GetMemberReferences().OfType<MethodReference>(), method => method.Name == "set_Number");
        var modifier = Assert.IsType<RequiredModifierType>(reference.ReturnType);
        Assert.Equal("System.Runtime.CompilerServices.IsExternalInit", modifier.ModifierType.FullName);
        Assert.Equal(MetadataType.Void, modifier.ElementType.MetadataType);
        Assert.Equal(MetadataType.Int32, Assert.Single(reference.Parameters).ParameterType.MetadataType);
    }

    public readonly record struct InitSetterFixture(int Number);

    private sealed class InitSetterTypes : Raven.CodeAnalysis.Metadata.ReflectionMethodTypeProvider
    {
        public bool UsesStructuralFunctions => false;
        public TypeSymbol ErrorTypeSymbol => throw new InvalidOperationException();
        public void RegisterMethodSymbol(System.Reflection.MethodBase method, MethodSymbol symbol) { }
        public TypeParameterSymbol ResolveMethodTypeParameter(Type type, MethodSymbol method) => throw new InvalidOperationException();
        public MethodSymbol? ResolveMethodSymbol(System.Reflection.MethodInfo method) => null;
        public NamedTypeSymbol? GetTypeByMetadataName(string name) => null;
        public TypeSymbol? ResolveType(System.Reflection.ParameterInfo parameter) => ResolveType(parameter.ParameterType);
        public TypeSymbol? ResolveType(Type type) => GetSpecialType(type == typeof(void) ? SpecialType.System_Unit : SpecialType.System_Int32);
        public TypeSymbol GetSpecialType(SpecialType specialType)
        {
            var type = MetadataSymbolFixture.Named("System.Runtime", specialType == SpecialType.System_Unit ? "System.Unit" : "System.Int32");
            MetadataSymbolFixture.Set(type, "get_SpecialType", specialType);
            MetadataSymbolFixture.Set(type, "get_IsNullable", false);
            return type;
        }
        public TypeSymbol CreateStructuralFunctionType(ImmutableArray<TypeSymbol> parameters, ImmutableArray<RefKind> refKinds, TypeSymbol result) => throw new InvalidOperationException();
    }

    private static AssemblyDefinition Create(bool privateCore, out ModuleDefinition module, out TypeDefinition holder)
    {
        var fixture = AssemblyDefinition.CreateAssembly(new AssemblyNameDefinition("NormalizerFixture", new Version(1, 0)), "NormalizerFixture", ModuleKind.Dll);
        module = fixture.MainModule;
        var core = (AssemblyNameReference)module.TypeSystem.CoreLibrary;
        if (privateCore) core.Name = "System.Private.CoreLib";
        holder = new TypeDefinition("Fixture", "Holder", TypeAttributes.Public, module.TypeSystem.Object);
        module.Types.Add(holder);
        holder.Fields.Add(new FieldDefinition("Text", FieldAttributes.Public, module.TypeSystem.String));
        holder.Fields.Add(new FieldDefinition("Error", FieldAttributes.Public, new TypeReference("System", "Exception", module, core)));
        var run = new MethodDefinition("Run", MethodAttributes.Public | MethodAttributes.Static, module.TypeSystem.Void);
        var ret = Instruction.Create(OpCodes.Ret);
        run.Body.Instructions.Add(ret);
        run.DebugInformation.SequencePoints.Add(new SequencePoint(ret, new Mono.Cecil.Cil.Document("fixture.rvn")) { StartLine = 7, EndLine = 7, StartColumn = 1, EndColumn = 5 });
        holder.Methods.Add(run);
        return fixture;
    }

    private sealed class NoResolution : IAssemblyResolver
    {
        public AssemblyDefinition Resolve(AssemblyNameReference name) => throw new InvalidOperationException(name.FullName);
        public AssemblyDefinition Resolve(AssemblyNameReference name, ReaderParameters parameters) => throw new InvalidOperationException(name.FullName);
        public void Dispose() { }
    }
}
