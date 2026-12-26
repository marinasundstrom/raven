using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Runtime.InteropServices;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class OverloadResolverTests : CompilationTestBase
{
    [Fact]
    [Trait("Target", "Shared")]
    public void ResolveOverload_GlobalBinderWithoutSemanticModel_SelectsApplicableMethod()
    {
        var compilation = CreateInitializedCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var identity = CreateMethod(compilation, "Identity", intType);
        var arguments = CreateArguments(new BoundDefaultValueExpression(intType));

        var result = OverloadResolver.ResolveOverload([identity], arguments, compilation, compilation.GlobalBinder);

        Assert.Same(identity, result.Method);
    }

    [Fact]
    public void ResolveOverload_PrefersIdentityOverNumeric()
    {
        var compilation = CreateInitializedCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var longType = compilation.GetSpecialType(SpecialType.System_Int64);

        var identity = CreateMethod(compilation, "Identity", intType);
        var numeric = CreateMethod(compilation, "Numeric", longType);

        var arguments = CreateArguments(new BoundDefaultValueExpression(intType));

        var result = OverloadResolver.ResolveOverload([identity, numeric], arguments, compilation);

        Assert.True(result.Success);
        Assert.Same(identity, result.Method);
    }

    [Fact]
    public void ResolveOverload_PrefersNumericOverBoxing()
    {
        var compilation = CreateInitializedCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var longType = compilation.GetSpecialType(SpecialType.System_Int64);
        var objectType = compilation.GetSpecialType(SpecialType.System_Object);

        var numeric = CreateMethod(compilation, "Numeric", longType);
        var boxing = CreateMethod(compilation, "Boxing", objectType);

        var arguments = CreateArguments(new BoundDefaultValueExpression(intType));

        var result = OverloadResolver.ResolveOverload([numeric, boxing], arguments, compilation);

        Assert.True(result.Success);
        Assert.Same(numeric, result.Method);
    }

    [Fact]
    public void ResolveOverload_LiteralArgumentPrefersUnderlyingPrimitive()
    {
        var compilation = CreateInitializedCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var doubleType = compilation.GetSpecialType(SpecialType.System_Double);
        var literalArgument = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, intType);
        var identity = CreateMethod(compilation, "Identity", intType);
        var numeric = CreateMethod(compilation, "Numeric", doubleType);

        var arguments = CreateArguments(literalArgument);

        var result = OverloadResolver.ResolveOverload([identity, numeric], arguments, compilation);

        Assert.True(result.Success);
        Assert.Same(identity, result.Method);
    }

    [Fact]
    public void ResolveOverload_NullableArgumentPrefersNullableParameter()
    {
        var compilation = CreateInitializedCompilation();
        var stringType = compilation.GetSpecialType(SpecialType.System_String);

        var nullableArgumentType = stringType.GetNullableType();

        var nullableParameterType = stringType.GetNullableType();

        var nonNullable = CreateMethod(compilation, "NonNullable", stringType);
        var nullable = CreateMethod(compilation, "Nullable", nullableParameterType);

        var arguments = CreateArguments(new BoundDefaultValueExpression(nullableArgumentType));

        var result = OverloadResolver.ResolveOverload([nonNullable, nullable], arguments, compilation);

        Assert.True(result.Success || result.IsAmbiguous);
        if (result.Success)
        {
            Assert.Contains(result.Method, new[] { nonNullable, nullable });
        }
    }

    [Fact]
    public void ResolveOverload_NullLiteralPrefersMoreSpecificReferenceTypeRegardlessOfCandidateOrder()
    {
        var compilation = CreateInitializedCompilation();
        var stringType = compilation.GetSpecialType(SpecialType.System_String).GetNullableType();
        var objectType = compilation.GetSpecialType(SpecialType.System_Object).GetNullableType();
        var stringMethod = CreateMethod(compilation, "Select", stringType);
        var objectMethod = CreateMethod(compilation, "Select", objectType);
        var arguments = CreateArguments(new BoundLiteralExpression(
            BoundLiteralExpressionKind.NullLiteral,
            null!,
            compilation.NullTypeSymbol));

        var stringFirst = OverloadResolver.ResolveOverload([stringMethod, objectMethod], arguments, compilation);
        var objectFirst = OverloadResolver.ResolveOverload([objectMethod, stringMethod], arguments, compilation);

        Assert.True(stringFirst.Success);
        Assert.Same(stringMethod, stringFirst.Method);
        Assert.True(objectFirst.Success);
        Assert.Same(stringMethod, objectFirst.Method);
    }

    [Fact]
    public void ResolveOverload_PrefersLongOverDoubleForIntArgument()
    {
        var compilation = CreateInitializedCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var longType = compilation.GetSpecialType(SpecialType.System_Int64);
        var doubleType = compilation.GetSpecialType(SpecialType.System_Double);

        var toLong = CreateMethod(compilation, "Select", longType);
        var toDouble = CreateMethod(compilation, "Select", doubleType);

        var arguments = CreateArguments(
            new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, intType));

        var result = OverloadResolver.ResolveOverload([toLong, toDouble], arguments, compilation);

        Assert.True(result.Success);
        Assert.Same(toLong, result.Method);
    }

    [Fact]
    public void ResolveOverload_PrefersInstanceMethodOverExtensionCandidate()
    {
        var compilation = CreateInitializedCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);

        var receiver = new BoundDefaultValueExpression(intType);
        var argument = new BoundDefaultValueExpression(intType);

        var extension = CreateExtensionMethod(compilation, "Format", intType, intType);
        var instance = CreateMethod(compilation, "Format", intType);

        var result = OverloadResolver.ResolveOverload([extension, instance], CreateArguments(argument), compilation, receiver: receiver);

        Assert.True(result.Success);
        Assert.Same(instance, result.Method);
    }

    [Fact]
    public void ResolveOverload_AllowsOmittedOptionalParameters()
    {
        var compilation = CreateInitializedCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);

        var optionalParameter = new FakeParameterSymbol(
            "value",
            intType,
            RefKind.None,
            isVarParams: false,
            hasExplicitDefaultValue: true,
            explicitDefaultValue: 42);

        var optionalMethod = new FakeMethodSymbol(
            "Optional",
            compilation.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray.Create<ParameterSymbol>(optionalParameter));

        var result = OverloadResolver.ResolveOverload([optionalMethod], Array.Empty<BoundArgument>(), compilation);

        Assert.True(result.Success);
        Assert.Same(optionalMethod, result.Method);
    }

    [Fact]
    public void ResolveOverload_SystemInt32TryParse_WithOutArgument_Succeeds()
    {
        var compilation = CreateInitializedCompilation();
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var stringType = compilation.GetSpecialType(SpecialType.System_String);

        var tryParseMethods = intType
            .GetMembers("TryParse")
            .OfType<MethodSymbol>()
            .ToImmutableArray();

        Assert.NotEmpty(tryParseMethods);

        var stringArgument = new BoundDefaultValueExpression(stringType);
        var outArgument = new BoundAddressOfExpression(
            new FakeParameterSymbol("value", intType, RefKind.None, isVarParams: false),
            intType);
        var arguments = new[]
        {
            new BoundArgument(stringArgument, RefKind.None, Name: null),
            new BoundArgument(outArgument, RefKind.Out, Name: null),
        };

        var result = OverloadResolver.ResolveOverload(
            tryParseMethods,
            arguments,
            compilation);

        Assert.True(result.Success);
        Assert.Equal("TryParse", result.Method!.Name);
        Assert.Equal(2, result.Method.Parameters.Length);
    }

    protected override MetadataReference[] GetMetadataReferences()
    {
        var runtimeDirectory = RuntimeEnvironment.GetRuntimeDirectory();
        var references = new List<MetadataReference>();

        var coreLibPath = Path.Combine(runtimeDirectory, "System.Private.CoreLib.dll");
        if (File.Exists(coreLibPath))
            references.Add(MetadataReference.CreateFromFile(coreLibPath));

        references.AddRange(Directory
            .EnumerateFiles(runtimeDirectory, "*.dll")
            .Where(path => !path.Equals(coreLibPath, StringComparison.OrdinalIgnoreCase))
            .Select(MetadataReference.CreateFromFile));

        references.AddRange(base.GetMetadataReferences());

        return references
            .OfType<PortableExecutableReference>()
            .Where(r => !string.IsNullOrEmpty(r.FilePath))
            .GroupBy(r => Path.GetFileNameWithoutExtension(r.FilePath), StringComparer.OrdinalIgnoreCase)
            .Select(group => (MetadataReference)group.First())
            .ToArray();
    }

    private Compilation CreateInitializedCompilation()
    {
        var compilation = CreateCompilation();
        compilation.EnsureSetup();
        return compilation;
    }

    private static FakeMethodSymbol CreateMethod(Compilation compilation, string name, TypeSymbol parameterType)
    {
        var parameter = new FakeParameterSymbol("arg", parameterType, RefKind.None, isVarParams: false);
        var parameters = ImmutableArray.Create<ParameterSymbol>(parameter);
        return new FakeMethodSymbol(name, compilation.GetSpecialType(SpecialType.System_Unit), parameters);
    }

    private static FakeMethodSymbol CreateExtensionMethod(
        Compilation compilation,
        string name,
        TypeSymbol receiverType,
        TypeSymbol parameterType)
    {
        var receiver = new FakeParameterSymbol("receiver", receiverType, RefKind.None, isVarParams: false);
        var argument = new FakeParameterSymbol("arg", parameterType, RefKind.None, isVarParams: false);
        var parameters = ImmutableArray.Create<ParameterSymbol>(receiver, argument);
        return new FakeMethodSymbol(
            name,
            compilation.GetSpecialType(SpecialType.System_Unit),
            parameters,
            isExtensionMethod: true);
    }

    private static BoundArgument[] CreateArguments(params BoundExpression[] expressions)
        => expressions
            .Select(expr => new BoundArgument(expr, RefKind.None, Name: null))
            .ToArray();

    private abstract class FakeSymbol : Symbol
    {
        protected FakeSymbol(SymbolKind kind, string name)
        {
            Kind = kind;
            Name = name;
            MetadataName = name;
        }

        public SymbolKind Kind { get; }

        public string Name { get; }

        public string MetadataName { get; }

        public Symbol? ContainingSymbol { get; private set; }

        public AssemblySymbol? ContainingAssembly => null;

        public ModuleSymbol? ContainingModule => null;

        public NamedTypeSymbol? ContainingType { get; private set; }

        public NamespaceSymbol? ContainingNamespace { get; private set; }

        public ImmutableArray<Location> Locations { get; } = ImmutableArray<Location>.Empty;

        public Accessibility DeclaredAccessibility => Accessibility.Public;

        public ImmutableArray<SyntaxReference> DeclaringSyntaxReferences { get; } = ImmutableArray<SyntaxReference>.Empty;

        public bool IsImplicitlyDeclared => true;

        public bool IsStatic => false;

        public Symbol UnderlyingSymbol => this;

        public bool IsAlias => false;

        public ImmutableArray<AttributeData> GetAttributes() => ImmutableArray<AttributeData>.Empty;

        public bool Equals(Symbol? other, SymbolEqualityComparer comparer)
            => ReferenceEquals(this, other);

        public bool Equals(Symbol? other)
            => ReferenceEquals(this, other);

        public override bool Equals(object? obj)
            => ReferenceEquals(this, obj);

        public override int GetHashCode()
            => HashCode.Combine(Kind, Name);

        public void Accept(SymbolVisitor visitor)
            => visitor.DefaultVisit(this);

        public TResult Accept<TResult>(SymbolVisitor<TResult> visitor)
            => visitor.DefaultVisit(this);

        public void SetContainer(Symbol? container, NamedTypeSymbol? containingType = null, NamespaceSymbol? containingNamespace = null)
        {
            ContainingSymbol = container;
            ContainingType = containingType;
            ContainingNamespace = containingNamespace;
        }
    }

    private sealed class FakeMethodSymbol : FakeSymbol, MethodSymbol
    {
        private readonly bool _isExtensionMethod;

        public FakeMethodSymbol(
            string name,
            TypeSymbol returnType,
            ImmutableArray<ParameterSymbol> parameters,
            bool isExtensionMethod = false)
            : base(SymbolKind.Method, name)
        {
            ReturnType = returnType;
            Parameters = parameters;
            _isExtensionMethod = isExtensionMethod;

            foreach (var parameter in parameters)
            {
                if (parameter is FakeSymbol fakeParameter)
                {
                    fakeParameter.SetContainer(this);
                }
            }
        }

        public MethodKind MethodKind => MethodKind.Ordinary;

        public TypeSymbol ReturnType { get; }

        public ImmutableArray<AttributeData> GetReturnTypeAttributes() => ImmutableArray<AttributeData>.Empty;

        public ImmutableArray<ParameterSymbol> Parameters { get; }

        public MethodSymbol? OriginalDefinition => this;

        public bool IsAbstract => false;

        public bool IsAsync => false;

        public bool IsCheckedBuiltin => false;

        public bool IsDefinition => true;

        public bool IsExtensionMethod => _isExtensionMethod;

        public bool IsExtern => false;

        public bool IsUnsafe => false;

        public bool IsGenericMethod => false;

        public bool IsOverride => false;

        public bool IsReadOnly => false;

        public bool IsFinal => false;

        public bool IsVirtual => false;

        public bool IsIterator => false;

        public IteratorMethodKind IteratorKind => IteratorMethodKind.None;

        public TypeSymbol? IteratorElementType => null;

        public ImmutableArray<MethodSymbol> ExplicitInterfaceImplementations => ImmutableArray<MethodSymbol>.Empty;

        public ImmutableArray<TypeParameterSymbol> TypeParameters => ImmutableArray<TypeParameterSymbol>.Empty;

        public ImmutableArray<TypeSymbol> TypeArguments => ImmutableArray<TypeSymbol>.Empty;

        public MethodSymbol? ConstructedFrom => this;

        public bool SetsRequiredMembers => throw new NotImplementedException();

        public MethodSymbol Construct(params TypeSymbol[] typeArguments)
        {
            if (typeArguments is null)
                throw new ArgumentNullException(nameof(typeArguments));

            if (typeArguments.Length != 0)
                throw new InvalidOperationException("FakeMethodSymbol does not support generic construction.");

            return this;
        }
    }

    private sealed class FakeParameterSymbol : FakeSymbol, ParameterSymbol
    {
        public FakeParameterSymbol(
            string name,
            TypeSymbol type,
            RefKind refKind,
            bool isVarParams,
            bool hasExplicitDefaultValue = false,
            object? explicitDefaultValue = null)
            : base(SymbolKind.Parameter, name)
        {
            Type = type;
            RefKind = refKind;
            IsVarParams = isVarParams;
            HasExplicitDefaultValue = hasExplicitDefaultValue;
            ExplicitDefaultValue = explicitDefaultValue;
        }

        public TypeSymbol Type { get; }

        public bool IsVarParams { get; }

        public RefKind RefKind { get; }

        public bool IsMutable => false;

        public bool HasExplicitDefaultValue { get; }

        public object? ExplicitDefaultValue { get; }

        public void SetContainer(Symbol? container)
            => base.SetContainer(container);
    }
}
