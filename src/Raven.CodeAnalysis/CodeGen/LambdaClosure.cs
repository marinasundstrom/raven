using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class LambdaClosure(SourceNamedTypeSymbol symbol, TypeGenerator host, TypeBuilder typeBuilder,
    ConstructorBuilder constructor, ImmutableArray<TypeParameterSymbol> aliasTypeParameters)
{
    private readonly Dictionary<Symbol, FieldBuilder> _fields = new(SymbolEqualityComparer.Default);
    private Type? _createdType;

    public SourceNamedTypeSymbol Symbol { get; } = symbol;
    public TypeBuilder TypeBuilder { get; } = typeBuilder;
    public ConstructorBuilder Constructor { get; } = constructor;
    public ImmutableArray<TypeParameterSymbol> AliasTypeParameters { get; } = aliasTypeParameters;
    internal Type[]? AliasRuntimeTypes { get; } = GetAliases(typeBuilder, aliasTypeParameters.Length);
    public NamedTypeSymbol RuntimeTypeSymbol { get; } = CreateRuntimeTypeSymbol(symbol, aliasTypeParameters);
    public LambdaClosure? Parent { get; private set; }
    public FieldBuilder? ParentField { get; private set; }
    public ImmutableArray<Symbol> CapturedSymbols { get; private set; } = [];

    private static Type[]? GetAliases(TypeBuilder builder, int count)
    {
        if (count == 0)
            return null;

        // Enclosing type parameters precede the method parameters lifted onto the frame.
        var arguments = builder.GetGenericArguments();
        if (arguments.Length == count)
            return arguments;

        var aliases = new Type[count];
        Array.Copy(arguments, arguments.Length - count, aliases, 0, count);
        return aliases;
    }

    private static NamedTypeSymbol CreateRuntimeTypeSymbol(SourceNamedTypeSymbol frame, ImmutableArray<TypeParameterSymbol> aliases)
    {
        if (!aliases.IsDefaultOrEmpty)
            return new ConstructedNamedTypeSymbol(frame, ImmutableArray<TypeSymbol>.CastUp(aliases));

        if (frame.ContainingType is not { } owner ||
            owner is SourceNamedTypeSymbol { IsExtensionDeclaration: true } or
                ConstructedNamedTypeSymbol { ConstructedFrom: SourceNamedTypeSymbol { IsExtensionDeclaration: true } } ||
            owner.TypeParameters.IsDefaultOrEmpty)
            return frame;

        var arguments = ImmutableArray.CreateBuilder<TypeSymbol>();
        foreach (var parameter in owner.TypeParameters)
        {
            if (parameter.OwnerKind == TypeParameterOwnerKind.Type)
                arguments.Add(parameter);
        }

        if (arguments.Count == 0)
            return frame;

        var containing = new ConstructedNamedTypeSymbol(owner, arguments.ToImmutable());
        return ConstructedNamedTypeSymbol.ReanchorNested(frame, containing, null, ImmutableArray<TypeSymbol>.Empty);
    }

    public Type GetRuntimeType(CodeGenerator codeGen)
    {
        ArgumentNullException.ThrowIfNull(codeGen);
        return RuntimeTypeSymbol is ConstructedNamedTypeSymbol constructed
            ? ConstructedTypeCodeGenResolver.GetTypeInfo(constructed, codeGen).AsType()
            : codeGen.RuntimeSymbolResolver.GetType(RuntimeTypeSymbol, treatUnitAsVoid: true, usage: RuntimeTypeUsage.MethodBody);
    }

    public void SetParent(LambdaClosure parent, CodeGenerator codeGen)
    {
        if (Parent is not null)
        {
            if (!ReferenceEquals(Parent, parent))
                throw new InvalidOperationException("Conflicting lexical parents for a closure.");
            return;
        }

        using var scope = AliasRuntimeTypes is { } aliases ? codeGen.PushGenericParameterAliases(AliasTypeParameters, aliases) : null;
        ParentField = TypeBuilder.DefineField("<>parent", parent.GetRuntimeType(codeGen), FieldAttributes.Public);
        Parent = parent;
    }

    public FieldInfo ResolveField(FieldBuilder field, CodeGenerator codeGen)
    {
        var type = GetRuntimeType(codeGen);
        return type == TypeBuilder ? field : System.Reflection.Emit.TypeBuilder.GetField(type, field);
    }

    public bool TryGetField(Symbol key, out FieldBuilder builder) => _fields.TryGetValue(key, out builder!);

    public FieldBuilder GetField(Symbol key) => _fields[key];

    public void EnsureFields(ImmutableArray<Symbol> captures)
    {
        if (captures.IsDefaultOrEmpty)
            return;
        if (_createdType is not null)
            throw new InvalidOperationException("Cannot add closure fields after the closure type has been created.");

        ImmutableArray<Symbol>.Builder? updated = null;
        IDisposable? scope = null;
        try
        {
            foreach (var capture in captures)
            {
                if (capture is null || _fields.ContainsKey(capture))
                    continue;

                if (updated is null)
                {
                    updated = CapturedSymbols.ToBuilder();
                    if (AliasRuntimeTypes is { } aliases)
                        scope = host.CodeGen.PushGenericParameterAliases(AliasTypeParameters, aliases);
                }

                _fields.Add(capture, DefineField(capture, _fields.Count));
                updated.Add(capture);
            }

            if (updated is not null)
                CapturedSymbols = updated.ToImmutable();
        }
        finally
        {
            scope?.Dispose();
        }
    }

    private FieldBuilder DefineField(Symbol capture, int ordinal)
    {
        var type = capture switch
        {
            LocalSymbol { Type: { } localType } => localType,
            ParameterSymbol { Type: { } parameterType } => parameterType,
            FieldSymbol field => field.Type,
            PropertySymbol property => property.Type,
            TypeSymbol receiver => receiver,
            _ => host.Compilation.ErrorTypeSymbol
        };
        var name = capture switch
        {
            LocalSymbol or ParameterSymbol => $"<{capture.Name}>__{ordinal}",
            TypeSymbol => $"<>self__{ordinal}",
            _ => $"<>capture__{ordinal}"
        };
        var builder = TypeBuilder.DefineField(name, host.ResolveClrType(type), FieldAttributes.Public);
        FieldMetadataEmission.ApplyTypeAttributes(host.CodeGen, builder, type);
        return builder;
    }

    public Type EnsureCreatedType()
    {
        CreateType();
        return _createdType ?? throw new InvalidOperationException("Lambda closure type was not created.");
    }

    public void CreateType() => _createdType ??= TypeBuilder.CreateType();
}
