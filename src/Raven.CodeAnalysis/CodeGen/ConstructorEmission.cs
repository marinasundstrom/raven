using System;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ConstructorEmission
{
    internal static void EmitInitializers(MethodBodyGenerator host)
    {
        var method = host.MethodSymbol;
        var beforeBase = FieldInitializationPlan.RunsBeforeBaseConstructor(method);
        if (!method.IsStatic && !beforeBase)
            EmitInitializer(host);

        var assignments = FieldInitializationPlan.Create(method, host.Compilation.GetSpecialType(SpecialType.System_Unit));
        var block = new BoundBlockStatement(assignments);
        var lowered = Lowerer.LowerBlock(method, block);
        new StatementGenerator(host.RootGenerator, lowered).Emit();

        if (!method.IsStatic && beforeBase)
            EmitInitializer(host);
    }

    internal static void EmitInitializer(MethodBodyGenerator host)
    {
        var method = host.MethodSymbol;
        if (method is SourceMethodSymbol source)
        {
            if (source.ConstructorInitializer is { } initializer)
            {
                new ExpressionGenerator(host.RootGenerator, initializer).Emit();
                return;
            }

            if (source.HasConstructorInitializerSyntax)
                return;
        }

        // Explicit self delegation must not be followed by a second write to the receiver.
        EmitDefaultPrelude(host, SourceDefinition(method.ContainingType));
    }

    private static SourceNamedTypeSymbol? SourceDefinition(NamedTypeSymbol? type) => type switch
    {
        SourceNamedTypeSymbol source => source,
        ConstructedNamedTypeSymbol { OriginalDefinition: SourceNamedTypeSymbol source } => source,
        _ => null
    };

    internal static void EmitSynthesizedPrelude(MethodBodyGenerator host)
    {
        var method = host.MethodSymbol;
        var owner = method.ContainingType;
        var source = SourceDefinition(owner);
        if (source is SourceUnionSymbol && method.DeclaringSyntaxReferences.IsDefaultOrEmpty &&
            owner.TryGetUnion() is not null)
        {
            EmitDefaultPrelude(host, source, unionCarrier: true);
        }

        if (source is { IsRecord: true } && SynthesizedMemberSignatures.HasRecordSelfSignature(method, owner!))
            EmitRecordCopyPrelude(host, source);
        else if (source is SourceUnionCaseTypeSymbol)
            EmitDefaultPrelude(host, source);
    }

    private static void EmitRecordCopyPrelude(MethodBodyGenerator host, SourceNamedTypeSymbol record)
    {
        if (record.TypeKind != TypeKind.Struct && record.BaseType is { } parent &&
            (parent.OriginalDefinition is SourceNamedTypeSymbol { IsRecord: true } ||
             SynthesizedMemberSignatures.FindRecordClone(parent, host.Compilation.RuntimeRecordCloneMethodName) is not null) &&
            SynthesizedMemberSignatures.FindAccessibleRecordCopyConstructor(parent, host.MethodSymbol) is { } copy)
        {
            var constructor = host.MethodGenerator.TypeGenerator.CodeGen.RuntimeSymbolResolver.GetConstructorInfo(copy);
            var il = host.ILGenerator;
            il.Emit(OpCodes.Ldarg_0);
            il.Emit(OpCodes.Ldarg_1);
            il.Emit(OpCodes.Call, constructor);
            return;
        }

        EmitDefaultPrelude(host, record);
    }

    private static void EmitDefaultPrelude(MethodBodyGenerator host, SourceNamedTypeSymbol? source, bool unionCarrier = false)
    {
        var il = host.ILGenerator;
        il.Emit(OpCodes.Ldarg_0);
        if (source is { TypeKind: TypeKind.Struct })
        {
            var type = host.MethodGenerator.TypeGenerator.TypeBuilder ?? host.ResolveClrType(host.MethodSymbol.ContainingType!);
            il.Emit(OpCodes.Initobj, Generator.InstantiateType(type));
            return;
        }

        var constructor = unionCarrier
            ? typeof(object).GetConstructor(Type.EmptyTypes) ?? throw new InvalidOperationException("Missing System.Object constructor.")
            : GetBaseConstructor(host);
        il.Emit(OpCodes.Call, constructor);
    }

    private static ConstructorInfo GetBaseConstructor(MethodBodyGenerator host)
    {
        var parent = host.MethodSymbol.ContainingType!.BaseType!;
        foreach (var constructor in parent.Constructors)
        {
            if (!constructor.IsStatic && constructor.Parameters.Length == 0)
                return host.MethodGenerator.TypeGenerator.CodeGen.RuntimeSymbolResolver.GetConstructorInfo(constructor);
        }

        throw new NotSupportedException("Base type requires a parameterless constructor");
    }

    internal static void EmitDeclaredBlocks(MethodBodyGenerator host, SemanticModel model, SyntaxNode syntax)
    {
        var method = host.MethodSymbol;
        var owner = GetOwner(method, syntax);
        if (owner is null)
            return;

        var members = owner.Members;
        foreach (var member in members)
        {
            if (member is not ParameterlessConstructorDeclarationSyntax init ||
                init.Modifiers.Any(static m => m.Kind == SyntaxKind.StaticKeyword) != method.IsStatic)
                continue;

            if (init.Body is { } body && model.GetBoundNode(body, BoundTreeView.Lowered) is BoundBlockStatement block)
                host.EmitBoundBlock(block);
            else if (init.ExpressionBody?.Expression is { } expression &&
                model.GetBoundNode(expression, BoundTreeView.Lowered) is BoundExpression bound)
            {
                host.EmitSequencePoint(expression);
                FunctionBodyEmission.EmitExpression(host, bound, includeReturn: false);
            }
        }

        // Lifecycle blocks precede primary initializer blocks regardless of source order.
        if (!IsPrimaryConstructor(method))
            return;

        foreach (var member in members)
        {
            if (member is InitializerBlockDeclarationSyntax init &&
                model.GetBoundNode(init.Body, BoundTreeView.Lowered) is BoundBlockStatement block)
                host.EmitBoundBlock(block);
        }
    }

    private static TypeDeclarationSyntax? GetOwner(MethodSymbol method, SyntaxNode syntax)
    {
        if (syntax is TypeDeclarationSyntax type)
            return type;
        if (method is SourceMethodSymbol source)
            return source.GetDeclaringTypeSyntax();

        var parent = syntax.Parent as TypeDeclarationSyntax;
        var references = method.DeclaringSyntaxReferences;
        for (var i = 1; i < references.Length; i++)
        {
            var node = references[i].GetSyntax();
            if (node is TypeDeclarationSyntax owner)
                return owner;
            if (node is MemberDeclarationSyntax)
                parent ??= node.Parent as TypeDeclarationSyntax;
        }

        return parent;
    }

    private static bool IsPrimaryConstructor(MethodSymbol method)
    {
        if (method is SourceMethodSymbol source)
            return source.IsPrimaryConstructorSymbol;

        if (method.MethodKind != MethodKind.Constructor || method.IsStatic)
            return false;

        foreach (var reference in method.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is TypeDeclarationSyntax { ParameterList: not null })
                return true;
        }

        return false;
    }
}
