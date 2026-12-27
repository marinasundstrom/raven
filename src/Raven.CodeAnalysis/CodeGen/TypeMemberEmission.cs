using System;
using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TypeMemberEmission
{
    internal static void Define(TypeGenerator host, ExtensionGroupEmission? extensionGroup)
    {
        var type = host.TypeSymbol;
        if (type is NamedTypeSymbol { TypeKind: TypeKind.Delegate } delegateType)
        {
            DelegateMetadataEmission.Define(host, delegateType);
            return;
        }

        if (type.BaseType is { ContainingNamespace.Name: "System", Name: "Enum" })
        {
            // The type builder already defines the runtime backing field.
            foreach (var member in type.GetMembers())
            {
                if (member is FieldSymbol field && field.Name != "value__" && member is SourceSymbol source)
                    host.EnsureFieldBuilder(field, source);
            }
            return;
        }

        extensionGroup?.DefineMembers(host);
        HashSet<Symbol>? seen = type is SynthesizedProgramClassSymbol ? new(SymbolEqualityComparer.Default) : null;
        foreach (var member in type.GetMembers())
        {
            if (seen is null || seen.Add(member))
                DefineMember(host, member);
        }

        if (seen is not null)
            DefineProgramFunctions(host, seen);
    }

    private static void DefineProgramFunctions(TypeGenerator host, HashSet<Symbol> seen)
    {
        // Async MoveNext can run through code generation before the top-level body.
        // Register each function up front, including those absent from GetMembers().
        foreach (var reference in host.TypeSymbol.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is not CompilationUnitSyntax unit)
                continue;

            SemanticModel? model = null;
            foreach (var node in unit.DescendantNodes())
            {
                if (node is not FunctionStatementSyntax function)
                    continue;

                model ??= host.Compilation.GetSemanticModel(function.SyntaxTree!);
                if (model.GetDeclaredSymbol(function) is MethodSymbol method &&
                    SymbolEqualityComparer.Default.Equals(method.ContainingType, host.TypeSymbol) && seen.Add(method))
                    DefineMethod(host, method);
            }
        }
    }

    private static void DefineMember(TypeGenerator host, Symbol member)
    {
        // A union also exposes members belonging to its nested cases.
        if (member.ContainingType is { } owner && !SymbolEqualityComparer.Default.Equals(owner, host.TypeSymbol))
            return;

        switch (member)
        {
            case MethodSymbol method:
                DefineMethod(host, method);
                break;
            case SourceFieldSymbol field:
                host.EnsureFieldBuilder(field);
                break;
            case PropertySymbol property:
                PropertyMetadataEmission.Define(host, property);
                break;
            case EventSymbol eventSymbol:
                EventMetadataEmission.Define(host, eventSymbol);
                break;
        }
    }

    private static void DefineMethod(TypeGenerator host, MethodSymbol method)
    {
        var kind = method.MethodKind;
        if (kind is MethodKind.PropertyGet or MethodKind.PropertySet or MethodKind.InitOnly or
            MethodKind.EventAdd or MethodKind.EventRemove or MethodKind.LambdaMethod ||
            method is SynthesizedDefaultValueTypeConstructorSymbol or SourceMethodSymbol { IsSignatureSkeleton: true } or
                SynthesizedMainMethodSymbol { ContainsExecutableCode: false } ||
            (kind == MethodKind.Constructor && host.TypeSymbol is SynthesizedAsyncStateMachineTypeSymbol { IsValueType: true }) ||
            host.HasMethodGenerator(method))
            return;

        var generator = new MethodGenerator(host, method, host.CodeGen.ILBuilderFactory);
        // Local functions share the frame assigned later during local declaration.
        if (kind != MethodKind.Function)
            AssignClosure(host, method, generator);

        host.Add(method, generator);
        generator.DefineMethodBuilder();
        host.CodeGen.AddMemberBuilder((SourceSymbol)method, generator.MethodBase);
    }

    private static void AssignClosure(TypeGenerator host, MethodSymbol method, MethodGenerator generator)
    {
        var source = method as SourceMethodSymbol ?? method.UnderlyingSymbol as SourceMethodSymbol;
        if (source is null || source.IsImplicitlyDeclared)
            return;

        var captures = ClosureRegistry.Captures(host.Compilation, source);
        if (!captures.IsDefaultOrEmpty && !host.Compilation.IsEntryPointCandidate(source))
            generator.SetLambdaClosure(host.EnsureMethodClosure(source, captures));
    }

    internal static void EmitBodies(TypeGenerator host)
    {
        if (CodeGenFlags.PrintDebug)
            DebugUtils.PrintDebug($"Emitting IL bodies for type: {host.TypeSymbol.ToDisplayString()}");

        // Emitting a body can register more methods. Finish the current batch first.
        List<MethodGenerator>? pending = null;
        while (true)
        {
            foreach (var generator in host.MethodGenerators)
            {
                if (!generator.HasEmittedBody)
                    (pending ??= []).Add(generator);
            }

            if (pending is null || pending.Count == 0)
                return;

            foreach (var generator in pending)
            {
                host.CodeGen.CurrentEmittingMethod = generator.MethodSymbol;
                try
                {
                    if (CodeGenFlags.PrintDebug)
                        DebugUtils.PrintDebug($"Emitting IL body for method: {generator.MethodSymbol.ToDisplayString()}");

                    generator.EmitBody();
                }
                catch (Exception ex)
                {
                    throw new InvalidOperationException($"Failed to emit method '{generator.MethodSymbol.ToDisplayString()}'", ex);
                }
            }

            pending.Clear();
        }
    }
}
