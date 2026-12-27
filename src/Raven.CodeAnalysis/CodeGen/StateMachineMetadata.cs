using System;
using System.Reflection;
using System.Reflection.Emit;
using System.Text;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class StateMachineMetadata
{
    internal static void Apply(CodeGenerator generator, MethodSymbol method, MethodBase target)
    {
        SynthesizedAsyncStateMachineTypeSymbol? asyncMachine;
        SynthesizedIteratorTypeSymbol? iterator;
        switch (method)
        {
            case SourceMethodSymbol source:
                asyncMachine = source.AsyncStateMachine;
                iterator = source.IteratorStateMachine;
                break;
            case SourceLambdaSymbol lambda:
                asyncMachine = lambda.AsyncStateMachine;
                iterator = lambda.IteratorStateMachine;
                break;
            default:
                return;
        }

        if (asyncMachine is null && iterator is null)
            return;

        var compilation = generator.Compilation;
        if (compilation.GetSpecialType(SpecialType.System_Type) is ErrorTypeSymbol)
            return;

        if (asyncMachine is not null)
        {
            ApplyAttribute(generator, target, compilation.GetSpecialType(SpecialType.System_Runtime_CompilerServices_AsyncStateMachineAttribute), asyncMachine);

            var builderAttribute = compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.AsyncMethodBuilderAttribute");
            if (builderAttribute is { TypeKind: not TypeKind.Error })
            {
                var builder = asyncMachine.SubstituteStateMachineTypeParameters(asyncMachine.BuilderField.Type);
                if (!RuntimeGenericScope.HasMethodParameter(builder))
                    ApplyAttribute(generator, target, builderAttribute, builder);
            }
        }

        if (iterator is not null)
        {
            var attribute = iterator.IteratorKind is IteratorMethodKind.AsyncEnumerable or IteratorMethodKind.AsyncEnumerator
                ? compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.AsyncIteratorStateMachineAttribute")
                : compilation.GetSpecialType(SpecialType.System_Runtime_CompilerServices_IteratorStateMachineAttribute);
            ApplyAttribute(generator, target, attribute, iterator);
        }
    }

    private static void ApplyAttribute(CodeGenerator generator, MethodBase target, TypeSymbol? attribute, TypeSymbol argument)
    {
        if (attribute is null or ErrorTypeSymbol)
            return;

        var runtime = generator.RuntimeSymbolResolver.GetType(attribute);
        foreach (var constructor in runtime.GetConstructors())
        {
            if (constructor.GetParameters() is not [{ ParameterType.FullName: "System.Type" }])
                continue;

            var blob = AttributeBlob.StringArgument(QualifiedName(generator, argument));
            switch (target)
            {
                case MethodBuilder method:
                    method.SetCustomAttribute(constructor, blob);
                    break;
                case ConstructorBuilder initializer:
                    initializer.SetCustomAttribute(constructor, blob);
                    break;
                default:
                    throw new InvalidOperationException("Unexpected method base type for attribute emission.");
            }

            return;
        }
    }

    private static string QualifiedName(CodeGenerator generator, TypeSymbol symbol)
    {
        // Attribute type arguments cannot refer to an open slot by its source name.
        var machine = symbol is SynthesizedAsyncStateMachineTypeSymbol or SynthesizedIteratorTypeSymbol;
        try
        {
            var runtime = TypeSymbolExtensionsForCodeGen.GetClrType(symbol, generator);
            if (runtime.IsGenericType && runtime.ContainsGenericParameters && !runtime.IsGenericTypeDefinition)
                runtime = runtime.GetGenericTypeDefinition();
            if (runtime.AssemblyQualifiedName is { } qualified)
                return qualified;
        }
        catch (NotSupportedException)
        {
            // A persisted builder can lack a reflection name until the type is complete.
        }
        catch (InvalidOperationException)
        {
            // The synthesized type may still be under construction.
        }

        var name = symbol.ToFullyQualifiedMetadataName();
        if (!machine && symbol is NamedTypeSymbol { IsGenericType: true, IsUnboundGenericType: false } named)
        {
            var arguments = named.TypeArguments;
            var builder = new StringBuilder((named.ConstructedFrom ?? named).ToFullyQualifiedMetadataName());
            builder.Append('[');
            for (var i = 0; i < arguments.Length; i++)
            {
                if (i > 0)
                    builder.Append(',');
                builder.Append('[').Append(QualifiedName(generator, arguments[i])).Append(']');
            }

            name = builder.Append(']').ToString();
        }

        var assembly = symbol.ContainingAssembly?.Name;
        return string.IsNullOrEmpty(assembly) ? name : $"{name}, {assembly}";
    }
}
