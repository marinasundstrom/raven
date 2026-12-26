using System.Collections.Immutable;
using System.Reflection;
using System.Runtime.Loader;
using System.Text;

using Raven.CodeAnalysis.Scripting;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

/// <summary>
/// Compiles Raven expression syntax into strongly typed delegates at runtime.
/// </summary>
public static class RavenCompiler
{
    /// <summary>
    /// Compiles a delegate-valued Raven expression into <typeparamref name="TDelegate"/>.
    /// </summary>
    /// <typeparam name="TDelegate">The delegate type produced by the expression.</typeparam>
    /// <param name="expression">A Raven expression that evaluates to the requested delegate type.</param>
    /// <param name="references">
    /// Additional metadata references required by the expression. Platform and
    /// currently loaded runtime assemblies are referenced automatically.
    /// </param>
    /// <returns>The compiled delegate.</returns>
    /// <exception cref="RavenCompilationException">
    /// The generated Raven compilation contains errors.
    /// </exception>
    public static TDelegate Compile<TDelegate>(
        ExpressionSyntax expression,
        IEnumerable<MetadataReference>? references = null)
        where TDelegate : Delegate
    {
        ArgumentNullException.ThrowIfNull(expression);

        var delegateType = new StringBuilder();
        AppendType(delegateType, typeof(TDelegate));
        var source = $$"""
            class __RavenCompiledExpression {
                public static func Create() -> {{delegateType}} {
                    return {{expression.ToFullString()}}
                }
            }
            """;
        var syntaxTree = SyntaxTree.ParseText(source, path: "<runtime-compile>");
        var compilation = Compilation.Create(
                $"Raven.RuntimeCompilation.{Guid.NewGuid():N}",
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(RuntimeMetadataReferenceResolver.CreateReferences(references).ToArray());

        using var peStream = new MemoryStream();
        var emitResult = compilation.Emit(peStream);
        if (!emitResult.Success)
            throw new RavenCompilationException(emitResult.Diagnostics);

        peStream.Position = 0;
        var assembly = AssemblyLoadContext.Default.LoadFromStream(peStream);
        var createMethod = assembly
            .GetType("__RavenCompiledExpression", throwOnError: true)!
            .GetMethod("Create", BindingFlags.Public | BindingFlags.Static)
            ?? throw new MissingMethodException(
                "__RavenCompiledExpression",
                "Create");
        var compiled = createMethod.Invoke(null, null);
        return compiled is TDelegate result
            ? result
            : throw new InvalidCastException(
                $"The compiled Raven expression produced '{compiled?.GetType()}', not '{typeof(TDelegate)}'.");
    }

    private static void AppendType(StringBuilder builder, Type type)
    {
        if (type.GetElementType() is { } element)
        {
            AppendType(builder, element);
            if (type.IsArray)
                builder.Append('[').Append(',', type.GetArrayRank() - 1).Append(']');
            else if (type.IsPointer)
                builder.Append('*');
            return;
        }

        if (!type.IsGenericType)
        {
            builder.Append((type.FullName ?? type.Name).Replace('+', '.'));
            return;
        }

        var arguments = type.GetGenericArguments();
        AppendNamedType(builder, type, arguments, arguments.Length);
    }

    // Reflection puts the declaring type's arguments before the nested type's own arguments.
    private static void AppendNamedType(StringBuilder builder, Type type, Type[] arguments, int count)
    {
        var start = 0;
        if (type.DeclaringType is { } owner)
        {
            start = owner.TotalRuntimeArity();
            AppendNamedType(builder, owner, arguments, start);
            builder.Append('.');
        }
        else if (type.Namespace is { } ns)
        {
            builder.Append(ns).Append('.');
        }

        builder.Append(type.SimpleName());
        if (start == count)
            return;

        builder.Append('<');
        for (var i = start; i < count; i++)
        {
            if (i != start)
                builder.Append(", ");
            AppendType(builder, arguments[i]);
        }
        builder.Append('>');
    }
}

/// <summary>
/// Reports diagnostics produced while compiling Raven syntax at runtime.
/// </summary>
public sealed class RavenCompilationException : Exception
{
    internal RavenCompilationException(ImmutableArray<Diagnostic> diagnostics)
        : base(CreateMessage(diagnostics))
    {
        Diagnostics = diagnostics;
    }

    /// <summary>
    /// Gets the diagnostics produced by the failed runtime compilation.
    /// </summary>
    public ImmutableArray<Diagnostic> Diagnostics { get; }

    private static string CreateMessage(ImmutableArray<Diagnostic> diagnostics)
    {
        var builder = new StringBuilder("The Raven code could not be compiled.");
        foreach (var diagnostic in diagnostics)
        {
            if (diagnostic.Severity != DiagnosticSeverity.Error)
                continue;

            builder.AppendLine();
            builder.Append(diagnostic.GetDescription());
        }

        return builder.ToString();
    }
}
