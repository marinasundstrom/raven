using System;
using System.Reflection;
using System.Reflection.Emit;
using System.Text;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class AsyncInvestigationEmission
{
    internal static string? Label(ExpressionGenerator host, FieldSymbol field)
    {
        var options = host.Compilation.Options.AsyncInvestigation;
        if (!options.IsEnabled || field.IsStatic)
            return null;

        var definition = field is SubstitutedFieldSymbol projected ? projected.OriginalField : field;
        if (definition is not SourceFieldSymbol { ContainingType: SynthesizedAsyncStateMachineTypeSymbol machine })
            return null;

        var name = definition.Name;
        if (name is not ("_state" or "_builder") && !name.StartsWith("<>awaiter", StringComparison.Ordinal))
            return null;

        var step = options.StepLabel;
        if (options.PointerLabelScope == AsyncInvestigationPointerLabelScope.IncludeAsyncMethodName)
        {
            var qualifier = Qualifier(machine.AsyncMethod.Name);
            if (qualifier.Length != 0)
                return $"{step}/{qualifier}:{name}";
        }
        return $"{step}:{name}";
    }

    private static string Qualifier(string name)
    {
        for (var i = 0; i < name.Length; i++)
        {
            if (Allowed(name[i]))
                continue;

            var builder = new StringBuilder(name.Length);
            builder.Append(name, 0, i);
            for (; i < name.Length; i++)
                builder.Append(Allowed(name[i]) ? name[i] : '_');
            return builder.ToString().Trim('_');
        }
        return name.Trim('_');
    }

    private static bool Allowed(char ch) => char.IsLetterOrDigit(ch) || ch is '_' or '.';

    // Consume one managed field address. The label is data, never a composite format.
    internal static void Log(ExpressionGenerator host, string label, string operation)
    {
        var il = host.ILGenerator;
        var pointer = host.AsyncInvestigationPointer;
        il.Emit(OpCodes.Conv_U);
        il.Emit(OpCodes.Conv_U8);
        il.Emit(OpCodes.Stloc, pointer);
        il.Emit(OpCodes.Ldstr, "{0}:" + operation + " -> 0x{1:x}");
        il.Emit(OpCodes.Ldstr, label);
        il.Emit(OpCodes.Ldloc, pointer);
        il.Emit(OpCodes.Box, typeof(ulong));
        il.Emit(OpCodes.Call, Members.WriteLine);
    }

    private static class Members
    {
        internal static readonly MethodInfo WriteLine = typeof(Console).GetMethod(nameof(Console.WriteLine),
            [typeof(string), typeof(object), typeof(object)])
            ?? throw new InvalidOperationException("Missing Console.WriteLine(string, object, object).");
    }
}
