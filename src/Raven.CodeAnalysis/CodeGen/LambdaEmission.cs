using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class LambdaEmission
{
    internal static void Emit(Generator host, BoundFunctionExpression expression, bool preserveResult)
    {
        if (expression.Symbol is not LambdaSymbol symbol)
            throw new InvalidOperationException("Lambda symbol missing.");
        if (symbol is SourceLambdaSymbol { IsExpressionTreeLambda: true })
            throw new InvalidOperationException("Expression-tree lambda reached delegate emission. Expected lowering to Expression.* APIs.");

        var owner = host.MethodGenerator.TypeGenerator;
        var method = owner.GetMethodGenerator(symbol);
        var source = symbol as SourceLambdaSymbol;
        var closure = source is null ? null : owner.EnsureLambdaClosure(source);
        if (method is null)
        {
            method = new MethodGenerator(owner, symbol, owner.CodeGen.ILBuilderFactory);
            if (closure is not null)
                method.SetLambdaClosure(closure);

            owner.Add(symbol, method);
            method.DefineMethodBuilder();
            if (source is not null)
                owner.CodeGen.AddMemberBuilder(source, method.MethodBase);
        }
        else if (closure is not null)
        {
            method.SetLambdaClosure(closure);
        }

        if (!method.HasEmittedBody)
            method.EmitLambdaBody(expression, closure);
        if (!preserveResult)
            return;

        if (method.MethodBase is not MethodInfo info)
            throw new InvalidOperationException("Expected a method-backed lambda.");
        var delegateType = expression.DelegateType ?? throw new InvalidOperationException("Lambda delegate type missing.");
        var runtime = CloseOpenDelegate(host.ResolveClrType(delegateType), info);
        if (closure is null && !owner.TryGetLambdaClosure(symbol, out closure))
            throw new InvalidOperationException("Missing closure information for lambda.");

        var constructor = owner.CodeGen.DelegateConstructors.Resolve(host, delegateType, runtime);
        var frame = closure.GetRuntimeType(owner.CodeGen);
        var projected = frame != closure.TypeBuilder;
        if (projected && info.DeclaringType == closure.TypeBuilder)
            info = TypeBuilder.GetMethod(frame, info);

        EmitClosure(host, closure, frame, expression);
        host.ILGenerator.Emit(OpCodes.Ldftn, info);
        host.ILGenerator.Emit(OpCodes.Newobj, constructor);
    }

    internal static void EmitClosure(Generator host, TypeGenerator.LambdaClosure closure, Type frame, BoundFunctionExpression? expression = null)
    {
        var projected = frame != closure.TypeBuilder;
        var il = host.ILGenerator;
        if (!host.MethodBodyGenerator.TryEmitLoadClosure(closure))
        {
            var local = il.DeclareLocal(frame);
            il.Emit(OpCodes.Newobj, projected ? TypeBuilder.GetConstructor(frame, closure.Constructor) : closure.Constructor);
            il.Emit(OpCodes.Stloc, local);
            foreach (var captured in closure.CapturedSymbols)
            {
                if (expression is not null && IsParameter(captured, expression))
                    continue;

                il.Emit(OpCodes.Ldloc, local);
                VariableAccessEmission.EmitCapturedValue(host, captured);
                var field = closure.GetField(captured);
                il.Emit(OpCodes.Stfld, projected ? TypeBuilder.GetField(frame, field) : field);
            }
            il.Emit(OpCodes.Ldloc, local);
        }
    }

    private static bool IsParameter(Symbol captured, BoundFunctionExpression expression)
    {
        foreach (var parameter in expression.Parameters)
        {
            if (SymbolEqualityComparer.Default.Equals(captured, parameter))
                return true;

            foreach (var left in captured.DeclaringSyntaxReferences)
            {
                foreach (var right in parameter.DeclaringSyntaxReferences)
                {
                    if (left.SyntaxTree == right.SyntaxTree && left.Span == right.Span)
                        return true;
                }
            }
        }
        return false;
    }

    internal static Type CloseOpenDelegate(Type runtime, MethodInfo method)
    {
        // A constructed delegate can legitimately contain enclosing generic parameters.
        if (!runtime.IsGenericTypeDefinition)
            return runtime;

        var parameters = method.GetParameters();
        var action = method.ReturnType == typeof(void);
        if (action && parameters.Length == 0)
            return typeof(Action);
        if (parameters.Length > 16)
            return runtime;

        var arity = parameters.Length + (action ? 0 : 1);
        var definition = Type.GetType((action ? "System.Action`" : "System.Func`") + arity, throwOnError: false);
        if (definition is null)
            return runtime;

        var arguments = new Type[arity];
        for (var i = 0; i < parameters.Length; i++)
        {
            var type = parameters[i].ParameterType;
            if (type.IsByRef)
                return runtime;
            arguments[i] = type;
        }
        if (!action)
            arguments[arity - 1] = method.ReturnType;
        return definition.MakeGenericType(arguments);
    }
}
