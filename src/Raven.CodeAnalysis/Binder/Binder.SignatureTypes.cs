namespace Raven.CodeAnalysis;

internal interface SignatureTypeServices
{
    Binder.ResolveTypeResult Resolve(TypeSyntax syntax);
    TypeSymbol ErrorTypeSymbol { get; }
    TypeSymbol CreateTuple((string? name, TypeSymbol type)[] elements);
    TypeSymbol CreateFunction(TypeSymbol[] parameters, TypeSymbol returnType);
}

internal abstract partial class Binder
{
    internal static ResolveTypeResult BindTuple<T>(TupleTypeSyntax tuple, T context) where T : SignatureTypeServices
    {
        var syntax = tuple.Elements;
        var elements = new (string? name, TypeSymbol type)[syntax.Count];
        var failures = new ResolutionFailures();
        for (var i = 0; i < elements.Length; i++)
        {
            var element = syntax[i];
            var type = element.Type;
            var result = context.Resolve(type);
            if (result.Success)
                elements[i] = (element.NameColon?.Name.Identifier.ValueText, result.ResolvedType);
            else
                failures.Add(type, TypeResolutionFailureKind.TupleElementFailed, result);
        }

        return failures.Any
            ? failures.Finish(context.ErrorTypeSymbol)
            : new ResolveTypeResult { ResolvedType = context.CreateTuple(elements) };
    }

    internal static ResolveTypeResult BindFunction<T>(FunctionTypeSyntax function, T context) where T : SignatureTypeServices
    {
        var list = function.ParameterList;
        var parameters = list?.Parameters ?? default;
        var single = list is null ? function.Parameter : null;
        var count = single is null ? parameters.Count : 1;
        var types = count == 0 ? [] : new TypeSymbol[count];
        var failures = new ResolutionFailures();
        for (var i = 0; i < count; i++)
        {
            var parameter = single ?? parameters[i];
            var result = context.Resolve(parameter);
            if (result.Success)
                types[i] = result.ResolvedType;
            else
                failures.Add(parameter, TypeResolutionFailureKind.FunctionParameterFailed, result);
        }

        var returnSyntax = function.ReturnType;
        var returnResult = context.Resolve(returnSyntax);
        if (!returnResult.Success)
            failures.Add(returnSyntax, TypeResolutionFailureKind.FunctionReturnFailed, returnResult);

        return failures.Any
            ? failures.Finish(context.ErrorTypeSymbol)
            : new ResolveTypeResult { ResolvedType = context.CreateFunction(types, returnResult.ResolvedType) };
    }
}
