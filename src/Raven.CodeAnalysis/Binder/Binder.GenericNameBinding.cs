using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface GenericNameBindingServices : RecursiveTypeServices, SimpleNameLookupServices
{
    GenericTypeConstructionServices Construction { get; }
    bool SupportsFunctionReturnTypeProjection { get; }
    TypeSymbol UnitType { get; }
}

internal abstract partial class Binder
{
    internal static ResolveTypeResult BindGenericName<T>(GenericNameSyntax syntax, T context) where T : GenericNameBindingServices
    {
        var name = syntax.Identifier.ValueText;
        if (name == "ReturnType" && context.SupportsFunctionReturnTypeProjection)
            return BindReturnTypeProjection(syntax, context);

        var arity = TypeNameSyntaxFacts.Arity(syntax);
        var definition = context.LookupAccessibleType(name, arity);
        if (definition is null)
        {
            var lookup = context.LookupImportedType(name, arity);
            if (lookup.IsAmbiguous)
                return Ambiguous(context.ErrorTypeSymbol, syntax, lookup.Candidates);
            definition = lookup.Definition;
        }

        return definition is null
            ? Fail(context.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.GenericTypeNotFound)
            : BindGenericDefinition(definition, syntax.TypeArgumentList, context);
    }

    private static ResolveTypeResult BindGenericDefinition<T>(NamedTypeSymbol definition, TypeArgumentListSyntax list, T context)
        where T : GenericNameBindingServices
    {
        if (TypeNameSyntaxFacts.HasOmittedTypeArguments(list))
            return NamedResult(definition);

        var result = BindTypeArguments(list, context);
        return result.Failure ?? ConstructGeneric(context.Construction, definition, result.Arguments);
    }

    private static TypeArgumentResolution BindTypeArguments<T>(TypeArgumentListSyntax list, T context) where T : RecursiveTypeServices
    {
        var arguments = list.Arguments;
        var count = arguments.Count;
        var builder = new TypeArgumentBuilder(count);
        for (var i = 0; i < count; i++)
        {
            var syntax = arguments[i].Type;
            builder.Add(syntax, context.Resolve(syntax));
        }

        return builder.Finish(context);
    }

    private static ResolveTypeResult BindReturnTypeProjection<T>(GenericNameSyntax syntax, T context) where T : GenericNameBindingServices
    {
        var list = syntax.TypeArgumentList;
        var arguments = list.Arguments;
        if (arguments.Count != 1)
        {
            // Preserve nested diagnostics before reporting a malformed projection.
            return BindTypeArguments(list, context).Failure
                ?? Fail(context.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.GenericTypeNotFound);
        }

        var argument = arguments[0].Type;
        var result = context.Resolve(argument);
        if (!result.Success)
        {
            var failures = new ResolutionFailures();
            failures.AddArgument(argument, result);
            return failures.Finish(context.ErrorTypeSymbol);
        }

        var operand = result.ResolvedType;
        if (operand is StructuralFunctionTypeSymbol function)
        {
            var returnType = function.ReturnType;
            return new ResolveTypeResult { ResolvedType = returnType.SpecialType == SpecialType.System_Void ? context.UnitType : returnType };
        }

        if (operand is TypeParameterSymbol parameter && parameter.ConstraintKind.HasFlag(TypeParameterConstraintKind.FunctionType))
            return new ResolveTypeResult { ResolvedType = new FunctionReturnTypeSymbolImplementation(operand, context.UnitType) };

        return Fail(context.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.GenericTypeNotFound);
    }
}
