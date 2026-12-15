using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface PositionalPatternServices : DeconstructPatternServices
{
    MethodSymbol? FindMethod(TypeSymbol input, int count);
    ImmutableArray<TypeSymbol> GetElementTypes(TypeSymbol input);
    TypeSymbol CreateTuple((string? name, TypeSymbol type)[] elements);
    string DisplayType(TypeSymbol input);
    BoundPattern BindArgument(PatternSyntax syntax, TypeSymbol? expected);
    BoundPattern BindVariable(VariableDesignationSyntax syntax, TypeSymbol? expected, bool isMutable, bool assignment);
}

internal static class PositionalPatternBinding
{
    internal static BoundPattern Bind(PositionalPatternServices services, DiagnosticBag diagnostics,
        PositionalPatternSyntax syntax, TypeSymbol? input, SyntaxKind? keyword)
    {
        var elements = syntax.Elements;
        var count = elements.Count;
        if (input is { TypeKind: not TypeKind.Error } && services.FindMethod(input, count) is { } method)
            return DeconstructPatternBinding.Bind(services, diagnostics, elements, method, input, null, syntax.Designation, keyword);

        var types = ExpectedTypes(services, diagnostics, syntax, input, count, keyword is not null);
        var bound = ImmutableArray.CreateBuilder<BoundPattern>(count);
        var fields = new (string?, TypeSymbol)[count];
        for (var i = 0; i < count; i++)
        {
            var element = elements[i];
            var expected = i < types.Length ? types[i] : null;
            var child = services.BindElement(element, expected, keyword, true);
            bound.Add(child);
            var name = keyword is null && element.NameColon?.Name is IdentifierNameSyntax label && !label.Identifier.IsMissing
                ? label.Identifier.ValueText : null;
            fields[i] = (name, child.Type ?? services.ErrorType);
        }

        var tuple = services.CreateTuple(fields);
        var designator = keyword is null ? services.BindDesignation(syntax.Designation, input ?? tuple) : null;
        return new BoundPositionalPattern(tuple, bound.MoveToImmutable(), designator);
    }

    internal static BoundPattern BindVariables(PositionalPatternServices services, DiagnosticBag diagnostics,
        ParenthesizedVariableDesignationSyntax syntax, TypeSymbol input, bool isMutable, bool assignment)
    {
        var variables = syntax.Variables;
        var count = variables.Count;
        if (input.TypeKind != TypeKind.Error && services.FindMethod(input, count) is { } method)
        {
            var parameters = method.Parameters;
            var offset = method.IsExtensionMethod ? 1 : 0;
            var outputs = parameters.Length - offset;
            var arguments = ImmutableArray.CreateBuilder<BoundPattern>(outputs);
            for (var i = 0; i < count; i++)
            {
                var variable = variables[i];
                var expected = i < outputs ? services.AccessibleType(parameters[i + offset].Type, variable.GetLocation()) : services.ErrorType;
                var argument = services.BindVariable(variable, expected, isMutable, true);
                if (i < outputs)
                    arguments.Add(argument);
            }

            var location = count < outputs && count > 0 ? variables[0].GetLocation() : Location.None;
            FillMissing(services, arguments, parameters, offset, location);
            var receiver = offset == 0 ? method.ContainingType! : parameters[0].Type;
            return new BoundDeconstructPattern(input, receiver, null, method, arguments.MoveToImmutable(), null);
        }

        var types = ExpectedTypes(services, diagnostics, syntax, input, count, assignment);
        var bound = ImmutableArray.CreateBuilder<BoundPattern>(count);
        var fields = new (string?, TypeSymbol)[count];
        for (var i = 0; i < count; i++)
        {
            var expected = i < types.Length ? types[i] : null;
            var child = services.BindVariable(variables[i], expected, isMutable, assignment);
            bound.Add(child);
            fields[i] = (null, child.Type ?? services.ErrorType);
        }

        return new BoundPositionalPattern(services.CreateTuple(fields), bound.MoveToImmutable());
    }

    private static ImmutableArray<TypeSymbol> ExpectedTypes(PositionalPatternServices services, DiagnosticBag diagnostics,
        SyntaxNode syntax, TypeSymbol? input, int count, bool assignment)
    {
        if (input is null || input.TypeKind == TypeKind.Error)
            return ImmutableArray<TypeSymbol>.Empty;

        var types = services.GetElementTypes(input);
        if (types.IsDefaultOrEmpty)
        {
            if (assignment && count > 0)
                diagnostics.ReportPositionalDeconstructionRequiresDeconstructableType(services.DisplayType(input), syntax.GetLocation());
            return ImmutableArray<TypeSymbol>.Empty;
        }

        if (assignment && count != types.Length)
            diagnostics.ReportPositionalDeconstructionElementCountMismatch(count, types.Length, syntax.GetLocation());
        return types;
    }

    internal static BoundDeconstructPattern BindArguments(PositionalPatternServices services, ImmutableArray<PatternSyntax> arguments,
        MethodSymbol method, TypeSymbol input, TypeSymbol? narrowed, VariableDesignationSyntax? designation)
    {
        var parameters = method.Parameters;
        var offset = method.IsExtensionMethod ? 1 : 0;
        var outputs = parameters.Length - offset;
        var bound = ImmutableArray.CreateBuilder<BoundPattern>(outputs);
        for (var i = 0; i < arguments.Length; i++)
        {
            var syntax = arguments[i];
            var expected = i < outputs ? services.AccessibleType(parameters[i + offset].Type, syntax.GetLocation()) : null;
            var child = services.BindArgument(syntax, expected);
            if (i < outputs)
                bound.Add(child);
        }

        FillMissing(services, bound, parameters, offset, Location.None);
        var receiver = offset == 0 ? method.ContainingType! : parameters[0].Type;
        var designator = services.BindDesignation(designation, narrowed ?? input);
        return new BoundDeconstructPattern(input, receiver, narrowed, method, bound.MoveToImmutable(), designator);
    }

    private static void FillMissing(PositionalPatternServices services, ImmutableArray<BoundPattern>.Builder bound,
        ImmutableArray<ParameterSymbol> parameters, int offset, Location location)
    {
        while (bound.Count < parameters.Length - offset)
        {
            var type = services.AccessibleType(parameters[bound.Count + offset].Type, location);
            bound.Add(new BoundDiscardPattern(type, BoundExpressionReason.TypeMismatch));
        }
    }
}
