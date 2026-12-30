using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundBlockStatement CreateUnionToStringBody(
        UnionDisplayServices services, MethodSymbol method, SourceUnionSymbol unionSymbol)
    {
        var statements = ImmutableArray.CreateBuilder<BoundStatement>();
        var receiver = new BoundSelfExpression(method.ContainingType!);
        foreach (var candidate in unionSymbol.DeclaredCaseTypes)
        {
            if (candidate is not SourceUnionCaseTypeSymbol item)
                continue;

            var field = UnionFieldUtilities.GetRequiredPayloadField(unionSymbol, item);
            var text = CreateUnionCaseDisplay(services, method, item, new BoundFieldAccess(receiver, field));
            statements.Add(new BoundIfStatement(
                CreateUnionTagEquality(services, method, unionSymbol, item.Ordinal),
                new BoundReturnStatement(text)));
        }

        if (statements.Count == 0)
        {
            var fields = GetUnionPayloadFields(unionSymbol);
            for (var index = 0; index < fields.Length; index++)
            {
                var value = new BoundFieldAccess(receiver, fields[index]);
                var text = ConcatSequence(services, [
                    CreateStringLiteral(services, unionSymbol.Name + "("),
                    FormatUnionValue(services, method, value),
                    CreateStringLiteral(services, ")")
                ]);
                statements.Add(new BoundIfStatement(
                    CreateUnionTagEquality(services, method, unionSymbol, index),
                    new BoundReturnStatement(text)));
            }
        }

        statements.Add(new BoundReturnStatement(CreateStringLiteral(services, "<Uninitialized>")));
        return new BoundBlockStatement(statements.DrainToImmutable());
    }

    internal static BoundBlockStatement CreateUnionCaseToStringBody(
        UnionDisplayServices services, MethodSymbol method, SourceUnionCaseTypeSymbol item)
    {
        var text = CreateUnionCaseDisplay(services, method, item, new BoundSelfExpression(method.ContainingType!));
        return new BoundBlockStatement([new BoundReturnStatement(text)]);
    }

    private static BoundExpression CreateUnionCaseDisplay(
        UnionDisplayServices services, MethodSymbol method, SourceUnionCaseTypeSymbol item, BoundExpression receiver)
    {
        var name = item.Union.Name + "." + item.Name;
        var owner = receiver.Type as NamedTypeSymbol;
        var parameters = owner is UnionCaseTypeSymbol constructed && !constructed.ConstructorParameters.IsDefaultOrEmpty
            ? constructed.ConstructorParameters
            : item.ConstructorParameters;
        if (parameters.IsDefaultOrEmpty)
            return CreateStringLiteral(services, name);

        var members = new List<(PropertySymbol Property, TypeSymbol DeclaredType)>(parameters.Length);
        foreach (var parameter in parameters)
        {
            if (parameter.RefKind != RefKind.None || parameter.Type is null)
                continue;

            var propertyName = UnionFacts.GetCasePropertyName(parameter.Name);
            if (item.GetMembers(propertyName).OfType<PropertySymbol>().FirstOrDefault() is not SourcePropertySymbol property)
                continue;

            var resolved = owner is null || ReferenceEquals(owner, item)
                ? property
                : owner.GetMembers(property.Name).OfType<PropertySymbol>().FirstOrDefault() ?? property;
            members.Add((resolved, parameter.Type));
        }

        if (members.Count == 0)
            return CreateStringLiteral(services, name);

        BoundExpression result = CreateStringLiteral(services, name + "(");
        var first = true;
        foreach (var (property, declaredType) in members)
        {
            if (property.GetMethod is null)
                continue;

            var prefix = first ? "" : ", ";
            if (members.Count > 1 && !string.IsNullOrEmpty(property.Name))
                prefix += property.Name + "=";
            if (prefix.Length != 0)
                result = CreateStringConcat(services, result, CreateStringLiteral(services, prefix));

            var access = CreatePropertyGetterAccess(receiver, property);
            result = CreateStringConcat(services, result, FormatUnionValue(services, method, access, declaredType));
            first = false;
        }

        return CreateStringConcat(services, result, CreateStringLiteral(services, ")"));
    }
}
