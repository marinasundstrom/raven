using System;
using System.Collections.Generic;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class GenericParameterEmission
{
    internal static void Apply(CodeGenerator generator, TypeParameterSymbol parameter, GenericTypeParameterBuilder builder)
    {
        var kind = parameter.ConstraintKind;
        var constraints = parameter.ConstraintTypes;
        var attributes = parameter.Variance switch
        {
            VarianceKind.Out => GenericParameterAttributes.Covariant,
            VarianceKind.In => GenericParameterAttributes.Contravariant,
            _ => GenericParameterAttributes.None,
        };

        if ((kind & TypeParameterConstraintKind.ReferenceType) != 0)
            attributes |= GenericParameterAttributes.ReferenceTypeConstraint;

        var valueType = (kind & TypeParameterConstraintKind.ValueType) != 0;
        if (valueType)
            attributes |= GenericParameterAttributes.NotNullableValueTypeConstraint | GenericParameterAttributes.DefaultConstructorConstraint;

        if ((kind & TypeParameterConstraintKind.Constructor) != 0)
            attributes |= GenericParameterAttributes.DefaultConstructorConstraint;

        if ((kind & TypeParameterConstraintKind.AllowByRefLike) != 0)
            attributes |= GenericParameterAttributes.AllowByRefLike;

        builder.SetGenericParameterAttributes(attributes);
        var custom = parameter.GetAttributes();
        if (!custom.IsDefaultOrEmpty)
            generator.ApplyCustomAttributes(custom, builder.SetCustomAttribute);

        // Named constraints carry nullability independently of the parameter.
        if ((kind & TypeParameterConstraintKind.NotNull) != 0)
            generator.ApplyGenericParameterNullability(builder, 1);
        else if (!valueType && (kind & TypeParameterConstraintKind.ReferenceType) == 0)
            generator.ApplyGenericParameterNullability(builder, constraints.IsDefaultOrEmpty ? (byte)2 : (byte)0);

        Type? baseType = null;
        List<Type>? interfaces = null;
        if (!constraints.IsDefaultOrEmpty)
        {
            var seen = constraints.Length > 1 ? new HashSet<TypeSymbol>(SymbolEqualityComparer.Default) : null;
            foreach (var constraint in constraints)
            {
                if (seen is not null && !seen.Add(constraint))
                    continue;

                var runtime = TypeSymbolExtensionsForCodeGen.GetClrType(constraint, generator);
                if (constraint.TypeKind == TypeKind.Interface)
                {
                    interfaces ??= new List<Type>();
                    if (!interfaces.Contains(runtime))
                        interfaces.Add(runtime);
                }
                else
                {
                    baseType = runtime;
                }
            }
        }

        // C# emits a ValueType bound in addition to the special constraint flags.
        if (valueType && baseType is null)
            baseType = TypeSymbolExtensionsForCodeGen.GetClrType(generator.Compilation.GetSpecialType(SpecialType.System_ValueType), generator);

        if (baseType is not null)
            builder.SetBaseTypeConstraint(baseType);

        if (interfaces is not null)
            builder.SetInterfaceConstraints(interfaces.ToArray());
    }
}
