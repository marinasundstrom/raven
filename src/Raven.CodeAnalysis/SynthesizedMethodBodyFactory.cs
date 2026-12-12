using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface MethodBodyFactoryServices : RecordHashServices, RecordEqualityServices, RecordDisplayServices, UnionDisplayServices
{
    string RecordCloneMethodName { get; }
}

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundBlockStatement? CreateBody(MethodBodyFactoryServices services, MethodSymbol method)
    {
        var name = method.Name;
        var kind = method.MethodKind;
        if (name == SynthesizedUnionMethodNames.FormatValueHelper &&
            method.IsStatic &&
            method.Parameters.Length == 1 &&
            method.Parameters[0].Type.SpecialType == SpecialType.System_Object &&
            method.ReturnType.SpecialType == SpecialType.System_String)
        {
            return CreateReflectionFreeUnionFormatValueHelperBody(services, method);
        }

        if (kind is MethodKind.PropertyGet or MethodKind.PropertySet or MethodKind.InitOnly &&
            method.ContainingSymbol is SourcePropertySymbol { IsAutoProperty: true, BackingField: SourceFieldSymbol } autoProperty)
        {
            return CreateAutoPropertyAccessorBody(services, method, autoProperty);
        }

        if (name == "TryGetValue" &&
            method.Parameters.Length == 1 &&
            method.Parameters[0].RefKind == RefKind.Out &&
            method.ReturnType.SpecialType == SpecialType.System_Boolean &&
            method.DeclaringSyntaxReferences.IsDefaultOrEmpty &&
            TryGetSourceDiscriminatedUnionDefinition(method.ContainingType) is { } tryGetUnion)
        {
            return CreateUnionTryGetValueBody(services, method, tryGetUnion, method.Parameters[0]);
        }

        if (kind == MethodKind.Constructor &&
            method.DeclaringSyntaxReferences.IsDefaultOrEmpty &&
            TryGetSourceDiscriminatedUnionDefinition(method.ContainingType) is { } constructorUnion)
        {
            return CreateUnionCarrierConstructorBody(services, method, constructorUnion);
        }

        if (name == services.RecordCloneMethodName &&
            method.Parameters.IsEmpty &&
            method.ContainingType is { IsValueType: false } owner &&
            TryGetSourceNamedTypeDefinition(owner) is { IsRecord: true })
        {
            return CreateRecordCloneBody(owner);
        }

        if (kind == MethodKind.Constructor &&
            method.DeclaringSyntaxReferences.IsDefaultOrEmpty &&
            TryGetSourceNamedTypeDefinition(method.ContainingType) is { IsRecord: true } recordNominalType &&
            method.Parameters.Length == 1 &&
            SymbolEqualityComparer.Default.Equals(method.Parameters[0].Type, method.ContainingType))
        {
            return CreateRecordCopyConstructorBody(services, method, recordNominalType);
        }

        if (kind == MethodKind.Constructor &&
            TryGetUnionCaseType(method.ContainingType) is not null)
        {
            return CreateUnionCaseConstructorBody(services, method);
        }

        if (kind == MethodKind.PropertyGet &&
            method.ContainingSymbol is SourcePropertySymbol { Name: "Value" } &&
            method.ContainingType is SourceUnionSymbol unionValueType)
        {
            return CreateUnionValuePropertyGetterBody(services, method, unionValueType);
        }

        if (kind == MethodKind.PropertyGet &&
            method.ContainingSymbol is SourcePropertySymbol { Name: "HasValue" } &&
            method.ContainingType is SourceUnionSymbol unionHasValueType)
        {
            return CreateUnionHasValuePropertyGetterBody(services, method, unionHasValueType);
        }

        if (kind == MethodKind.PropertyGet &&
            TryGetSynthesizableUnionCaseProperty(method) is { } unionCaseProperty)
        {
            return CreateUnionCasePropertyGetterBody(method, unionCaseProperty);
        }

        if (name == "Deconstruct" && kind == MethodKind.Ordinary &&
            method.ReturnType.SpecialType == SpecialType.System_Unit &&
            method.DeclaringSyntaxReferences.IsDefaultOrEmpty)
        {
            if (TryGetUnionCaseType(method.ContainingType) is { } deconstructCase)
                return CreateUnionCaseDeconstructBody(services, method, deconstructCase);

            if (TryGetSourceNamedTypeDefinition(method.ContainingType) is { } nominalType)
            {
                var properties = GetNominalDeconstructProperties(nominalType);
                if (!properties.IsDefaultOrEmpty || nominalType.IsRecord && method.Parameters.IsEmpty)
                    return CreateNominalDeconstructBody(services, method, properties);
            }
        }

        if (name == "PrintMembers" && method.Parameters.Length == 1 &&
            method.ReturnType.SpecialType == SpecialType.System_Boolean &&
            !HasMethodDeclarationSyntax(method) &&
            method.ContainingType is SourceNamedTypeSymbol { IsRecord: true } printRecord)
        {
            return CreateRecordPrintMembersBody(services, method, printRecord);
        }

        if (name == nameof(object.ToString) &&
            method.Parameters.Length == 0 &&
            method.ReturnType.SpecialType == SpecialType.System_String &&
            !HasMethodDeclarationSyntax(method))
        {
            return method.ContainingType switch
            {
                SourceNamedTypeSymbol { IsRecord: true } recordType => CreateRecordToStringBody(services, method, recordType),
                SourceUnionSymbol unionSymbol => CreateUnionToStringBody(services, method, unionSymbol),
                SourceUnionCaseTypeSymbol caseSymbol => CreateUnionCaseToStringBody(services, method, caseSymbol),
                _ => null
            };
        }

        if (name == nameof(object.GetHashCode) &&
            method.Parameters.Length == 0 &&
            method.ReturnType.SpecialType == SpecialType.System_Int32 &&
            method.DeclaringSyntaxReferences.IsDefaultOrEmpty &&
            TryGetSourceNamedTypeDefinition(method.ContainingType) is { IsRecord: true } hashRecordType)
        {
            return CreateRecordGetHashCodeBody(services, method, hashRecordType);
        }

        if (name == "get_EqualityContract" && kind == MethodKind.PropertyGet &&
            method.DeclaringSyntaxReferences.IsDefaultOrEmpty &&
            method.ContainingType is { } contractOwner &&
            TryGetSourceNamedTypeDefinition(contractOwner) is { IsRecord: true, IsValueType: false })
        {
            return new BoundBlockStatement([new BoundReturnStatement(
                new BoundTypeOfExpression(contractOwner, services.GetSpecialType(SpecialType.System_Type)))]);
        }

        if (name == nameof(object.Equals) &&
            method.Parameters.Length == 1 &&
            method.ReturnType.SpecialType == SpecialType.System_Boolean &&
            method.DeclaringSyntaxReferences.IsDefaultOrEmpty &&
            TryGetSourceNamedTypeDefinition(method.ContainingType) is { IsRecord: true } equalsRecordType)
        {
            var parameterType = method.Parameters[0].Type.GetNonNullableType();
            if (parameterType.SpecialType == SpecialType.System_Object)
            {
                return CreateRecordObjectEqualsBody(services, method, equalsRecordType);
            }

            if (SymbolEqualityComparer.Default.Equals(parameterType, method.ContainingType))
            {
                return CreateRecordTypedEqualsBody(services, method, equalsRecordType);
            }

            if (method.IsOverride && method.ContainingType is { } equalsOwner &&
                SymbolEqualityComparer.Default.Equals(parameterType, equalsOwner.BaseType))
            {
                return new BoundBlockStatement([new BoundReturnStatement(CreateRecordVirtualEqualsInvocation(services,
                    new BoundSelfExpression(equalsOwner), new BoundParameterAccess(method.Parameters[0])))]);
            }
        }

        if (kind == MethodKind.UserDefinedOperator &&
            method.Parameters.Length == 2 &&
            method.ReturnType.SpecialType == SpecialType.System_Boolean &&
            method.DeclaringSyntaxReferences.IsDefaultOrEmpty &&
            TryGetSourceNamedTypeDefinition(method.ContainingType) is { IsRecord: true } operatorRecordType &&
            SymbolEqualityComparer.Default.Equals(method.Parameters[0].Type.GetNonNullableType(), method.ContainingType) &&
            SymbolEqualityComparer.Default.Equals(method.Parameters[1].Type.GetNonNullableType(), method.ContainingType))
        {
            return name switch
            {
                "op_Equality" => CreateRecordEqualityOperatorBody(services, method, operatorRecordType),
                "op_Inequality" => CreateRecordInequalityOperatorBody(services, method),
                _ => null
            };
        }

        return null;
    }

    private static bool HasMethodDeclarationSyntax(MethodSymbol method)
    {
        foreach (var reference in method.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is MethodDeclarationSyntax)
                return true;
        }

        return false;
    }
}
