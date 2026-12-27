using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class MethodDefinitionEmission
{
    internal static void ApplyRuntimeAsyncFlag(Compilation compilation, MethodSymbol method, MethodBase definition)
    {
        if (!method.IsAsync || method.IsIterator || definition is not MethodBuilder builder ||
            !compilation.IsRuntimeAsyncEnabled ||
            AsyncReturnTypeUtilities.ExtractAsyncResultType(compilation, method.ReturnType) is null)
            return;

        builder.SetImplementationFlags(builder.GetMethodImplementationFlags() | MethodImplAttributes.Async);
    }

    internal static MethodAttributes Attributes(TypeGenerator host, MethodSymbol method,
        bool isInterface, bool isClosure, out bool interfaceDeclarationOnly)
    {
        // A closure inside an interface belongs to its emitted carrier.
        interfaceDeclarationOnly = isInterface && !HasInterfaceBody(method);
        var access = isClosure ? MethodAttributes.Public : method.DeclaredAccessibility switch
        {
            Accessibility.Public => MethodAttributes.Public,
            Accessibility.Internal => MethodAttributes.Assembly,
            Accessibility.ProtectedAndProtected => MethodAttributes.Family,
            Accessibility.ProtectedOrInternal => MethodAttributes.FamORAssem,
            Accessibility.ProtectedAndInternal => MethodAttributes.FamANDAssem,
            _ => MethodAttributes.Private
        };
        var attributes = MethodAttributes.HideBySig | access;
        if (method.IsStatic)
            attributes |= MethodAttributes.Static;

        if (method.MethodKind is MethodKind.PropertyGet or MethodKind.PropertySet or MethodKind.InitOnly
            or MethodKind.EventAdd or MethodKind.EventRemove or MethodKind.Conversion or MethodKind.UserDefinedOperator)
            attributes |= MethodAttributes.SpecialName;

        const MethodAttributes implementation = MethodAttributes.Virtual | MethodAttributes.Final | MethodAttributes.NewSlot;
        if (method.MethodKind == MethodKind.ExplicitInterfaceImplementation || !method.ExplicitInterfaceImplementations.IsDefaultOrEmpty)
            return attributes | implementation;

        if (isInterface)
        {
            if (interfaceDeclarationOnly)
                attributes |= MethodAttributes.Abstract | MethodAttributes.Virtual | MethodAttributes.NewSlot;
            else if (!method.IsStatic && method.DeclaredAccessibility != Accessibility.Private && !method.IsFinal)
                attributes |= MethodAttributes.Virtual | MethodAttributes.NewSlot;

            if ((attributes & MethodAttributes.Virtual) != 0 &&
                method.DeclaredAccessibility is Accessibility.Internal or Accessibility.ProtectedAndInternal)
                attributes |= MethodAttributes.CheckAccessOnOverride;

            return attributes;
        }

        if (!method.IsStatic && !method.IsAbstract && !method.IsVirtual && !method.IsOverride && host.ImplementsInterfaceMethod(method))
            return attributes | implementation;

        if (method.IsAbstract || method.IsVirtual)
        {
            attributes |= MethodAttributes.Virtual;
            if (method.IsAbstract)
                attributes |= MethodAttributes.Abstract;
            if (!method.IsOverride)
                attributes |= MethodAttributes.NewSlot;
        }

        if (method is SourceMethodSymbol { OverriddenMethod: { } overridden } &&
            host.Compilation.IsCovariantMethodReturn(overridden.ReturnType, method.ReturnType))
            attributes |= MethodAttributes.NewSlot;

        if (method.IsOverride && method.IsFinal)
            attributes |= MethodAttributes.Final;

        return attributes;
    }

    private static bool HasInterfaceBody(MethodSymbol method)
    {
        foreach (var reference in method.DeclaringSyntaxReferences)
        {
            var hasBody = reference.GetSyntax() switch
            {
                MethodDeclarationSyntax m => m.Body is not null || m.ExpressionBody is not null,
                FunctionStatementSyntax f => f.Body is not null || f.ExpressionBody is not null,
                OperatorDeclarationSyntax op => op.Body is not null || op.ExpressionBody is not null,
                ConversionOperatorDeclarationSyntax c => c.Body is not null || c.ExpressionBody is not null,
                AccessorDeclarationSyntax a => a.Body is not null || a.ExpressionBody is not null,
                PropertyDeclarationSyntax p => method.MethodKind == MethodKind.PropertyGet && p.ExpressionBody is not null,
                IndexerDeclarationSyntax i => method.MethodKind == MethodKind.PropertyGet && i.ExpressionBody is not null,
                _ => false
            };
            if (hasBody)
                return true;
        }

        return false;
    }

    internal static string MethodName(MethodSymbol method)
    {
        if (!string.IsNullOrWhiteSpace(method.Name))
            return method.Name;

        var references = method.DeclaringSyntaxReferences;
        var declaration = references.IsDefaultOrEmpty ? null : references[0].GetSyntax();
        if (method.MethodKind == MethodKind.Conversion && declaration is ConversionOperatorDeclarationSyntax conversion &&
            OperatorFacts.TryGetConversionOperatorMetadataName(conversion, out var name))
            return name;

        if (method.MethodKind == MethodKind.UserDefinedOperator && declaration is OperatorDeclarationSyntax op &&
            OperatorFacts.TryGetUserDefinedOperatorInfo(op, out var info))
            return info.MetadataName;

        return method.MetadataName;
    }
}
