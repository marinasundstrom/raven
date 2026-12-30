using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly record struct MethodIdentity(
    string? ModuleName,
    Guid ModuleVersionId,
    int MetadataToken,
    string? DeclaringTypeName,
    string Name,
    int GenericArity)
{
    public static MethodIdentity Create(MethodBase methodBase)
    {
        var method = methodBase switch
        {
            MethodInfo { IsGenericMethod: true, IsGenericMethodDefinition: false } generic => generic.GetGenericMethodDefinition(),
            _ => methodBase
        };

        var module = method.Module;
        var moduleName = module.ScopeName;

        var moduleVersionId = Guid.Empty;
        try
        {
            moduleVersionId = module.ModuleVersionId;
        }
        catch
        {
        }

        var metadataToken = 0;
        try
        {
            metadataToken = method.MetadataToken;
        }
        catch
        {
        }

        var genericArity = method is MethodInfo genericMethod
            ? genericMethod.GetGenericArguments().Length
            : 0;

        return new MethodIdentity(
            moduleName,
            moduleVersionId,
            metadataToken,
            method.DeclaringType?.FullName ?? method.DeclaringType?.Name,
            method.Name,
            genericArity);
    }
}
