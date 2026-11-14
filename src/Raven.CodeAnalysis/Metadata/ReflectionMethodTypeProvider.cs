using System;
using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

/// <summary>Reflection method registration and contextual type resolution.</summary>
internal interface ReflectionMethodTypeProvider : ReflectionParameterTypeProvider
{
    void RegisterMethodSymbol(MethodBase method, MethodSymbol symbol);

    TypeParameterSymbol ResolveMethodTypeParameter(Type type, MethodSymbol methodSymbol);

    MethodSymbol? ResolveMethodSymbol(MethodInfo methodInfo);
}
