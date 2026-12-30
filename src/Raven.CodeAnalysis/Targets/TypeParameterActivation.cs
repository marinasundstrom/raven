namespace Raven.CodeAnalysis.Targets;

internal static class TypeParameterActivation
{
    internal static MethodSymbol? Resolve(Compilation compilation, TypeParameterSymbol parameter)
    {
        if (compilation.Options.TargetPlatform != TargetPlatform.DotNet)
            return null;

        var activator = compilation.GetTypeByMetadataName("System.Activator");
        if (activator is null || !SymbolEqualityComparer.Default.Equals(activator.ContainingAssembly,
            compilation.GetSpecialType(SpecialType.System_Object).ContainingAssembly))
            return null;

        foreach (var member in activator.GetMembers("CreateInstance"))
        {
            if (member is MethodSymbol
                {
                    IsStatic: true, DeclaredAccessibility: Accessibility.Public,
                    Arity: 1, Parameters.Length: 0
                } method &&
                SymbolEqualityComparer.Default.Equals(method.ReturnType, method.TypeParameters[0]))
                return method.Construct(parameter);
        }

        return null;
    }
}
