namespace System.Runtime.CompilerServices;

/// <summary>
/// Carries the permitted direct subtypes of a closed class or interface hierarchy.
/// </summary>
[AttributeUsage(AttributeTargets.Class | AttributeTargets.Interface, Inherited = false)]
public sealed class ClosedHierarchyAttribute(params Type[] permittedTypes) : Attribute
{
    public Type[] PermittedTypes { get; } = permittedTypes;
}
