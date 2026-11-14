using System.Reflection;

namespace Raven.CodeAnalysis.Symbols;

internal static class PEAccessibility
{
    public static Accessibility Map(MemberInfo? member) => member switch
    {
        MethodBase { IsPublic: true } => Accessibility.Public,
        MethodBase { IsFamily: true } => Accessibility.ProtectedAndProtected,
        MethodBase { IsAssembly: true } => Accessibility.Internal,
        MethodBase { IsFamilyOrAssembly: true } => Accessibility.ProtectedOrInternal,
        MethodBase { IsFamilyAndAssembly: true } => Accessibility.ProtectedAndInternal,
        MethodBase { IsPrivate: true } => Accessibility.Private,
        FieldInfo { IsPublic: true } => Accessibility.Public,
        FieldInfo { IsFamily: true } => Accessibility.ProtectedAndProtected,
        FieldInfo { IsAssembly: true } => Accessibility.Internal,
        FieldInfo { IsFamilyOrAssembly: true } => Accessibility.ProtectedOrInternal,
        FieldInfo { IsFamilyAndAssembly: true } => Accessibility.ProtectedAndInternal,
        FieldInfo { IsPrivate: true } => Accessibility.Private,
        PropertyInfo property => Combine(Map(property.GetMethod), Map(property.SetMethod)),
        EventInfo @event => Combine(Map(@event.AddMethod), Map(@event.RemoveMethod)),
        Type { IsNested: false, IsPublic: true } => Accessibility.Public,
        Type { IsNested: false } => Accessibility.Internal,
        Type { IsNestedPublic: true } => Accessibility.Public,
        Type { IsNestedFamily: true } => Accessibility.ProtectedAndProtected,
        Type { IsNestedAssembly: true } => Accessibility.Internal,
        Type { IsNestedFamORAssem: true } => Accessibility.ProtectedOrInternal,
        Type { IsNestedFamANDAssem: true } => Accessibility.ProtectedAndInternal,
        Type { IsNestedPrivate: true } => Accessibility.Private,
        _ => Accessibility.NotApplicable
    };

    private static Accessibility Combine(Accessibility first, Accessibility second)
    {
        if (first == second)
            return first;
        if (first == Accessibility.NotApplicable)
            return second;
        if (second == Accessibility.NotApplicable)
            return first;
        if (first == Accessibility.Public || second == Accessibility.Public)
            return Accessibility.Public;
        if (first is Accessibility.Private or Accessibility.ProtectedAndInternal)
            return second;
        if (second is Accessibility.Private or Accessibility.ProtectedAndInternal)
            return first;

        // Protected and internal are incomparable; their union is protected internal.
        return Accessibility.ProtectedOrInternal;
    }
}
