# Inspecting nullable types in the compiler API

A nullable type has an underlying type and a .NET representation. Query both
when working at the boundary between Raven and .NET.

```csharp
if (type.TryGetNullableUnderlyingType(out var underlyingType))
{
    var projection = type.GetNullableAbiProjection();
    // AnnotatedUnderlyingType or NullableValueType
}
```

`GetNullableAbiProjection()` is total: it returns `None` for a non-nullable
type, `AnnotatedUnderlyingType` for nullable reference types and nullable
unconstrained type parameters, and `NullableValueType` for types represented as
`System.Nullable<T>`. ABI projection is not part of semantic symbol
identity. `SymbolEqualityComparer.Default` compares Raven nullability but treats
two nullable types with the same underlying semantic type as equal even when
their CLR projections differ. `SymbolEqualityComparer.IgnoringNullability`
additionally ignores the nullable decoration. Emitters and other CLR-boundary
consumers must query the projection explicitly.
