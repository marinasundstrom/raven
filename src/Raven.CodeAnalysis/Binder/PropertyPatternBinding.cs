using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Text;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface PropertyPatternServices : UnionMemberLookupServices
{
    TypeSymbol ObjectType { get; }
    TypeSymbol ErrorType { get; }
    Symbol ErrorSymbol { get; }
    bool CanMatch(TypeSymbol input, TypeSymbol target);
    IEnumerable<Symbol> Members(TypeSymbol receiver, string name);
    bool CanRead(Symbol member, Location location);
    TypeSymbol AccessibleType(TypeSymbol type, Location location);
    BoundPattern BindArgument(PatternSyntax syntax, TypeSymbol? expected);
    BoundDesignator? BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type);
}

internal static class PropertyPatternBinding
{
    internal static BoundPattern Bind(PropertyPatternServices services, DiagnosticBag diagnostics,
        PropertyPatternSyntax syntax, TypeSymbol? input)
    {
        if (syntax.Type is { } filter && input is not null &&
            UnionMemberPatternBinding.Resolve(services, filter, input) is { } target)
        {
            var inner = Bind(services, diagnostics, syntax, target.Member);
            return new BoundUnionMemberPattern(input, target.Member, target.Accessor, inner);
        }

        input ??= services.ObjectType;
        var properties = syntax.PropertyPatternClause.Properties;
        TypeSymbol? narrowed = null;
        if (syntax.Type is { } type)
        {
            narrowed = services.ResolveMemberType(type);
            if (narrowed.TypeKind != TypeKind.Error && input.TypeKind != TypeKind.Error && !services.CanMatch(input, narrowed))
                diagnostics.ReportPropertyPatternTypeMismatch(Display(input), Display(narrowed), type.GetLocation());
        }

        var receiver = (narrowed ?? input).GetNonNullableType();
        if (properties.Count == 0)
        {
            var capture = services.BindDesignation(syntax.Designation, receiver);
            return new BoundPropertyPattern(input, receiver, narrowed, capture, ImmutableArray<BoundPropertySubpattern>.Empty);
        }

        var bound = ImmutableArray.CreateBuilder<BoundPropertySubpattern>(properties.Count);
        if (narrowed is null && receiver is not ArrayTypeSymbol &&
            (receiver is not NamedTypeSymbol || receiver.TypeKind == TypeKind.Error || receiver.SpecialType == SpecialType.System_Object))
        {
            diagnostics.ReportPropertyPatternRequiresType(syntax.GetLocation());
            for (var i = 0; i < properties.Count; i++)
                bound.Add(Discard(services, BoundExpressionReason.TypeMismatch));

            var capture = services.BindDesignation(syntax.Designation, input);
            return new BoundPropertyPattern(input, services.ErrorType, null, capture,
                bound.MoveToImmutable(), BoundExpressionReason.MissingType);
        }

        var seen = properties.Count > 1 ? new HashSet<string>(StringComparer.Ordinal) : null;
        foreach (var property in properties)
        {
            if (seen is not null)
            {
                var name = PathName(property);
                if (name.Length != 0 && !seen.Add(name))
                    diagnostics.ReportDuplicatePropertyPatternMember(name, property.GetLocation());
            }

            bound.Add(BindPath(services, diagnostics, receiver, property, 0));
        }

        var designator = services.BindDesignation(syntax.Designation, receiver);
        return new BoundPropertyPattern(input, receiver, narrowed, designator, bound.MoveToImmutable());
    }

    private static string PathName(PropertySubpatternSyntax syntax)
    {
        var path = syntax.MemberPath;
        var last = syntax.NameColon.Name.Identifier.ValueText;
        if (path.Count == 0)
            return last;

        var builder = new StringBuilder();
        foreach (var segment in path)
            builder.Append(segment.Identifier.ValueText).Append('.');
        return builder.Append(last).ToString();
    }

    private static BoundPropertySubpattern BindPath(PropertyPatternServices services, DiagnosticBag diagnostics,
        TypeSymbol receiver, PropertySubpatternSyntax syntax, int index)
    {
        var path = syntax.MemberPath;
        var last = index == path.Count;
        var segment = last ? syntax.NameColon.Name : path[index];
        var location = segment.GetLocation();
        var name = segment.Identifier.ValueText;
        var member = Lookup(services, diagnostics, receiver, name, location);
        if (member is null || !services.CanRead(member, location))
            return Discard(services, BoundExpressionReason.NotFound);

        var type = member switch
        {
            PropertySymbol property => property.Type,
            FieldSymbol field => field.Type,
            _ => services.ErrorType
        };
        type = services.AccessibleType(type, location);
        if (last)
            return new BoundPropertySubpattern(member, type, services.BindArgument(syntax.Pattern, type));

        // A dotted path performs the same non-null test as an explicit nested property pattern.
        var nestedReceiver = type.GetNonNullableType();
        var child = BindPath(services, diagnostics, nestedReceiver, syntax, index + 1);
        var nested = new BoundPropertyPattern(type, nestedReceiver, null, null, ImmutableArray.Create(child));
        return new BoundPropertySubpattern(member, type, nested);
    }

    private static Symbol? Lookup(PropertyPatternServices services, DiagnosticBag diagnostics,
        TypeSymbol receiver, string name, Location location)
    {
        if (receiver is not (NamedTypeSymbol or ArrayTypeSymbol))
            return null;

        FieldSymbol? fallback = null;
        foreach (var member in services.Members(receiver, name))
        {
            if (member is PropertySymbol { IsStatic: false, GetMethod: not null, Parameters.Length: 0 })
                return member;
            if (member is FieldSymbol { IsStatic: false } field)
                fallback ??= field;
        }

        if (fallback is null)
            diagnostics.ReportPropertyPatternMemberNotFound(name, Display(receiver), location);
        return fallback;
    }

    private static BoundPropertySubpattern Discard(PropertyPatternServices services, BoundExpressionReason reason)
        => new(services.ErrorSymbol, services.ErrorType, new BoundDiscardPattern(services.ErrorType, reason));

    private static string Display(TypeSymbol type)
        => type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
}
