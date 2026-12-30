using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private readonly record struct UnionCaseInput(SyntaxNode Syntax, string Name, Location Location, TypeSymbol Type,
        RefKind RefKind, ParameterDefaults.Evaluation DefaultValue, bool IsVarParams, bool HasImplicitName);

    private void RegisterUnionCases(UnionDeclarationSyntax declaration, UnionDeclarationBinder binder, SourceUnionSymbol symbol,
        ImmutableArray<MemberDeclarationSyntax> introducedMembers)
    {
        if (declaration.MemberTypes is { } memberTypes)
        {
            RegisterUnionMemberTypes(memberTypes, binder, symbol);
            return;
        }

        var ns = binder.CurrentNamespace.AsSourceNamespace() ?? symbol.ContainingNamespace.AsSourceNamespace();
        var cases = symbol.DeclaredCaseTypes.ToList();
        var types = symbol.MemberTypes.ToList();
        var payloads = symbol.PayloadFields.OfType<SourceFieldSymbol>().ToList();
        var kind = symbol.TypeKind == TypeKind.Struct ? TypeKind.Struct : TypeKind.Class;
        var baseType = GetUnionBaseType(kind);
        var known = symbol.TypeParameters.IsDefaultOrEmpty
            ? null
            : new HashSet<TypeParameterSymbol>(symbol.TypeParameters, SymbolEqualityComparer.Default);
        var members = declaration.Members;
        for (var i = 0; i < members.Count + introducedMembers.Length; i++)
        {
            var member = i < members.Count ? members[i] : introducedMembers[i - members.Count];
            if (member is not CaseDeclarationSyntax clause || TryGetUnionCaseSymbol(clause, out _))
                continue;

            var location = clause.GetLocation();
            var reference = clause.GetReference();
            var owner = new SourceUnionCaseTypeSymbol(clause.Identifier.ValueText, cases.Count, symbol,
                symbol.GetMetadataCaseContainer(), baseType, kind, symbol, symbol, ns, [location], [reference],
                symbol.DeclaredAccessibility);
            var inputs = BindUnionCaseInputs(clause, binder, symbol);
            Dictionary<TypeParameterSymbol, TypeSymbol>? map = null;
            TypeSymbol caseType = owner;
            if (known is not null && inputs.Length > 0)
            {
                var used = new List<TypeParameterSymbol>();
                var seen = new HashSet<TypeParameterSymbol>(SymbolEqualityComparer.Default);
                foreach (var input in inputs)
                    CollectUnionCaseTypeParameters(input.Type, known, used, seen);

                if (used.Count > 0)
                {
                    map = ProjectUnionCaseTypeParameters(owner, used, location, reference);
                    caseType = owner.Construct(used.Cast<TypeSymbol>().ToArray());
                }
            }

            SynthesizeUnionCaseConstructor(owner, inputs, map, location, reference);
            if (Compilation.Options.SynthesizeStructuralToString)
            {
                SynthesizeUnionToString(owner, location);
                SynthesizeUnionFormatHelper(owner, location);
            }

            RegisterUnionCaseSymbol(clause, owner);
            cases.Add(owner);
            types.Add(caseType);
            payloads.Add(RegisterUnionPayload(symbol, caseType, caseType, location, reference));
        }

        symbol.SetCases(cases);
        symbol.SetVariants(cases.Cast<TypeSymbol>());
        symbol.SetMemberTypes(types);
        symbol.SetPayloadFields(payloads);
    }

    private UnionCaseInput[] BindUnionCaseInputs(CaseDeclarationSyntax clause, UnionDeclarationBinder binder, SourceUnionSymbol symbol)
    {
        var count = clause.ParameterList?.Parameters.Count ?? clause.FieldClause?.Fields.Count ?? 0;
        if (count == 0)
            return [];

        var inputs = new UnionCaseInput[count];
        var seenOptional = false;
        var display = $"{symbol.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat)}.{clause.Identifier.ValueText}";
        if (clause.ParameterList is { } list)
        {
            var parameters = list.Parameters;
            var unnamed = parameters[0].Identifier.IsMissing;
            var mixed = false;
            for (var i = 0; i < count; i++)
            {
                var syntax = parameters[i];
                var identifier = syntax.Identifier;
                if (!mixed && identifier.IsMissing != unnamed)
                {
                    _declarationDiagnostics.ReportUnionCasePayloadStyleMixed(clause.Identifier.ValueText, list.GetLocation());
                    mixed = true;
                }

                var keyword = syntax.BindingKeyword;
                if (keyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
                    _declarationDiagnostics.ReportParameterBindingKeywordNotAllowed(keyword.Text, identifier.ValueText, keyword.GetLocation());

                var typeSyntax = syntax.TypeAnnotation?.Type;
                var refKind = ParameterSyntaxUtilities.GetRefKind(syntax);
                var name = UnionFacts.GetCaseParameterName(identifier.ValueText, i, count);
                var location = identifier.IsMissing ? typeSyntax?.GetLocation() ?? syntax.GetLocation() : identifier.GetLocation();
                var bound = refKind.IsByRef && typeSyntax is ByRefTypeSyntax byRef ? byRef.ElementType : typeSyntax;
                var declared = bound is null ? Compilation.ErrorTypeSymbol
                    : binder.BindTypeSyntaxAndReport(bound, additionalDiagnostics: _declarationDiagnostics);
                var type = VariadicParameters.Normalize(Compilation, syntax, declared, name, binder.Diagnostics, out var variadic);
                TypeMemberBinder.ValidateTypeAccessibility(type, symbol.DeclaredAccessibility, symbol.ContainingType,
                    "union case", display, $"parameter '{name}'", _declarationDiagnostics, typeSyntax?.GetLocation() ?? location);
                var value = ParameterDefaults.Process(syntax, type, name, binder.Diagnostics, ref seenOptional, context: binder);
                inputs[i] = new UnionCaseInput(syntax, name, location, type, refKind, value, variadic, identifier.IsMissing);
            }
        }
        else if (clause.FieldClause is { } fields)
        {
            var index = 0;
            foreach (var field in fields.Fields)
            {
                var name = field.Identifier.ValueText;
                var location = field.Identifier.GetLocation();
                var typeSyntax = field.TypeAnnotation.Type;
                var type = binder.BindTypeSyntaxAndReport(typeSyntax, additionalDiagnostics: _declarationDiagnostics);
                TypeMemberBinder.ValidateTypeAccessibility(type, symbol.DeclaredAccessibility, symbol.ContainingType,
                    "union case", display, $"field '{name}'", _declarationDiagnostics, typeSyntax.GetLocation());
                var value = ParameterDefaults.Process(field.Initializer, type, name, location, binder.Diagnostics,
                    ref seenOptional, requireTrailingOptional: false, context: binder);
                inputs[index++] = new UnionCaseInput(field, name, location, type, RefKind.None, value, false, false);
            }
        }

        return inputs;
    }

    private void SynthesizeUnionCaseConstructor(SourceUnionCaseTypeSymbol owner, UnionCaseInput[] inputs,
        Dictionary<TypeParameterSymbol, TypeSymbol>? map, Location location, SyntaxReference reference)
    {
        var ns = owner.ContainingNamespace;
        var unit = Compilation.GetSpecialType(SpecialType.System_Unit);
        var constructor = new SourceMethodSymbol(".ctor", unit, ImmutableArray<SourceParameterSymbol>.Empty,
            owner, owner, ns, [location], [reference], isStatic: false, methodKind: MethodKind.Constructor,
            declaredAccessibility: Accessibility.Public);
        var parameters = new SourceParameterSymbol[inputs.Length];
        var stored = 0;
        for (var i = 0; i < inputs.Length; i++)
        {
            var input = inputs[i];
            var type = map is null ? input.Type : SubstituteTypeParameters(input.Type, map);
            var syntaxReference = input.Syntax.GetReference();
            var value = input.DefaultValue;
            var parameter = new SourceParameterSymbol(input.Name, type, constructor, owner, ns, [input.Location],
                [syntaxReference], input.RefKind, value.HasExplicitDefaultValue, value.ExplicitDefaultValue,
                input.RefKind is RefKind.Ref or RefKind.Out, input.IsVarParams, hasImplicitName: input.HasImplicitName);
            parameters[i] = parameter;
            if (input.RefKind == RefKind.None)
            {
                SynthesizeUnionCaseProperty(owner, parameter, input.Syntax.GetLocation(), syntaxReference);
                stored++;
            }
        }

        constructor.SetParameters(parameters);
        owner.SetConstructorParameters(parameters);
        if (stored == 0)
            return;

        var method = new SourceMethodSymbol("Deconstruct", unit, ImmutableArray<SourceParameterSymbol>.Empty,
            owner, owner, ns, [], [], isStatic: false, methodKind: MethodKind.Ordinary,
            declaredAccessibility: Accessibility.Public);
        var outputs = new SourceParameterSymbol[stored];
        var index = 0;
        foreach (var parameter in parameters)
        {
            if (parameter.RefKind != RefKind.None)
                continue;

            var name = UnionFacts.GetCasePropertyName(parameter.Name);
            outputs[index++] = new SourceParameterSymbol(name, parameter.Type, method, owner, ns,
                [location], [reference], refKind: RefKind.Out);
        }

        method.SetParameters(outputs);
    }

    private static void SynthesizeUnionCaseProperty(SourceUnionCaseTypeSymbol owner, SourceParameterSymbol parameter,
        Location location, SyntaxReference reference)
    {
        var ns = owner.ContainingNamespace;
        var type = parameter.Type;
        var name = UnionFacts.GetCasePropertyName(parameter.Name);
        var field = new SourceFieldSymbol($"<{parameter.Name}>k__BackingField", type, isStatic: false,
            isMutable: parameter.IsMutable, isConst: false, constantValue: null, owner, owner, ns,
            [location], [reference], new BoundParameterAccess(parameter), declaredAccessibility: Accessibility.Private);
        var property = new SourcePropertySymbol(name, type, owner, owner, ns, [location], [reference],
            declaredAccessibility: Accessibility.Public);
        var getter = new SourceMethodSymbol($"get_{name}", type, ImmutableArray<SourceParameterSymbol>.Empty,
            property, owner, ns, [location], [reference], isStatic: false, methodKind: MethodKind.PropertyGet,
            declaredAccessibility: Accessibility.Public);
        property.SetBackingField(field);
        property.MarkSynthesizedBackingFieldAccessors();
        property.SetAccessors(getter, null);
    }
}
