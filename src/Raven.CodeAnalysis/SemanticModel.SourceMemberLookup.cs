using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal void EnsureIndexedInterfaceHeader(InterfaceDeclarationSyntax declaration, SourceNamedTypeSymbol type)
    {
        if (MemberSignaturesDeclared || !type.Interfaces.IsDefaultOrEmpty || !_partialTypeHeadersBeingBound.Add(type))
            return;

        try
        {
            // Conversion and member lookup need the base list even before signatures are requested.
            if (GetBinderForIncrementalSemanticQuery(declaration) is InterfaceDeclarationBinder binder)
            {
                var bases = ResolveInterfaceBaseTypes(declaration, binder);
                if (!bases.IsDefaultOrEmpty)
                    type.SetInterfaces(TypeDeclarationBinder.MergeInterfaceSets(type.Interfaces, bases));
            }
        }
        finally
        {
            _partialTypeHeadersBeingBound.Remove(type);
        }
    }

    internal bool TryEnsureSourceTypeMemberSignatureDeclared(
        NamedTypeSymbol receiverType,
        string memberName,
        out NamedTypeSymbol ensuredReceiverType)
    {
        EnsureSourceBaseHeaderDeclared(receiverType);
        if (receiverType.TypeKind == TypeKind.Interface && !Compilation.SourceDeclarationsComplete &&
            GetSourceReceiver(receiverType) is not null)
        {
            foreach (var inherited in receiverType.AllInterfaces)
            {
                TryEnsureSourceTypeValueMemberSignatureDeclared(inherited, memberName, out _, out _);
                TryEnsureSourceTypeMethodSignaturesDeclared(inherited, memberName, out _, out _);
            }
        }

        ensuredReceiverType = receiverType;
        var ensured = false;

        if (TryEnsureSourceTypeValueMemberSignatureDeclared(receiverType, memberName, out var valueReceiverType, out _))
        {
            ensuredReceiverType = valueReceiverType;
            ensured = true;
        }

        if (TryEnsureSourceTypeMethodSignaturesDeclared(ensuredReceiverType, memberName, out var methodReceiverType, out _))
        {
            ensuredReceiverType = methodReceiverType;
            ensured = true;
        }

        return ensured;
    }

    private bool TryEnsureSourceTypeMethodSignaturesDeclared(
        NamedTypeSymbol receiverType,
        string memberName,
        out NamedTypeSymbol ensuredReceiverType,
        out ImmutableArray<MethodSymbol> methods)
    {
        ensuredReceiverType = receiverType;
        methods = ImmutableArray<MethodSymbol>.Empty;

        var sourceType = GetSourceReceiver(receiverType);
        if (sourceType is null)
            return false;

        foreach (var reference in sourceType.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is not TypeDeclarationSyntax declaration ||
                declaration.SyntaxTree is null)
            {
                continue;
            }

            var declarations = declaration.Members;
            var first = 0;
            while (first < declarations.Count && !MatchesMethod(declarations[first], memberName))
                first++;
            if (first == declarations.Count)
                continue;

            var declaringModel = PrepareMemberDeclaration(sourceType, declaration, declaration.SyntaxTree);
            var directMethods = ImmutableArray.CreateBuilder<MethodSymbol>();
            var directMethodKeys = new HashSet<string>(StringComparer.Ordinal);
            for (var index = first; index < declarations.Count; index++)
            {
                if (declarations[index] is not MethodDeclarationSyntax method || GetDeclaredMethodLookupName(method) != memberName)
                    continue;

                MemberSignatureDeclarationPass.DeclareMethodSignature(declaringModel, method);
                if (declaringModel.Compilation.TryGetMethodSymbol(method, out var declaredMethod) &&
                    directMethodKeys.Add(declaredMethod.GetShallowLookupIdentityKey()))
                {
                    directMethods.Add(declaredMethod);
                }
            }

            if (declaringModel.Compilation.TryGetDeclaredTypeSymbol(declaration, out var declaredType))
                ensuredReceiverType = ReconstructSourceReceiverType(receiverType, declaredType);

            methods = GetAvailableMethods(ensuredReceiverType, memberName);
            if (!methods.IsDefaultOrEmpty)
                return true;

            if (directMethods.Count > 0)
            {
                methods = directMethods.ToImmutable();
                return true;
            }
        }

        return false;
    }

    private bool TryEnsureSourceTypeValueMemberSignatureDeclared(
        NamedTypeSymbol receiverType,
        string memberName,
        out NamedTypeSymbol ensuredReceiverType,
        out ImmutableArray<Symbol> members)
    {
        ensuredReceiverType = receiverType;
        members = ImmutableArray<Symbol>.Empty;

        var sourceType = GetSourceReceiver(receiverType);
        if (sourceType is null)
            return false;

        foreach (var reference in sourceType.DeclaringSyntaxReferences)
        {
            // Indexed type lookup can publish an enum before its constants have
            // been declared. Complete the owning model's enum declarations just
            // as qualified namespace lookup does before inspecting its members.
            var syntax = reference.GetSyntax();
            if (syntax is EnumDeclarationSyntax { SyntaxTree: { } enumTree })
            {
                var enumModel = GetDeclaringSemanticModel(sourceType, enumTree);
                enumModel.EnsureMemberSignaturesDeclared();
                members = GetMemberCandidates(sourceType, memberName)
                    .Where(static member => member.CanBeReferencedByName && member is FieldSymbol)
                    .ToImmutableArray();
                if (!members.IsDefaultOrEmpty)
                    return true;
                continue;
            }

            if (syntax is not TypeDeclarationSyntax declaration || declaration.SyntaxTree is null)
                continue;

            var declarations = GetEffectiveTypeMembers(declaration);
            var first = 0;
            while (first < declarations.Length && !MatchesValueMember(declarations[first].EffectiveSyntax, memberName))
                first++;
            if (first == declarations.Length)
                continue;

            var declaringModel = PrepareMemberDeclaration(sourceType, declaration, declaration.SyntaxTree);
            var directMembers = ImmutableArray.CreateBuilder<Symbol>();
            for (var index = first; index < declarations.Length; index++)
            {
                var matchingMember = declarations[index].EffectiveSyntax;
                if (index != first && !MatchesValueMember(matchingMember, memberName))
                    continue;

                switch (matchingMember)
                {
                    case FieldDeclarationSyntax fieldDeclaration:
                        MemberSignatureDeclarationPass.DeclareFieldSignature(declaringModel, fieldDeclaration);
                        foreach (var declarator in fieldDeclaration.Declaration.Declarators)
                        {
                            if (string.Equals(declarator.Identifier.ValueText, memberName, StringComparison.Ordinal))
                            {
                                foreach (var candidate in sourceType.GetDeclaredMembersWithoutEnsuring(memberName))
                                {
                                    if (candidate is FieldSymbol field && SymbolDeclarationUtilities.HasDeclaringSpan(field, declarator))
                                        directMembers.Add(field);
                                }
                            }
                        }

                        break;
                    case PropertyDeclarationSyntax propertyDeclaration:
                        MemberSignatureDeclarationPass.DeclarePropertySignature(declaringModel, propertyDeclaration);
                        if (declaringModel.Compilation.TryGetPropertySymbol(propertyDeclaration, out var propertySymbol))
                            directMembers.Add(propertySymbol);

                        break;
                    case EventDeclarationSyntax eventDeclaration:
                        MemberSignatureDeclarationPass.DeclareEventSignature(declaringModel, eventDeclaration);
                        if (declaringModel.Compilation.TryGetEventSymbol(eventDeclaration, out var eventSymbol))
                            directMembers.Add(eventSymbol);

                        break;
                }
            }

            if (declaringModel.Compilation.TryGetDeclaredTypeSymbol(declaration, out var declaredType))
                ensuredReceiverType = ReconstructSourceReceiverType(receiverType, declaredType);

            members = GetMemberCandidates(ensuredReceiverType, memberName)
                .Where(static symbol => symbol.CanBeReferencedByName && symbol is FieldSymbol or PropertySymbol or EventSymbol)
                .ToImmutableArray();
            if (!members.IsDefaultOrEmpty)
                return true;

            if (directMembers.Count > 0)
            {
                members = directMembers.ToImmutable();
                return true;
            }
        }

        return false;
    }

    private static SourceNamedTypeSymbol? GetSourceReceiver(NamedTypeSymbol receiverType)
        => receiverType.GetNonNullableType() as SourceNamedTypeSymbol ??
            receiverType.ConstructedFrom as SourceNamedTypeSymbol;

    private static bool MatchesMethod(MemberDeclarationSyntax member, string name)
        => member is MethodDeclarationSyntax method && GetDeclaredMethodLookupName(method) == name;

    private static bool MatchesValueMember(MemberDeclarationSyntax member, string name)
    {
        switch (member)
        {
            case FieldDeclarationSyntax field:
                foreach (var declarator in field.Declaration.Declarators)
                {
                    if (declarator.Identifier.ValueText == name)
                        return true;
                }
                return false;
            case PropertyDeclarationSyntax property:
                return property.Identifier.ValueText == name;
            case EventDeclarationSyntax eventDeclaration:
                return eventDeclaration.Identifier.ValueText == name;
            default:
                return false;
        }
    }

    private SemanticModel PrepareMemberDeclaration(SourceNamedTypeSymbol sourceType, TypeDeclarationSyntax declaration, SyntaxTree tree)
    {
        var model = GetDeclaringSemanticModel(sourceType, tree);
        if (!Compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed)
            model.Compilation.EnsureSourceTypeDeclarationsDeclared();
        model.EnsureDeclarations();
        model.RegisterSourceReceiver(sourceType, declaration, tree);
        return model;
    }

    private void RegisterSourceReceiver(SourceNamedTypeSymbol sourceType, TypeDeclarationSyntax declaration, SyntaxTree tree)
    {
        if (Compilation.TryGetDeclaredTypeSymbol(declaration, out _))
            return;

        foreach (var reference in sourceType.DeclaringSyntaxReferences)
        {
            if (reference.SyntaxTree == tree && reference.Span == declaration.Span)
            {
                RegisterDeclaredTypeSymbol(declaration, sourceType);
                return;
            }
        }
    }

    private static string GetDeclaredMethodLookupName(MethodDeclarationSyntax method)
        => method.Identifier.Kind == SyntaxKind.SelfKeyword
            ? "Invoke"
            : method.Identifier.ValueText;

    private bool TryEnsureSourceTypeMemberSignaturesDeclared(
        NamedTypeSymbol receiverType,
        out NamedTypeSymbol ensuredReceiverType)
    {
        ensuredReceiverType = receiverType;

        var sourceType = GetSourceReceiver(receiverType);
        if (sourceType is null)
            return false;

        TypeDeclarationSyntax? declarationSyntax = null;
        foreach (var reference in sourceType.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is TypeDeclarationSyntax declaration)
            {
                declarationSyntax = declaration;
                break;
            }
        }
        if (declarationSyntax?.SyntaxTree is not { } tree)
            return false;

        var declaringModel = GetDeclaringSemanticModel(sourceType, tree);
        declaringModel.Compilation.EnsureSourceDeclarationsDeclared();
        declaringModel.RegisterSourceReceiver(sourceType, declarationSyntax, tree);

        var ensured = declaringModel.TryEnsureTypeMemberSignaturesDeclared(sourceType);
        if (declaringModel.Compilation.TryGetDeclaredTypeSymbol(declarationSyntax, out var declaredType))
            ensuredReceiverType = ReconstructSourceReceiverType(receiverType, declaredType);

        return ensured;
    }

    internal SemanticModel GetDeclaringSemanticModel(
        SourceNamedTypeSymbol sourceType,
        SyntaxTree syntaxTree)
    {
        var declaringCompilation = sourceType.ContainingAssembly is SourceAssemblySymbol sourceAssembly
            ? sourceAssembly.Compilation
            : Compilation;

        return ReferenceEquals(declaringCompilation, Compilation) &&
            ReferenceEquals(syntaxTree, SyntaxTree)
                ? this
                : declaringCompilation.GetSemanticModel(syntaxTree);
    }

    private static NamedTypeSymbol ReconstructSourceReceiverType(
        NamedTypeSymbol receiverType,
        SourceNamedTypeSymbol declaredType)
    {
        var typeArguments = TypeSubstitution.GetShallowTypeArguments(receiverType);
        if (typeArguments.Length != declaredType.TypeParameters.Length)
        {
            return declaredType;
        }

        if (receiverType.ContainingType is { } containingType &&
            declaredType.ContainingType is not null)
        {
            var substitutions = new Dictionary<TypeParameterSymbol, TypeSymbol>(
                TypeParameterSubstitutionComparer.Instance);
            TypeSubstitution.AddContainingTypeSubstitutions(containingType, substitutions);
            return ConstructedNamedTypeSymbol.ReanchorNested(
                declaredType,
                containingType,
                substitutions,
                typeArguments);
        }

        return typeArguments.IsDefaultOrEmpty
            ? declaredType
            : (NamedTypeSymbol)declaredType.Construct(typeArguments.ToArray());
    }
}
