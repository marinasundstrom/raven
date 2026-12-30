using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private void RegisterUnionDeclaredMembers(UnionDeclarationSyntax declaration, UnionDeclarationBinder binder,
        SourceUnionSymbol symbol, ImmutableArray<MemberDeclarationSyntax> introducedMembers = default)
    {
        foreach (var member in declaration.Members)
            RegisterUnionDeclaredMember(member, binder, symbol);

        if (!introducedMembers.IsDefaultOrEmpty)
        {
            foreach (var member in introducedMembers)
                RegisterUnionDeclaredMember(member, binder, symbol);
        }
    }

    private void RegisterUnionDeclaredMember(MemberDeclarationSyntax member, UnionDeclarationBinder binder, SourceUnionSymbol symbol)
    {
        if (member is CaseDeclarationSyntax or AssociatedTypeMemberSyntax)
            return;

        var diagnostics = binder.Diagnostics;
        var kind = member switch
        {
            PropertyDeclarationSyntax or IndexerDeclarationSyntax or MethodDeclarationSyntax => null,
            FieldDeclarationSyntax => "field declarations",
            ConstDeclarationSyntax => "constant declarations",
            EventDeclarationSyntax => "event declarations",
            ConstructorDeclarationSyntax or ParameterlessConstructorDeclarationSyntax => "constructors",
            InitializerBlockDeclarationSyntax => "initializer blocks",
            FinallyDeclarationSyntax => "finalizers",
            OperatorDeclarationSyntax => "operator declarations",
            ConversionOperatorDeclarationSyntax => "conversion operator declarations",
            DelegateDeclarationSyntax => "nested delegate declarations",
            TypeDeclarationSyntax => "nested type declarations",
            _ => "this member kind",
        };
        if (kind is not null)
            diagnostics.ReportUnionMemberKindNotAllowed(symbol.Name, kind, member.GetLocation());

        // Bind invalid members too so semantic queries can still resolve their declarations.
        var scope = new TypeMemberBinder(binder, symbol);
        switch (member)
        {
            case FieldDeclarationSyntax field:
                scope.BindFieldDeclaration(field);
                CacheUnionVariables(symbol, field, field.Declaration, scope, diagnostics);
                break;
            case ConstDeclarationSyntax constant:
                scope.BindConstDeclaration(constant);
                CacheUnionVariables(symbol, constant, constant.Declaration, scope, diagnostics);
                break;
            case MethodDeclarationSyntax method:
                var methodBinder = scope.BindMethodDeclaration(method);
                CacheBinder(method, methodBinder);
                if (methodBinder.ContainingSymbol is MethodSymbol declared)
                {
                    RegisterMethodSymbol(method, declared);
                    ValidateUnionMemberName(symbol, method.Identifier, diagnostics);
                    if (declared.MethodKind == MethodKind.Ordinary && declared.Name is "Equals" or "GetHashCode")
                        diagnostics.ReportUnionSpecialMemberNotSupported(symbol.Name, declared.Name, method.Identifier.GetLocation());
                }
                break;
            case OperatorDeclarationSyntax op:
                var operatorBinder = scope.BindOperatorDeclaration(op);
                CacheBinder(op, operatorBinder);
                var token = op.OperatorToken;
                if (operatorBinder.ContainingSymbol is MethodSymbol { MethodKind: MethodKind.UserDefinedOperator } &&
                    token.Kind is SyntaxKind.EqualsEqualsToken or SyntaxKind.NotEqualsToken)
                {
                    var display = $"operator {OperatorFacts.GetDisplayText(token.Kind)}";
                    diagnostics.ReportUnionSpecialMemberNotSupported(symbol.Name, display, token.GetLocation());
                }
                break;
            case ConversionOperatorDeclarationSyntax conversion:
                CacheBinder(conversion, scope.BindConversionOperatorDeclaration(conversion));
                break;
            case PropertyDeclarationSyntax property:
                var accessors = scope.BindPropertyDeclaration(property);
                CacheBinder(property, scope);
                ValidateUnionMemberName(symbol, property.Identifier, diagnostics);
                if (RequiresUnionPropertyStorage(property))
                    diagnostics.ReportUnionStoragePropertyNotAllowed(symbol.Name, property.Identifier.ValueText, property.Identifier.GetLocation());
                foreach (var pair in accessors)
                    CacheBinder(pair.Key, pair.Value);
                break;
            case EventDeclarationSyntax evt:
                var eventAccessors = scope.BindEventDeclaration(evt);
                CacheBinder(evt, scope);
                ValidateUnionMemberName(symbol, evt.Identifier, diagnostics);
                foreach (var pair in eventAccessors)
                    CacheBinder(pair.Key, pair.Value);
                break;
            case IndexerDeclarationSyntax indexer:
                var indexerAccessors = scope.BindIndexerDeclaration(indexer);
                CacheBinder(indexer, scope);
                foreach (var pair in indexerAccessors)
                    CacheBinder(pair.Key, pair.Value);
                break;
            case ConstructorDeclarationSyntax constructor:
                CacheBinder(constructor, scope.BindConstructorDeclaration(constructor));
                break;
            case ParameterlessConstructorDeclarationSyntax initializer:
                CacheBinder(initializer, scope.BindInitDeclaration(initializer));
                break;
            case InitializerBlockDeclarationSyntax block:
                CacheBinder(block, scope.BindInitBlockDeclaration(block));
                break;
            case FinallyDeclarationSyntax finalizer:
                CacheBinder(finalizer, scope.BindFinallyDeclaration(finalizer));
                break;
        }
    }

    private void CacheUnionVariables(SourceUnionSymbol symbol, MemberDeclarationSyntax member,
        VariableDeclarationSyntax declaration, TypeMemberBinder scope, DiagnosticBag diagnostics)
    {
        CacheBinder(member, scope);
        foreach (var variable in declaration.Declarators)
        {
            CacheBinder(variable, scope);
            ValidateUnionMemberName(symbol, variable.Identifier, diagnostics);
        }
    }

    private static void ValidateUnionMemberName(SourceUnionSymbol symbol, SyntaxToken identifier, DiagnosticBag diagnostics)
    {
        if (identifier.ValueText is "Value" or "HasValue")
            diagnostics.ReportUnionMemberNameReserved(symbol.Name, identifier.ValueText, identifier.GetLocation());
    }

    private static bool RequiresUnionPropertyStorage(PropertyDeclarationSyntax property)
    {
        if (property.Initializer is not null)
            return true;
        if (property.ExpressionBody is not null)
            return false;
        if (property.AccessorList is not { IsMissing: false } list || list.Accessors.Count == 0)
            return true;

        foreach (var accessor in list.Accessors)
        {
            if (accessor.Body is null && accessor.ExpressionBody is null)
                return true;
        }

        return PropertyDeclarationFacts.UsesField(property);
    }
}
