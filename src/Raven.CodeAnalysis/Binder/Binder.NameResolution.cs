using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface NameResolutionHost : NameLookup
{
    DiagnosticBag Diagnostics { get; }
    Symbol? LookupSymbol(string name);
    Binder.ResolveTypeResult BindTypeSyntax(TypeSyntax syntax, Binder.TypeResolutionOptions? options);
}

internal abstract partial class Binder
{
    internal static Symbol? ResolveName(NameResolutionHost host, NameSyntax name)
    {
        switch (name)
        {
            case IdentifierNameSyntax identifier:
                var text = identifier.Identifier.ValueText;
                return host.LookupSymbol(text) ?? (Symbol?)host.LookupNamespace(text) ?? host.LookupType(text);
            case GenericNameSyntax or QualifiedNameSyntax:
                var result = ProbeType(host, name, null);
                return result.Success ? result.ResolvedType : ResolveNamespace(host, name);
            default:
                return null;
        }
    }

    internal static NamespaceSymbol? ResolveNamespace(NameLookup host, NameSyntax name) => name switch
    {
        IdentifierNameSyntax identifier => host.LookupNamespace(identifier.Identifier.ValueText),
        QualifiedNameSyntax { Right: IdentifierNameSyntax right } qualified =>
            ResolveNamespace(host, qualified.Left)?.LookupNamespace(right.Identifier.ValueText),
        _ => null
    };

    internal static NamedTypeSymbol? BindNamedType(NameResolutionHost host, TypeSyntax syntax,
        TypeResolutionOptions? options, bool reportDiagnostics)
    {
        var result = reportDiagnostics
            ? host.BindTypeSyntax(syntax, options)
            : ProbeType(host, syntax, options);

        if (result.Success && result.ResolvedType is NamedTypeSymbol named)
            return named;

        if (reportDiagnostics)
            host.Diagnostics.Report(CreateTypeResolutionFailureDiagnostic(result, syntax));

        return null;
    }

    private static ResolveTypeResult ProbeType(NameResolutionHost host, TypeSyntax syntax, TypeResolutionOptions? options)
    {
        using var scope = host.Diagnostics.CreateNonReportingScope();
        return host.BindTypeSyntax(syntax, options);
    }
}
