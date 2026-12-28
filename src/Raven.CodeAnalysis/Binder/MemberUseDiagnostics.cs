using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class MemberUseDiagnostics
{
    internal static void Report(DiagnosticBag diagnostics, Symbol symbol, Location location)
    {
        if (symbol.ContainingAssembly is PEAssemblySymbol && HasInvalidTuple(symbol))
        {
            diagnostics.ReportInvalidTupleElementNameMetadata(symbol.Name, location);
            return;
        }

        foreach (var attribute in symbol.GetAttributes())
        {
            var type = attribute.AttributeClass;
            if (type?.Name != "ObsoleteAttribute" || type.ToFullyQualifiedMetadataName() != "System.ObsoleteAttribute")
                continue;

            var arguments = attribute.ConstructorArguments;
            var message = arguments.Length > 0 ? arguments[0].Value as string : null;
            var isError = arguments.Length > 1 && arguments[1].Value is true;
            foreach (var (name, value) in attribute.NamedArguments)
            {
                if (name == "Message" && value.Value is string text)
                    message = text;
                else if (name == "IsError" && value.Value is bool severity)
                    isError = severity;
            }

            diagnostics.ReportObsoleteMember(symbol.Kind.ToString().ToLowerInvariant(),
                symbol.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat),
                string.IsNullOrWhiteSpace(message) ? "No additional details provided." : message,
                location, isError ? DiagnosticSeverity.Error : DiagnosticSeverity.Warning);
            return;
        }
    }

    private static bool HasInvalidTuple(Symbol symbol) => symbol switch
    {
        MethodSymbol method => method.ReturnType is UnsupportedTupleSignatureType ||
            method.Parameters.Any(static p => p.Type is UnsupportedTupleSignatureType),
        PropertySymbol property => property.Type is UnsupportedTupleSignatureType ||
            property.Parameters.Any(static p => p.Type is UnsupportedTupleSignatureType),
        FieldSymbol field => field.Type is UnsupportedTupleSignatureType,
        EventSymbol @event => @event.Type is UnsupportedTupleSignatureType,
        _ => false
    };
}
