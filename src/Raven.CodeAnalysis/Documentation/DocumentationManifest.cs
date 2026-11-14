namespace Raven.CodeAnalysis.Documentation;

internal sealed record DocumentationManifest(int FormatVersion, string AssemblyName,
    string DocumentationFormat, string IdFormat, string DefaultLocale, string SymbolsPath)
{
    public string[] Locales => [DefaultLocale];
}
