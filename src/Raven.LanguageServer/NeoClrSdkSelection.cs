namespace Raven.LanguageServer;

internal static class NeoClrSdkSelection
{
    // Match the standalone neo CLI. Desktop launches may not inherit a shell environment.
    internal static string? ReadSelectedRoot(string? cliHome, string? userHome)
    {
        if (string.IsNullOrEmpty(cliHome))
        {
            if (string.IsNullOrEmpty(userHome))
                return null;

            cliHome = Path.Combine(userHome, ".neo");
        }

        try
        {
            var root = File.ReadAllText(Path.Combine(cliHome, "sdk-root")).TrimEnd('\r', '\n');
            var host = OperatingSystem.IsWindows() ? "neoclr.exe" : "neoclr";
            return Path.IsPathFullyQualified(root) && File.Exists(Path.Combine(root, "bin", host))
                ? root
                : null;
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or ArgumentException)
        {
            // An inaccessible selection must not prevent ordinary .NET workspaces from opening.
            return null;
        }
    }

    internal static void Configure(Func<string, string?> read, Action<string, string> set)
    {
        var root = read("NeoClrBundleRoot");
        if (string.IsNullOrWhiteSpace(root))
        {
            root = ReadSelectedRoot(read("NEO_CLI_HOME"), read(OperatingSystem.IsWindows() ? "USERPROFILE" : "HOME"));
            if (root is null)
                return;

            set("NeoClrBundleRoot", root);
        }

        if (string.IsNullOrWhiteSpace(read("NeoClrReleaseManifest")))
        {
            var manifest = Path.Combine(root, "manifest.json");
            if (File.Exists(manifest))
                set("NeoClrReleaseManifest", manifest);
        }
    }
}
