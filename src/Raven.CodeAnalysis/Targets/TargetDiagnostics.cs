namespace Raven.CodeAnalysis.Targets;

// Shared diagnostic identity for target configuration and backend compatibility.
internal static class TargetDiagnostics
{
    private static readonly DiagnosticDescriptor s_unsupportedTargetPlatform = DiagnosticDescriptor.Create(
        "RAVT005", "Unsupported target platform", "", "",
        "Target platform '{0}' is not supported by this compiler.", "compiler", DiagnosticSeverity.Error, true);

    private static readonly DiagnosticDescriptor s_invalidTargetCore = DiagnosticDescriptor.Create(
        "RAVT003", "Invalid target core configuration", "", "",
        "Target core configuration cannot be used: {0}.", "compiler", DiagnosticSeverity.Error, true);

    private static readonly DiagnosticDescriptor s_unsupportedScopeExitCleanup = DiagnosticDescriptor.Create(
        "RAVT006", "Unsupported scoped cleanup", "", "",
        "Exception-free use cleanup is currently supported only in synchronous, non-iterator functions.",
        "compiler", DiagnosticSeverity.Error, true);

    internal static Diagnostic UnsupportedScopeExitCleanup(Location location)
        => Diagnostic.Create(s_unsupportedScopeExitCleanup, location);

    private static readonly DiagnosticDescriptor s_jumpSkipsResourceInitialization = DiagnosticDescriptor.Create(
        "RAVT007", "Jump skips resource initialization", "", "",
        "Cannot jump past a use initializer into that resource's lifetime.", "compiler", DiagnosticSeverity.Error, true);

    internal static Diagnostic JumpSkipsResourceInitialization(Location location)
        => Diagnostic.Create(s_jumpSkipsResourceInitialization, location);

    private static readonly DiagnosticDescriptor s_unsupportedLock = DiagnosticDescriptor.Create(
        "RAVT008", "Unsupported lock statement", "", "",
        "The target runtime does not provide the required lock acquisition and release methods.",
        "compiler", DiagnosticSeverity.Error, true);

    internal static Diagnostic UnsupportedLock(Location location)
        => Diagnostic.Create(s_unsupportedLock, location);

    internal static Diagnostic? InvalidConfiguration(string? error)
        => error is null ? null : Diagnostic.Create(s_invalidTargetCore, Location.None, error);

    internal static Diagnostic UnsupportedPlatform(TargetPlatform platform)
        => Diagnostic.Create(s_unsupportedTargetPlatform, Location.None, platform);
}
