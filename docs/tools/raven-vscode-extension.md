# Use Raven in VS Code

[Install the SDK](../getting-started.md) and download the VSIX from
[the matching release](https://github.com/marinasundstrom/raven/releases).
In VS Code, choose **Extensions: Install from VSIX…** in the Command Palette,
then open the folder containing your `.rvnproj`.

## Run or debug

Open a `.rvn` file. Choose **Raven: Run Active File/Project** to run it,
or **Raven: Compile and Debug** to start a debugging session.
For a project with several files, open the project folder so the editor
can resolve references.

## Adjust hints

Search Settings for `raven.inlayHints`. You can turn off inferred types
or argument names separately, or disable all hints with `raven.inlayHints.enabled`.

## Check the active SDK

If the editor and terminal disagree, run `rvn --version` and `rvn sdk path`.
The extension normally uses its bundled language server. To use the server
and tools from a particular SDK, set `raven.sdkPath` in workspace settings
to the versioned directory printed by `rvn sdk path`. Check for an existing
`raven.languageServerPath` override, which takes precedence.
