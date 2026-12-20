import { promises as fs } from 'fs';
import * as vscode from 'vscode';
import { DidChangeWatchedFilesNotification, FileChangeType, FileEvent, LanguageClient } from 'vscode-languageclient/node';

const exclude = '**/{.git,node_modules,bin,obj}/**';

async function snapshot(token: vscode.CancellationToken): Promise<Map<string, string>> {
  const groups = await Promise.all([
    vscode.workspace.findFiles('**/*.{dll,neox,props,targets,rvnproj,xml}', exclude, undefined, token),
    vscode.workspace.findFiles('**/*.docs/**/*.{md,json}', exclude, undefined, token)
  ]);
  const files = groups.flat().filter(uri => uri.scheme === 'file');
  const stamps = new Map<string, string>();
  // Limit outstanding I/O even for SDKs containing thousands of sidecars.
  for (let i = 0; i < files.length && !token.isCancellationRequested; i += 32) {
    await Promise.all(files.slice(i, i + 32).map(async uri => {
      try {
        const stat = await fs.stat(uri.fsPath, { bigint: true });
        stamps.set(uri.toString(), `${stat.ino}:${stat.mtimeNs}:${stat.size}`);
      } catch (error) {
        // A rename or deletion between enumeration and stat is a missing file.
        if ((error as NodeJS.ErrnoException).code !== 'ENOENT') throw error;
      }
    }));
  }
  return stamps;
}

export function pollMetadata(client: LanguageClient, log: (message: string) => void): vscode.Disposable {
  const source = new vscode.CancellationTokenSource();
  const token = source.token;
  let previous: Map<string, string> | undefined;
  let timer: NodeJS.Timeout | undefined;

  async function check() {
    try {
      if (previous && !client.isRunning()) return;
      const current = await snapshot(token);
      if (token.isCancellationRequested) return;
      if (previous) {
        const changes: FileEvent[] = [];
        for (const [uri, stamp] of current) {
          if (previous.get(uri) !== stamp) {
            changes.push({ uri, type: previous.has(uri) ? FileChangeType.Changed : FileChangeType.Created });
          }
        }
        for (const uri of previous.keys()) {
          if (!current.has(uri)) changes.push({ uri, type: FileChangeType.Deleted });
        }
        if (changes.length) {
          await client.sendNotification(DidChangeWatchedFilesNotification.type, { changes });
        }
      }
      previous = current;
    } catch (error) {
      if (!token.isCancellationRequested) log(`Metadata polling failed: ${error}`);
    } finally {
      if (!token.isCancellationRequested) timer = setTimeout(check, 2000);
    }
  }

  void check();
  return new vscode.Disposable(() => {
    source.cancel();
    source.dispose();
    clearTimeout(timer);
  });
}
