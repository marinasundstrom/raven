// Run with a fresh VS Code profile and test/fixtures/vscode-propagation-inlays as the workspace.
const vscode = require('vscode');
const assert = require('node:assert/strict');

exports.run = async () => {
  await vscode.extensions.getExtension('raven.raven-vscode').activate();
  const uri = vscode.Uri.joinPath(vscode.workspace.workspaceFolders[0].uri, 'Main.rvn');
  const doc = await vscode.workspace.openTextDocument(uri);
  await vscode.window.showTextDocument(doc);
  const range = new vscode.Range(doc.positionAt(0), doc.positionAt(doc.getText().length));
  const config = vscode.workspace.getConfiguration('raven');
  async function check(propagation, types, names) {
    let labels;
    for (let attempt = 0; attempt < 35; attempt++) {
      const hints = await vscode.commands.executeCommand('vscode.executeInlayHintProvider', uri, range);
      labels = (hints ?? []).map(h => typeof h.label === 'string' ? h.label : h.label.map(p => p.value).join(''));
      if (labels.some(s => s.startsWith('↩ ')) === propagation &&
          labels.some(s => s.includes(': int')) === types && labels.includes('name:') === names) return;
      await new Promise(resolve => setTimeout(resolve, 500));
    }
    assert.fail('Unexpected hints: ' + JSON.stringify(labels));
  }
  await check(false, true, true);
  await vscode.commands.executeCommand('raven.togglePropagationInlayHints');
  await check(true, true, true);
  await config.update('inlayHints.inferredTypes.enabled', false, vscode.ConfigurationTarget.Global);
  await config.update('inlayHints.names.enabled', false, vscode.ConfigurationTarget.Global);
  await check(true, false, false);
  await config.update('inlayHints.enabled', false, vscode.ConfigurationTarget.Global);
  await check(false, false, false);
  console.log('Propagation hint visibility matrix passed.');
};
