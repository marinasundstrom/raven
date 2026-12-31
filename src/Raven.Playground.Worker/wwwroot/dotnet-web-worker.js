let workerExports = {};
let startupError = null;
let runId;

// Synchronous Console reads may block this worker, never the UI thread.
// The service worker answers locally. Only a random identifier goes in the URL.
self.readConsoleInput = output => {
    if (!runId) throw new Error('Console input requires HTTPS or localhost and service workers.');
    const token = crypto.randomUUID();
    self.postMessage({ type: 'input', requestId: runId, token, output });
    try {
        for (;;) {
            const request = new XMLHttpRequest();
            request.open('GET', new URL('../../console-input/' + token, self.location), false);
            request.send();
            if (request.getResponseHeader('X-Raven-Input') !== '1')
                throw new Error('Console input requires a service worker. Enable it and reload the Playground.');
            if (request.status === 200) return JSON.parse(request.responseText);
            if (request.status !== 204) throw new Error('Console input failed.');
        }
    } finally {
        self.postMessage({ type: 'input-end', requestId: runId });
    }
};

async function initialize(dotnetJsUrl, assemblyName) {
    try {
        const { dotnet } = await import(dotnetJsUrl);
        const { getAssemblyExports, getConfig } = await dotnet.create();
        const mainAssemblyName = getConfig().mainAssemblyName;

        workerExports = { ...await getAssemblyExports(mainAssemblyName) };
        if (assemblyName && assemblyName !== mainAssemblyName) {
            workerExports = { ...workerExports, ...await getAssemblyExports(assemblyName) };
        }

        self.postMessage({ type: 'ready' });
    } catch (error) {
        startupError = error?.message ?? String(error);
        console.error('[Worker] Failed to initialize .NET:', error);
        self.postMessage({ type: 'ready', error: startupError });
    }
}

self.addEventListener('message', async event => {
    if (event.data.type === 'init') {
        await initialize(event.data.dotnetJsUrl, event.data.assemblyName);
        return;
    }

    const { method, args, requestId } = event.data;
    try {
        if (Object.keys(workerExports).length === 0) {
            throw new Error(startupError || 'Worker .NET runtime not loaded');
        }

        const fn = method.split('.').reduce((value, part) => value?.[part], workerExports);
        if (typeof fn !== 'function') throw new Error(`Method not found: ${method}`);

        if (method.endsWith('.Compile')) runId = event.data.canRead ? requestId : null;
        const result = await fn(...args);
        self.postMessage({ type: 'result', requestId, result });
    } catch (error) {
        self.postMessage({
            type: 'result',
            requestId,
            error: error?.message ?? String(error),
        });
    }
});
