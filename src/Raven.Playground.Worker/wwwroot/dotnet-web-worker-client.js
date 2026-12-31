function withTimeout(promise, timeoutMs, timeoutMessage) {
    const timeout = new Promise((_, reject) =>
        setTimeout(() => reject(new Error(timeoutMessage)), timeoutMs));
    return Promise.race([promise, timeout]);
}

class DotnetWebWorkerClient {
    #worker;
    #pendingRequests = {};
    #requestId = 0;

    constructor(worker) {
        this.#worker = worker;
    }

    static async create(initTimeoutMs, options = {}) {
        // Acquire control before starting the dedicated worker, including on first visit.
        if (navigator.serviceWorker && globalThis.BroadcastChannel) {
            try {
                await navigator.serviceWorker.register('./console-worker.js');
                if (!navigator.serviceWorker.controller) {
                    const controlled = new Promise(resolve =>
                        navigator.serviceWorker.addEventListener('controllerchange', resolve, { once: true }));
                    await withTimeout(controlled, 5000, 'Console not ready');
                }
            } catch (error) {
                console.warn('Console input unavailable', error);
            }
        }
        const worker = new Worker('_content/Raven.Playground.Worker/dotnet-web-worker.js', { type: 'module' });
        const initWorker = new Promise((resolve, reject) => {
            worker.addEventListener('error', event =>
                reject(new Error(event.message || 'Worker encountered an error')));
            worker.addEventListener('message', function onMessage(event) {
                if (event.data.type !== 'ready') return;
                worker.removeEventListener('message', onMessage);
                event.data.error ? reject(new Error(event.data.error)) : resolve();
            });
        });

        const dotnetJsUrl = DotnetWebWorkerClient.#resolveDotnetJsUrl();
        worker.postMessage({ type: 'init', dotnetJsUrl, assemblyName: options?.assemblyName ?? null });

        return withTimeout(initWorker, initTimeoutMs, 'Worker initialization timed out').then(() => {
            const client = new DotnetWebWorkerClient(worker);
            client.#setupMessageHandler();
            return client;
        }, error => {
            worker.terminate();
            throw error;
        });
    }

    static #resolveDotnetJsUrl() {
        const dotnetJsUrl = new URL('_framework/dotnet.js', document.baseURI).href;
        return import.meta.resolve?.(dotnetJsUrl) ?? dotnetJsUrl;
    }

    invoke(method, args, timeoutMs, inputHandler) {
        const requestId = ++this.#requestId;
        return new Promise((resolve, reject) => {
            const request = {
                resolve, reject, inputHandler,
                resume: () => {
                    request.timer = setTimeout(() => {
                        delete this.#pendingRequests[requestId];
                        reject(new Error(`Worker method '${method}' timed out`));
                    }, timeoutMs);
                },
            };
            this.#pendingRequests[requestId] = request;
            request.resume();
            const canRead = !!inputHandler && !!navigator.serviceWorker?.controller && !!globalThis.BroadcastChannel;
            this.#worker.postMessage({ method, args, requestId, canRead });
        });
    }

    #readInput(request, { token, output }) {
        clearTimeout(request.timer);
        const channel = new BroadcastChannel(token);
        let reply;
        // A long wait may span several short-lived service worker requests.
        channel.onmessage = () => {
            if (reply !== undefined) channel.postMessage(reply);
        };
        request.channel = channel;
        request.inputHandler.invokeMethodAsync('ReadInput', output).catch(() => null).then(value => {
            if (request.channel !== channel) return;
            reply = value;
            channel.postMessage(reply);
        });
    }

    terminate() {
        this.#rejectAllPending('Worker terminated');
        this.#worker?.terminate();
        this.#worker = null;
    }

    #setupMessageHandler() {
        this.#worker.addEventListener('message', event => {
            const request = this.#pendingRequests[event.data.requestId];
            if (!request) return;

            if (event.data.type === 'input') return this.#readInput(request, event.data);
            if (event.data.type === 'input-end') {
                request.channel?.close();
                request.channel = null;
                request.resume();
                return;
            }
            if (event.data.type !== 'result') return;
            clearTimeout(request.timer);
            delete this.#pendingRequests[event.data.requestId];
            event.data.error
                ? request.reject(new Error(event.data.error))
                : request.resolve(event.data.result);
        });
        this.#worker.addEventListener('error', event =>
            this.#rejectAllPending(event.message || 'Worker error'));
    }

    #rejectAllPending(errorMessage) {
        for (const id in this.#pendingRequests) {
            clearTimeout(this.#pendingRequests[id].timer);
            this.#pendingRequests[id].channel?.close();
            this.#pendingRequests[id].reject(new Error(errorMessage));
            delete this.#pendingRequests[id];
        }
    }
}

export function create(initTimeoutMs, options) {
    return DotnetWebWorkerClient.create(initTimeoutMs, options);
}
