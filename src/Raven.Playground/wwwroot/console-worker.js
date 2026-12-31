// Only the Playground's virtual console endpoint is intercepted. No caching.
self.addEventListener('activate', event => event.waitUntil(self.clients.claim()));
self.addEventListener('fetch', event => {
    const prefix = self.registration.scope + 'console-input/';
    if (!event.request.url.startsWith(prefix)) return;
    const token = event.request.url.slice(prefix.length);
    if (!/^[a-f0-9-]{36}$/.test(token)) return;

    event.respondWith(new Promise(resolve => {
        const channel = new BroadcastChannel(token);
        const headers = { 'X-Raven-Input': '1', 'Cache-Control': 'no-store' };
        function finish(response) {
            clearTimeout(timer);
            channel.close();
            resolve(response);
        }
        // Keep individual requests short even when the user takes time to answer.
        const timer = setTimeout(() => finish(new Response(null, { status: 204, headers })), 15000);
        channel.onmessage = event => finish(new Response(JSON.stringify(event.data), { headers }));
        channel.postMessage('ready');
    }));
});
