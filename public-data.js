/* Public builds store profile histories/games as gzip. Source previews stay JSON. */
(() => {
  const originalFetch = window.fetch.bind(window);
  window.fetch = async (input, options) => {
    const url = new URL(input instanceof Request ? input.url : input, location.href);
    const method = options?.method || (input instanceof Request ? input.method : 'GET');
    if (url.origin !== location.origin || method.toUpperCase() !== 'GET' ||
        !/\/data\/(?:[^/]+\/)?(?:history|games)\/[^/]+\.json$/.test(url.pathname)) {
      return originalFetch(input, options);
    }
    const compressed = new URL(url);
    compressed.pathname += '.gz';
    const response = await originalFetch(compressed.href, options);
    if (!response.ok) return originalFetch(input, options);
    const bytes = new Uint8Array(await response.arrayBuffer());
    // Some hosts transparently decode gzip before delivering the response.
    const decoded = bytes[0] === 0x1f && bytes[1] === 0x8b ? window.fflate.gunzipSync(bytes) : bytes;
    return new Response(decoded, {status: response.status, statusText: response.statusText,
      headers: {'Content-Type': 'application/json; charset=utf-8'}});
  };
})();
