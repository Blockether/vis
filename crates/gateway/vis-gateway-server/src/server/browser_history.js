// The page can describe itself, but has no access to the Vis document or its history.
(() => {
  if (parent === window) return;
  const clients = new Set([
    'http://127.0.0.1:15273', 'http://localhost:15273',
    'http://127.0.0.1:17890', 'http://localhost:17890',
  ]);
  const mobile = /[?&]__vis_mobile=1$/.test(location.search);
  if (mobile) {
    const query = location.search.replace(/[?&]__vis_mobile=1$/, '');
    history.replaceState(history.state, '', location.origin + location.pathname + query + location.hash);
  }
  let last;
  function report(origin) {
    if (!clients.has(origin) || last === location.href) return;
    last = location.href;
    const icon = document.querySelector('link[rel~="icon" i][href]')?.href
      || new URL('/favicon.ico', location.href).href;
    parent.postMessage({ kind: 'vis.history', mobile, url: location.href, title: document.title.slice(0, 256), icon }, origin);
  }
  const ready = () => report(location.ancestorOrigins?.[0]);
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', ready, { once: true });
  else ready();
  window.addEventListener('pageshow', event => {
    if (event.persisted) { last = undefined; ready(); }
  });
  window.addEventListener('message', event => {
    if (event.source === parent && event.data?.kind === 'vis.history.request') report(event.origin);
  });
})();
