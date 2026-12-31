// The page can describe itself, but has no access to the Vis document or its history.
(installPicker => {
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
    parent.postMessage({ kind: 'vis.history', url: location.href, title: document.title.slice(0, 256), icon }, origin);
  }
  const ready = () => report(location.ancestorOrigins?.[0]);
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', ready, { once: true });
  else ready();
  window.addEventListener('pageshow', event => {
    if (event.persisted) { last = undefined; ready(); }
  });
  let nextMobile = mobile;
  // Only a trusted local parent can request picks. This port cannot run browser commands.
  let closePicker;
  window.addEventListener('pagehide', () => closePicker?.());
  window.addEventListener('message', event => {
    if (event.source !== parent || !clients.has(event.origin)) return;
    if (event.data?.kind === 'vis.annotate' && event.ports[0]) {
      closePicker?.();
      const channel = event.ports[0];
      let stop;
      closePicker = () => {
        stop?.();
        channel.close();
        closePicker = undefined;
      };
      channel.onmessage = ({ data }) => {
        if (!data?.active) return closePicker?.();
        stop?.();
        stop = installPicker(data, pick => channel.postMessage(pick));
      };
      channel.postMessage({ kind: 'ready' });
    }
    if (event.data?.kind === 'vis.history.request') report(event.origin);
    if (event.data?.kind === 'vis.layout') nextMobile = event.data.mobile === true;
  });
  // Only adapt a link when it is followed. Leave forms and same-page anchors alone.
  window.addEventListener('click', event => {
    if (event.defaultPrevented) return;
    const link = event.target.closest?.('a[href]:not([download])');
    if (!link || !link.href || link.getAttribute('href').startsWith('#') || !URL.canParse(link.href, location.href)) return;
    const url = new URL(link.href, location.href);
    if (url.protocol !== 'http:' || !url.host.endsWith('.vis-page.localhost:17891')) return;
    const query = url.search.replace(/[?&]__vis_mobile=1$/, '');
    if (url.origin === location.origin && url.pathname === location.pathname && query === location.search && url.hash) return;
    url.search = nextMobile ? query + (query ? '&' : '?') + '__vis_mobile=1' : query;
    if (link.href !== url.href) link.href = url.href;
  });
})
