// Keep the article and scroll position while the replacement stylesheet loads.
import.meta.hot?.on('vis:asset', (asset: string) => {
  const path = '/docs/' + asset;
  for (const link of document.querySelectorAll<HTMLLinkElement>('link[rel="stylesheet"]')) {
    if (new URL(link.href).pathname !== path || link.dataset.replacing) continue;
    link.dataset.replacing = 'true';
    const next = link.cloneNode() as HTMLLinkElement;
    delete next.dataset.replacing;
    next.href = path + '?t=' + Date.now();
    next.onload = () => link.remove();
    next.onerror = () => { delete link.dataset.replacing; next.remove(); };
    link.after(next);
  }
  for (const image of document.querySelectorAll<HTMLImageElement>('.manual-content img')) {
    if (new URL(image.src).pathname === path) image.src = path + '?t=' + Date.now();
  }
});
