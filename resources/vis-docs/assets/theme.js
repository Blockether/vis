const icons = {
  System: '<circle cx="12" cy="12" r="9"/><path class="cut" fill="currentColor" stroke="none" d="M12 4a8 8 0 0 1 0 16Z"/>',
  Light: '<circle cx="12" cy="12" r="5" fill="currentColor" class="cut"/><path d="M12 1v3m0 16v3M1 12h3m16 0h3M4 4l2 2m12 12 2 2M4 20l2-2M18 6l2-2"/>',
  Dark: '<path d="M20.8 15A9.2 9.2 0 0 1 9 3.2 9.2 9.2 0 1 0 20.8 15Z"/>',
};

export function mountTheme(root) {
  const header = root.querySelector('.top');
  const source = header.querySelector('.brand source');
  const button = document.createElement('button');
  button.type = 'button';
  button.className = 'theme-switch';
  header.append(button);
  const modes = ['System', 'Light', 'Dark'];
  function apply(mode) {
    document.documentElement.style.colorScheme = mode === 'System' ? 'light dark' : mode.toLowerCase();
    source.media = mode === 'System' ? '(prefers-color-scheme: dark)' : mode === 'Dark' ? 'all' : 'not all';
    button.innerHTML = `<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" aria-hidden="true">${icons[mode]}</svg>`;
    const next = modes[(modes.indexOf(mode) + 1) % modes.length];
    button.title = `Theme: ${mode}. Switch to ${next}`;
    button.setAttribute('aria-label', button.title);
    button.onclick = () => {
      apply(next);
      try {
        localStorage.setItem('vis-docs-theme', next);
      } catch {
        // Private browsing may disable storage.
      }
    };
  }
  let saved;
  try {
    saved = localStorage.getItem('vis-docs-theme');
  } catch {
    // Leave the system preference in control.
  }
  apply(modes.includes(saved) ? saved : 'System');
}
