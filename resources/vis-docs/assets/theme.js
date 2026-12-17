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
    button.textContent = mode;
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
