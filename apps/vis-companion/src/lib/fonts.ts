function pair(value: string, name: string, text: string, code: string) {
  return { value, name, text, code, label: `${name} · ${text} + ${code}` };
}

export const FONT_PAIRS = [
  pair('dm-sans', 'Studio', 'DM Sans', 'DM Mono'),
  pair('schibsted-grotesk', 'Editorial', 'Schibsted Grotesk', 'Geist Mono'),
  pair('manrope', 'Terminal', 'Manrope', 'JetBrains Mono'),
  pair('rubik', 'Workshop', 'Rubik', 'Fira Code'),
  pair('nunito', 'Notebook', 'Nunito', 'IBM Plex Mono'),
];
