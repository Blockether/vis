function pair(value: string, name: string, text: string, code: string) {
  return { value, name, text, code, label: `${name} · ${text} + ${code}` };
}

export const FONT_PAIRS = [
  pair('dm-sans', 'Studio', 'DM Sans', 'DM Mono'),
  pair('schibsted-grotesk', 'Gazette', 'Schibsted Grotesk', 'Geist Mono'),
  pair('manrope', 'Terminal', 'Manrope', 'JetBrains Mono'),
  pair('rubik', 'Arcade', 'Rubik', 'Fira Code'),
  pair('nunito', 'Journal', 'Nunito', 'IBM Plex Mono'),
];
