function pair(value: string, name: string, text: string, code: string) {
  return { value, name, text, code, label: `${name} · ${text} + ${code}` };
}

export const FONT_PAIRS = [
  pair('dm-fira', 'Ember', 'DM Sans', 'Fira Code'),
  pair('dm-jetbrains', 'Orbit', 'DM Sans', 'JetBrains Mono'),
  pair('dm-plex', 'Atlas', 'DM Sans', 'IBM Plex Mono'),
  pair('dm-sans', 'Studio', 'DM Sans', 'DM Mono'),
  pair('schibsted-grotesk', 'Gazette', 'Schibsted Grotesk', 'Geist Mono'),
  pair('manrope', 'Terminal', 'Manrope', 'JetBrains Mono'),
  pair('rubik', 'Arcade', 'Rubik', 'Fira Code'),
  pair('nunito', 'Journal', 'Nunito', 'IBM Plex Mono'),
];
