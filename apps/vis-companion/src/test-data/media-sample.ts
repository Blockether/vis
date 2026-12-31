/** Small pictures, a clip and a sound, whole in the page, for examples and tests. */

// Two seconds of video.
export const CLIP = 'data:video/webm;base64,GkXfo59ChoEBQveBAULygQRC84EIQoKEd2VibUKHgQJChYECGFOAZwEAAAAAAAJdEU2bdLpNu4tTq4QVSalmU6yBoU27i1OrhBZUrmtTrIHGTbuMU6uEElTDZ1OsggEiTbuMU6uEHFO7a1OsggJH7AEAAAAAAABZAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAVSalmoCrXsYMPQkBNgIRMYXZmV0GETGF2ZkSJiECfQAAAAAAAFlSua9euAQAAAAAAAE7XgQFzxYgAAAAAAAAAAZyBACK1nIN1bmSIgQCGhVZfVlA4g4EBI+ODhB3NZQDgkLCBYLqBNpqBAlWwhFW5gQFV7oEA7AEAAAAAAAACAAASVMNn0HNzzWPAi2PFiAAAAAAAAAABZ8iYRaOHRU5DT0RFUkSHi0xhdmMgbGlidnB4Z8ihRaOIRFVSQVRJT05Eh5MwMDowMDowMi4wMDAwMDAwMDAAH0O2dUDK54EAo+uBAACAMAYAnQEqYAA2AABHCIWFiIWEiAICAnXVC/gPEVMR4D+QH6A8YGGd5HlCVLKZx/hrhEGBRcE05OQVOCD+/SEyCAebIUVD6a///e5gNGPaMeoEigS7+J//m2CgSP/5iYBMzK7UU/b/0KOggQH0ANECAAcQ7AAYCY/2/UgedewYE+0Gm9sZwrgTp2CjmoED6ABRAgAHEOwAGAAYWQf0ACH40xiFOSAAo5qBBdwAUQIABxDsABgAGFgu9+gIveD4j8SgABxTu2uRu4+zgQC3iveBAfGCAXfwgQM=';

// Three seconds of a soft tone: a WAV header, then one wave many times.
export const TONE = 'data:audio/wav;base64,UklGRuRdAABXQVZFZm10IBAAAAABAAEAQB8AAEAfAAABAAgAZGF0YcBdAACA' + 'gIaLkJOVlpWTkIuGgHp1cG1ramttcHV6'.repeat(1000);

export const HIGH_TONE = 'data:audio/wav;base64,UklGRuRdAABXQVZFZm10IBAAAAABAAEAQB8AAEAfAAABAAgAZGF0YcBdAACA' + 'gIuTlpOLgHVta211'.repeat(2000);

export const PEAKS = Array.from({ length: 64 }, (_, at) => 12 + ((at * 37) % 71));

export const PICTURE_SIZE = { width: 320, height: 200 };
const colors = ['steelblue', 'rosybrown', 'darkseagreen', 'slategray', 'tan'];
export const PICTURES = colors.map((color, at) => ({
  name: `Picture ${at + 1}`,
  src: `data:image/svg+xml,${encodeURIComponent(`<svg xmlns="http://www.w3.org/2000/svg" width="320" height="200"><rect width="320" height="200" fill="${color}"/><path d="M0 200 90 80l60 60 60-50 110 110z" fill="darkslategray"/></svg>`)}`,
}));
