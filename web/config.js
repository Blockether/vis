export function configFor(token, location, BrowserConfig) {
  const { hostname, port, protocol } = location;
  return new BrowserConfig(token, hostname, Number(port || (protocol === "https:" ? 443 : 80)));
}
