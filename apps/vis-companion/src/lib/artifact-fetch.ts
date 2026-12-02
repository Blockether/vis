/** Read the response only if the request succeeds. */
export async function fetchArtifact(url: string): Promise<Response> {
  const response = await fetch(url);
  if (!response.ok) throw new Error(`Could not read the artifact (HTTP ${response.status}).`);
  return response;
}
