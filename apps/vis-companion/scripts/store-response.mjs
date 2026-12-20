// Both stores can return an empty success or a plain text error at the edge.
export async function storeResponse(url, init) {
  const response = await fetch(url, init);
  const { status, statusText, headers } = response;
  if (!response.ok) {
    const text = await response.text();
    return { ok: false, status, statusText, headers, text, json: parseJson(text) };
  }
  return { ok: true, json: parseJson(await response.text()) };
}

function parseJson(text) {
  try {
    return text ? JSON.parse(text) : {};
  } catch {
    return {};
  }
}
