// Test the body transfer on the same port boundary as the browser router.
import assert from "node:assert/strict";
import { receiveBody, remoteResponse } from "./route.js";

for (const admit of [false, true]) {
  const {port1, port2} = new MessageChannel();
  const source = new Blob(["upload"]);
  let reads = 0;
  const body = receiveBody(port2);
  const request = {
    url: "https://fixture.invalid/v1/decisions/models", method:"POST", headers: new Headers(),
    signal: AbortSignal.timeout(2000), body: null,
    blob: async () => { reads++; return source; },
  };
  const server = new Promise((resolve, reject) => {
    port2.onmessage = async ({data}) => {
      if (data.upload) return body.receive(data.upload);
      if (!data.method) return;
      try {
        assert.equal(reads, 0, "The router read the body before admission.");
        if (admit) assert.equal(await new Response(body.stream).text(), "upload");
        port2.postMessage({status: admit ? 200 : 401});
        port2.postMessage({end:true});
        resolve();
      } catch (error) { reject(error); }
    };
  });
  try {
    const [response] = await Promise.all([remoteResponse(port1, request), server]);
    assert.equal(response.status, admit ? 200 : 401);
    assert.equal(reads, Number(admit));
  } finally { port1.close(); port2.close(); }
}
