// Keep the Fetch body lazy, including the Firefox fallback for Fetch events.
function requestBody(request) {
  if (request.body) return request.body;
  let reader;
  return new ReadableStream({
    async pull(controller) {
      reader ??= (await request.blob()).stream().getReader();
      const {value, done} = await reader.read();
      if (done) controller.close();
      else controller.enqueue(value);
    },
    cancel: () => reader?.cancel().catch(() => {}),
  }, {highWaterMark:0});
}

export function remoteResponse(port, request, end = () => {}) {
  const {url, method, headers, signal} = request;
  return new Promise((resolve, reject) => {
    let received = false;
    const abort = () => {
      port.postMessage({abort:true});
      if (!received) { close(); reject(signal.reason); }
    };
    function close() {
      signal.removeEventListener("abort", abort);
      port.close();
      end();
    }
    port.onmessageerror = () => { close(); reject(new Error("The gateway response could not cross the message port.")); };
    port.onmessage = ({data}) => {
      if (data.read) {
        try {
          const body = requestBody(request);
          port.postMessage({upload:body}, [body]);
        } catch (error) { port.postMessage({abort:true}); close(); reject(error); }
        return;
      }
      if (data.end) {
        close();
        if (!received) reject(new Error("The gateway closed without a response."));
        return;
      }
      try {
        const response = new Response(data.body, {status:data.status, headers:data.headers});
        received = true;
        resolve(response);
      }
      catch (error) { close(); reject(error); }
    };
    signal.addEventListener("abort", abort, {once:true});
    try {
      signal.throwIfAborted();
      port.postMessage({url, method, headers:[...headers]});
    }
    catch (error) { close(); reject(error); }
  });
}

// Transfer the source only after the gateway admits the request and reads it.
export function receiveBody(port) {
  let supply, reader;
  return {
    stream: new ReadableStream({
      async pull(controller) {
        reader ??= (await new Promise(resolve => {
          supply = resolve;
          port.postMessage({read:true});
        }))?.getReader();
        if (!reader) return;
        const {value, done} = await reader.read();
        if (done) controller.close();
        else controller.enqueue(value);
      },
      cancel(reason) { supply?.(); return reader?.cancel(reason); },
    }, {highWaterMark:0}),
    receive(source) { supply?.(source); supply = undefined; },
  };
}
