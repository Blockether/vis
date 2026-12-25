"""An HTTP server for the test doubles that starts and ends without a wait."""

import selectors
import socket
import threading
from collections.abc import Iterator
from contextlib import contextmanager
from http.server import ThreadingHTTPServer
from socketserver import TCPServer
from typing import Self


class LocalHTTPServer(ThreadingHTTPServer):
    """A `ThreadingHTTPServer` that binds without a name lookup.

    `HTTPServer.server_bind` asks the system for the name of the address. On a hosted
    macOS runner that lookup takes 35 s, one time in each process. No test reads the name.
    """

    def server_bind(self) -> None:
        TCPServer.server_bind(self)
        self.server_name, self.server_port = self.server_address[:2]

    @contextmanager
    def running(self) -> Iterator[Self]:
        """Serve in a thread for the time of the block.

        `serve_forever` sees `shutdown` only at its next poll. That took 50 ms in each
        test. This loop has no poll: the end of the block wakes it.
        """
        wake, asleep = socket.socketpair()
        thread = threading.Thread(target=self._serve, args=(asleep,), daemon=True)
        thread.start()
        try:
            yield self
        finally:
            wake.close()
            thread.join()
            asleep.close()
            self.server_close()

    def _serve(self, asleep: socket.socket) -> None:
        with selectors.DefaultSelector() as selector:
            selector.register(self, selectors.EVENT_READ)
            selector.register(asleep, selectors.EVENT_READ)
            while asleep not in (
                ready := [key.fileobj for key, _ in selector.select()]
            ):
                if self in ready:
                    self._handle_request_noblock()
