"""Serve the local QuickStats WebR build for the browser acceptance test."""
import argparse
from functools import partial
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path


class TestHandler(SimpleHTTPRequestHandler):
    def end_headers(self):
        self.send_header("Cross-Origin-Embedder-Policy", "require-corp")
        self.send_header("Cross-Origin-Opener-Policy", "same-origin")
        self.send_header("Cache-Control", "no-store")
        super().end_headers()


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--port", type=int, default=8765)
    args = parser.parse_args()
    docs = Path(__file__).resolve().parents[1] / "docs"
    with ThreadingHTTPServer(("127.0.0.1", args.port),
                             partial(TestHandler, directory=str(docs))) as httpd:
        print(f"QuickStats test server: http://127.0.0.1:{args.port}/", flush=True)
        httpd.serve_forever()
