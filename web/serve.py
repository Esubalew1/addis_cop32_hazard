# Serves the interactive map as a live page: python3 web/serve.py [port], then open http://localhost:8080
import gzip, os, sys
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
F = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "Addis_COP32_Interactive_Map.html")
memo = {}
def page():
    t = os.path.getmtime(F)
    if memo.get("t") != t:
        memo.update(t=t, z=gzip.compress(open(F, "rb").read(), 6))
    return memo["z"]
class H(BaseHTTPRequestHandler):
    def do_GET(self):
        if self.path.split("?")[0] not in ("/", "/index.html"):
            return self.send_error(404)
        z = page()
        self.send_response(200)
        for k, v in (("Content-Type", "text/html; charset=utf-8"), ("Content-Encoding", "gzip"), ("Content-Length", str(len(z))),
                     ("Cache-Control", "no-cache"), ("Referrer-Policy", "strict-origin-when-cross-origin")):
            self.send_header(k, v)
        self.end_headers()
        self.wfile.write(z)
    def log_message(self, *a): pass
ThreadingHTTPServer(("0.0.0.0", int(sys.argv[1]) if len(sys.argv) > 1 else 8080), H).serve_forever()
