# a minimal S3 server over a directory, for the tests: objects only, and it checks
# no signatures (the conformance tests against MinIO do)
# usage: python3 -I s3.py <directory> [seconds to wait before answering a GET]
import http.server, os, sys, time

ROOT = sys.argv[1]
DELAY = float(sys.argv[2]) if len(sys.argv) > 2 else 0

class H(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"
    def answer(self, code, body=b""):
        self.send_response(code)
        if code != 204:
            self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        if self.command != "HEAD" and code != 204:
            self.wfile.write(body)
    def do_GET(self):
        if self.command == "GET":
            time.sleep(DELAY)
        try:
            data = open(ROOT + self.path, "rb").read()
        except OSError:
            return self.answer(404)
        r = self.headers.get("Range")
        if r and self.command == "GET":
            a, b = map(int, r.split("=")[1].split("-"))
            return self.answer(206, data[a:b + 1])
        self.answer(200, data)
    do_HEAD = do_GET
    def do_PUT(self):
        n = int(self.headers["Content-Length"])
        data = self.rfile.read(n)
        if len(data) < n:           # the client went away: store nothing
            return
        path = ROOT + self.path
        os.makedirs(os.path.dirname(path), exist_ok=True)
        with open(path + ".tmp", "wb") as f:
            f.write(data)
        os.replace(path + ".tmp", path)
        self.answer(200)
    def do_DELETE(self):
        try:
            os.remove(ROOT + self.path)
        except OSError:
            pass
        self.answer(204)
    def log_message(self, *args):
        pass

class S(http.server.ThreadingHTTPServer):
    def handle_error(self, request, client_address):
        pass                        # clients that cancel a transfer

server = S(("127.0.0.1", 0), H)
print(server.server_address[1], flush=True)
server.serve_forever()
