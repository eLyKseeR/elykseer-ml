# a minimal WebDAV server over a directory, for the tests, with the answers of
# Apache mod_dav where the client depends on them. User "lxr", password "s3cr3t"
# usage: python3 -I webdav.py <directory>
import base64, http.server, os, sys, urllib.parse

ROOT = sys.argv[1]
AUTH = "Basic " + base64.b64encode(b"lxr:s3cr3t").decode()

class H(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"
    def fs(self, path=None):
        p = urllib.parse.unquote(urllib.parse.urlparse(path or self.path).path)
        if ".." in p.split("/"):
            raise ValueError(p)
        return ROOT + p
    def answer(self, code, body=b""):
        self.send_response(code)
        if code != 204:
            self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        if self.command != "HEAD" and code != 204:
            self.wfile.write(body)
    def parse_request(self):
        if not super().parse_request():
            return False
        if self.headers.get("Authorization") != AUTH:
            self.close_connection = True
            self.send_response(401)
            self.send_header("WWW-Authenticate", 'Basic realm="t"')
            self.send_header("Content-Length", "0")
            self.end_headers()
            return False
        return True
    def do_GET(self):
        try:
            data = open(self.fs(), "rb").read()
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
        if len(data) < n:
            return
        path = self.fs()
        if not os.path.isdir(os.path.dirname(path)):
            return self.answer(409)
        with open(path, "wb") as f:
            f.write(data)
        self.answer(201)
    def do_MKCOL(self):
        path = self.fs().rstrip("/")
        if os.path.exists(path):
            return self.answer(405)
        if not os.path.isdir(os.path.dirname(path)):
            return self.answer(409)
        os.mkdir(path)
        self.answer(201)
    def do_MOVE(self):
        source, target = self.fs(), self.fs(self.headers["Destination"])
        if not os.path.isfile(source):
            return self.answer(404)
        existed = os.path.exists(target)
        if existed and self.headers.get("Overwrite") == "F":
            return self.answer(412)
        os.replace(source, target)
        self.answer(204 if existed else 201)
    def do_DELETE(self):
        try:
            os.remove(self.fs())
        except OSError:
            return self.answer(404)
        self.answer(204)
    def do_PROPFIND(self):
        self.rfile.read(int(self.headers.get("Content-Length") or 0))
        path = self.fs()
        if not os.path.isdir(path):
            return self.answer(404)
        here = urllib.parse.urlparse(self.path).path.rstrip("/")
        names = [here + "/"] + [here + "/" + n + ("/" if os.path.isdir(os.path.join(path, n)) else "")
                                for n in sorted(os.listdir(path))]
        body = '<?xml version="1.0"?><D:multistatus xmlns:D="DAV:">' + "".join(
            "<D:response><D:href>%s</D:href></D:response>" % n for n in names) + "</D:multistatus>"
        self.answer(207, body.encode())
    def log_message(self, *args):
        pass

class S(http.server.ThreadingHTTPServer):
    def handle_error(self, request, client_address):
        pass

server = S(("127.0.0.1", 0), H)
print(server.server_address[1], flush=True)
server.serve_forever()
