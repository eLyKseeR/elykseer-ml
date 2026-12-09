# a minimal IMAP4rev1 server with one mailbox in memory, for the tests: only what
# libcurl and elykseer-base/imapaccess.ml send, with the answers of Dovecot.
# User "lxr", password "s3cr3t"
# usage: python3 -I imap.py
import re, socketserver, threading

messages = {}           # uid -> [bytes, deleted]
next_uid = [1]
lock = threading.Lock()

def subject(data):
    m = re.search(rb"(?im)^Subject: (.*?)\r?$", data.split(b"\r\n\r\n")[0])
    return m.group(1).decode() if m else ""

def body(data):
    return data.split(b"\r\n\r\n", 1)[1]

def unquote(s):
    s = s.strip()
    return s[1:-1].replace('\\"', '"').replace("\\\\", "\\") if s.startswith('"') else s

class H(socketserver.StreamRequestHandler):
    def send(self, line):
        self.wfile.write(line.encode() + b"\r\n")
    def handle(self):
        self.user = None
        self.send("* OK ready")
        while True:
            line = self.rfile.readline().decode(errors="replace").rstrip("\r\n")
            if not line:
                return
            tag, _, rest = line.partition(" ")
            cmd, _, args = rest.partition(" ")
            cmd = cmd.upper()
            if cmd == "CAPABILITY":
                self.send("* CAPABILITY IMAP4rev1 UIDPLUS")
                self.send(tag + " OK")
            elif cmd == "LOGOUT":
                self.send("* BYE")
                self.send(tag + " OK")
                return
            elif cmd == "LOGIN":
                user, password = (unquote(a) for a in args.split(" ", 1))
                if (user, password) == ("lxr", "s3cr3t"):
                    self.user = user
                    self.send(tag + " OK")
                else:
                    self.send(tag + " NO [AUTHENTICATIONFAILED] no")
            elif self.user is None:
                self.send(tag + " NO login first")
            elif cmd == "NOOP":
                self.send(tag + " OK")
            elif cmd == "SELECT":
                if unquote(args).upper() != "INBOX":
                    self.send(tag + " NO no such mailbox")
                else:
                    with lock:
                        self.send("* %d EXISTS" % len(messages))
                    self.send("* OK [UIDVALIDITY 1]")
                    self.send(tag + " OK [READ-WRITE]")
            elif cmd == "APPEND":
                m = re.match(r'(\S+).*\{(\d+)(\+?)\}$', args)
                if not m or unquote(m.group(1)).upper() != "INBOX":
                    self.send(tag + " NO [TRYCREATE] no such mailbox")
                    continue
                if not m.group(3):
                    self.send("+ go on")
                n = int(m.group(2))
                data = self.rfile.read(n)
                self.rfile.readline()
                if len(data) < n:
                    return              # the client went away: store nothing
                with lock:
                    messages[next_uid[0]] = [data, False]
                    next_uid[0] += 1
                self.send(tag + " OK")
            elif cmd == "UID":
                self.uid(tag, args)
            else:
                self.send(tag + " BAD unknown command")
    def uid(self, tag, args):
        sub, _, args = args.partition(" ")
        sub = sub.upper()
        with lock:
            if sub == "SEARCH":
                text = unquote(args.split("SUBJECT ", 1)[1])
                # looser than a substring, as Dovecot: "[x]" also finds "[x.tag]"
                found = [u for u, (d, gone) in sorted(messages.items()) if not gone and text.rstrip("]") in subject(d)]
                self.send("* SEARCH" + "".join(" %d" % u for u in found))
            else:
                which, _, what = args.partition(" ")
                for u in [int(x) for x in which.split(",")]:
                    if u not in messages:
                        continue
                    if sub == "STORE":
                        messages[u][1] = True
                    elif sub == "EXPUNGE":
                        if messages[u][1]:
                            del messages[u]
                            self.send("* 1 EXPUNGE")
                    elif sub == "FETCH":
                        self.fetch(u, what.upper(), messages[u][0])
        self.send(tag + " OK")
    def fetch(self, u, what, data):
        if "BODYSTRUCTURE" in what:
            self.send('* 1 FETCH (UID %d BODYSTRUCTURE ("application" "octet-stream" NIL NIL NIL "base64" %d NIL NIL NIL NIL))'
                      % (u, len(body(data))))
        elif "ENVELOPE" in what:
            self.send('* 1 FETCH (UID %d ENVELOPE (NIL "%s" NIL NIL NIL NIL NIL NIL NIL NIL))' % (u, subject(data)))
        else:
            part = body(data) if "[TEXT]" in what else data
            self.send("* 1 FETCH (UID %d BODY[TEXT] {%d}" % (u, len(part)))
            self.wfile.write(part)
            self.send(")")

class S(socketserver.ThreadingTCPServer):
    daemon_threads = True
    def handle_error(self, request, client_address):
        pass

server = S(("127.0.0.1", 0), H)
print(server.server_address[1], flush=True)
server.serve_forever()
