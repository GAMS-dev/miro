"""GAMS Engine endpoints used when logging in to MIRO Server via OpenID Connect."""

import json
from http.server import BaseHTTPRequestHandler, HTTPServer
from urllib.parse import parse_qs, urlparse

USERNAME = "oidc_user"
TOKEN = "stub-token"
LOGIN = ("POST", "/auth/oidc-providers/login")
RESPONSES = {
    LOGIN: {"token": TOKEN},
    ("GET", "/users/"): [{"username": USERNAME, "roles": [], "deleted": False}],
    ("GET", "/permissions"): {"permission": 5},
    ("GET", "/user-groups"): [],
}


class Handler(BaseHTTPRequestHandler):
    def authorized(self, endpoint):
        if endpoint != LOGIN:
            return self.headers.get("Authorization") == f"Bearer {TOKEN}"
        body = self.rfile.read(int(self.headers.get("Content-Length", 0))).decode()
        id_token = parse_qs(body).get("id_token", [""])[0]
        return id_token.count(".") == 2

    def respond(self):
        path = urlparse(self.path).path
        endpoint = next(
            (e for e in RESPONSES if e[0] == self.command and path.endswith(e[1])), None
        )
        if endpoint is None:
            status, body = 404, {"message": "Not found"}
        elif not self.authorized(endpoint):
            status, body = 401, {"message": "Unauthorized"}
        else:
            status, body = 200, RESPONSES[endpoint]
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.end_headers()
        self.wfile.write(json.dumps(body).encode())

    do_GET = do_POST = respond


if __name__ == "__main__":
    HTTPServer(("", 8000), Handler).serve_forever()
