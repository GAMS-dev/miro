"""GAMS Engine endpoints used when logging in to MIRO Server via OpenID Connect."""

import json
from http.server import BaseHTTPRequestHandler, HTTPServer
from urllib.parse import urlparse

USERNAME = "oidc_user"
RESPONSES = {
    ("POST", "/auth/oidc-providers/login"): {"token": "stub-token"},
    ("GET", "/users/"): [{"username": USERNAME, "roles": [], "deleted": False}],
    ("GET", "/permissions"): {"permission": 5},
    ("GET", "/user-groups"): [],
}


class Handler(BaseHTTPRequestHandler):
    def respond(self):
        path = urlparse(self.path).path
        body = next(
            (v for (m, p), v in RESPONSES.items() if m == self.command and path.endswith(p)),
            None,
        )
        self.send_response(404 if body is None else 200)
        self.send_header("Content-Type", "application/json")
        self.end_headers()
        self.wfile.write(json.dumps({"message": "Not found"} if body is None else body).encode())

    do_GET = do_POST = respond


if __name__ == "__main__":
    HTTPServer(("", 8000), Handler).serve_forever()
