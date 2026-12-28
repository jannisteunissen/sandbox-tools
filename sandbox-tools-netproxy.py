#!/usr/bin/env python3
"""Filtering HTTP proxy and sandbox relay for sandbox-tools.

This helper has three modes, all using only the Python standard library:

  proxy  Runs on the host, listens on a Unix socket that is bind-mounted
         into the sandbox, and acts as an HTTP/HTTPS proxy.  Only hostnames
         on the allowlist are reachable.  Private, loopback and link-local
         addresses are always refused, even when their hostname is
         allowlisted.

  relay  Runs inside the sandbox, listens on 127.0.0.1 and forwards to the
         proxy's Unix socket.  This lets ordinary programs use the usual
         HTTP_PROXY/HTTPS_PROXY environment variables.

  check  Validates declared domain entries against the allowlists and
         reports which ones are not yet allowed.

The proxy must not be reachable without the relay: the sandbox has its own
network namespace with no route to anything except its loopback interface.
"""

import argparse
import ipaddress
import os
import select
import socket
import socketserver
import sys
from urllib.parse import urlsplit

DEFAULT_PORTS = (80, 443)
LOCAL_SUFFIXES = (".localhost", ".local", ".internal", ".home.arpa")
LOCAL_NAMES = ("localhost", "home.arpa")

# Some networks are not reliably covered by ipaddress.is_global on all
# Python versions, or are documented examples rather than real hosts.
EXTRA_BLOCKED_NETWORKS = (
    "0.0.0.0/8",
    "10.0.0.0/8",
    "100.64.0.0/10",
    "127.0.0.0/8",
    "169.254.0.0/16",
    "172.16.0.0/12",
    "192.0.0.0/24",
    "192.0.2.0/24",
    "192.168.0.0/16",
    "198.18.0.0/15",
    "198.51.100.0/24",
    "203.0.113.0/24",
    "224.0.0.0/4",
    "240.0.0.0/4",
    "::/128",
    "::1/128",
    "::ffff:0:0/96",
    "64:ff9b::/96",
    "100::/64",
    "2001::/32",
    "2001:db8::/32",
    "2002::/16",
    "fc00::/7",
    "fe80::/10",
    "fec0::/10",
    "ff00::/8",
)
BLOCKED_NETWORKS = tuple(ipaddress.ip_network(n) for n in EXTRA_BLOCKED_NETWORKS)

STATUS_TEXT = {
    400: "Bad Request",
    403: "Forbidden",
    431: "Request Header Fields Too Large",
    502: "Bad Gateway",
}


class ProxyError(Exception):
    """An error that should be reported to the proxy client."""

    def __init__(self, status, detail):
        super().__init__(detail)
        self.status = status
        self.detail = detail


def strip_entry(raw):
    """Return RAW without comments and surrounding whitespace, or None."""
    text = raw.strip()
    if not text or text.startswith("#"):
        return None
    # Remove an inline comment only when preceded by whitespace; '#' is not
    # valid in hostnames anyway, but this keeps error messages sensible.
    for idx, char in enumerate(text):
        if char == "#" and (idx == 0 or text[idx - 1].isspace()):
            text = text[:idx].strip()
            break
    return text or None


def is_ip_literal(host):
    """Return True if HOST is a literal IPv4 or IPv6 address."""
    try:
        ipaddress.ip_address(host)
        return True
    except ValueError:
        return False


def normalize_hostname(host):
    """Return a lowercase ASCII hostname, checking the label syntax."""
    host = host.strip()
    if host.startswith("[") and host.endswith("]"):
        host = host[1:-1]
    host = host.lower()
    if host.endswith("."):
        host = host[:-1]
    if not host:
        raise ValueError("empty hostname")
    if ":" in host or is_ip_literal(host):
        raise ValueError("IP addresses are not allowed; use a hostname")
    try:
        host = host.encode("idna").decode("ascii")
    except UnicodeError as exc:
        raise ValueError("invalid hostname") from exc
    if ":" in host or is_ip_literal(host):
        raise ValueError("IP addresses are not allowed; use a hostname")
    if len(host) > 253:
        raise ValueError("hostname too long")
    labels = host.split(".")
    if any(not label for label in labels):
        raise ValueError("empty label in hostname")
    for label in labels:
        if len(label) > 63:
            raise ValueError("hostname label too long")
        if label[0] == "-" or label[-1] == "-":
            raise ValueError("hostname label starts or ends with '-'")
        if not all(ch.isalnum() or ch == "-" for ch in label):
            raise ValueError("invalid character in hostname")
    return host


def parse_host_port(text, default_port=None, require_port=False):
    """Parse HOST[:PORT] (with optional bracketed IPv6) into (HOST, PORT)."""
    text = text.strip()
    if not text:
        raise ValueError("empty host")
    if text.startswith("["):
        end = text.find("]")
        if end < 0:
            raise ValueError("unterminated IPv6 bracket")
        host = text[1:end]
        rest = text[end + 1:]
        if rest.startswith(":"):
            port_text = rest[1:]
            if not port_text.isdigit():
                raise ValueError("invalid port")
            port = int(port_text)
        elif rest:
            raise ValueError("unexpected text after IPv6 address")
        else:
            port = default_port
    elif text.count(":") > 1:
        # Unbracketed IPv6 literal.  It will be refused later.
        host = text
        port = default_port
    elif ":" in text:
        host, port_text = text.rsplit(":", 1)
        if not port_text.isdigit():
            raise ValueError("invalid port")
        port = int(port_text)
    else:
        host = text
        port = default_port
    if port is None:
        if require_port:
            raise ValueError("port is required")
    elif not 1 <= port <= 65535:
        raise ValueError("port out of range")
    return host, port


def normalize_rule(raw, allow_wildcard=True):
    """Parse a whitelist entry into (HOST, WILDCARD, PORT_or_None).

    Return None for blank/comment lines.  Raise ValueError for malformed
    entries or wildcards when ALLOW_WILDCARD is false.
    """
    text = strip_entry(raw)
    if text is None:
        return None
    text = text.lower()
    if "://" in text:
        text = text.split("://", 1)[1]
    for sep in "/?#":
        if sep in text:
            text = text.split(sep, 1)[0]
    wildcard = False
    if text.startswith("*."):
        if not allow_wildcard:
            raise ValueError("wildcards are not allowed here")
        wildcard = True
        text = text[2:]
    elif "*" in text:
        raise ValueError("wildcard must be '*.domain'")
    if not text:
        raise ValueError("empty domain")
    host, port = parse_host_port(text, default_port=None)
    host = normalize_hostname(host)
    if wildcard and "." not in host:
        raise ValueError("wildcard domain needs at least two labels")
    return host, wildcard, port


def format_rule(rule):
    """Return the canonical string form of a rule."""
    host, wildcard, port = rule
    result = ("*." if wildcard else "") + host
    if port is not None:
        result += f":{port}"
    return result


def rule_matches(rule, host, port):
    """Return True if RULE matches HOST on PORT."""
    rule_host, wildcard, rule_port = rule
    if rule_port is None:
        if port not in DEFAULT_PORTS:
            return False
    elif port != rule_port:
        return False
    if wildcard:
        return host.endswith("." + rule_host)
    return host == rule_host


def blocked_name_reason(host):
    """Return a reason string if HOST must not be resolved, else None."""
    if ":" in host or is_ip_literal(host):
        return "IP address literals are not allowed"
    if host in LOCAL_NAMES or host.endswith(LOCAL_SUFFIXES):
        return "local hostname"
    if "." not in host:
        return "single-label local hostname"
    return None


def blocked_ip_reason(address):
    """Return a reason string if ADDRESS is local/private/reserved, else None."""
    raw = address.split("%", 1)[0]
    try:
        addr = ipaddress.ip_address(raw)
    except ValueError:
        return "unparseable address"
    if isinstance(addr, ipaddress.IPv6Address) and addr.ipv4_mapped:
        addr = addr.ipv4_mapped
    if any(addr in network for network in BLOCKED_NETWORKS):
        if addr.is_loopback:
            return "loopback address"
        if addr.is_link_local:
            return "link-local address"
        if addr.is_multicast:
            return "multicast address"
        if addr.is_private:
            return "private address"
        return "reserved address"
    if not addr.is_global:
        return "non-public address"
    return None


def resolve_vetted(host, port):
    """Resolve HOST and return vetted getaddrinfo entries, or raise ProxyError.

    Every returned address is checked before a connection is attempted.
    The caller connects to one of the returned sockaddr tuples directly,
    so DNS is not consulted a second time (no DNS rebinding window).
    """
    try:
        infos = socket.getaddrinfo(host, port, 0, socket.SOCK_STREAM)
    except socket.gaierror as exc:
        raise ProxyError(502, f"could not resolve {host}: {exc}") from exc
    if not infos:
        raise ProxyError(502, f"could not resolve {host}: no addresses")
    blocked = []
    seen = set()
    vetted = []
    for family, socktype, proto, canonname, sockaddr in infos:
        ip = sockaddr[0]
        key = (family, sockaddr)
        if key in seen:
            continue
        seen.add(key)
        reason = blocked_ip_reason(ip)
        if reason:
            blocked.append((ip, reason))
        else:
            vetted.append((family, socktype, proto, canonname, sockaddr))
    if blocked:
        details = ", ".join(f"{ip} ({reason})" for ip, reason in blocked)
        raise ProxyError(403, f"{host} resolves to blocked address {details}")
    if not vetted:
        raise ProxyError(502, f"could not resolve {host}")
    return vetted


def connect_vetted(infos, port, timeout=10):
    """Connect to one of the validated getaddrinfo entries."""
    last_error = None
    for family, socktype, proto, _canonname, sockaddr in infos:
        sock = socket.socket(family, socktype, proto)
        sock.settimeout(timeout)
        try:
            sock.connect(sockaddr)
            sock.settimeout(None)
            return sock
        except OSError as exc:
            last_error = exc
            sock.close()
    raise ProxyError(502, f"could not connect to port {port}: {last_error}")


class Policy:
    """Domain whitelist."""

    def __init__(self, rules):
        self.rules = list(rules)

    def allows(self, host, port):
        return any(rule_matches(rule, host, port) for rule in self.rules)

    def authorize(self, host, port):
        """Return (HOST, getaddrinfo entries) for HOST:PORT or raise."""
        host = host.strip()
        if host.startswith("[") and host.endswith("]"):
            host = host[1:-1]
        host = host.rstrip(".").lower()
        target = f"{host}:{port}"
        try:
            host = normalize_hostname(host)
        except ValueError as exc:
            reason = blocked_name_reason(host)
            if reason:
                raise ProxyError(403, f"{target} blocked ({reason})") from exc
            raise ProxyError(400, f"invalid hostname {target}: {exc}") from exc
        reason = blocked_name_reason(host)
        if reason:
            raise ProxyError(403, f"{target} blocked ({reason})")
        if not self.allows(host, port):
            raise ProxyError(403, f"{target} is not on the whitelist")
        infos = resolve_vetted(host, port)
        return host, infos


def load_rules(rule_files, inline_entries):
    """Return parsed rules from RULE_FILES and INLINE_ENTRIES.

    Raise ValueError for unreadable or symlinked files and malformed entries.
    """
    rules = []
    for path in rule_files:
        if os.path.islink(path):
            raise ValueError(f"refusing symlinked whitelist file: {path}")
        try:
            with open(path, encoding="utf-8") as handle:
                lines = list(handle)
        except (OSError, UnicodeError) as exc:
            raise ValueError(f"could not read whitelist file {path}: {exc}") from exc
        for lineno, line in enumerate(lines, 1):
            try:
                rule = normalize_rule(line)
            except ValueError as exc:
                raise ValueError(
                    f"{path}:{lineno}: invalid whitelist entry: {exc}"
                ) from exc
            if rule:
                rules.append(rule)
    for entry in inline_entries:
        try:
            rule = normalize_rule(entry)
        except ValueError as exc:
            raise ValueError(f"invalid whitelist entry {entry!r}: {exc}") from exc
        if rule:
            rules.append(rule)
    return rules


def read_headers(conn, limit=65536):
    """Read an HTTP header block.  Return (headers_bytes, leftover) or None."""
    data = b""
    while True:
        idx = data.find(b"\r\n\r\n")
        sep_len = 4
        if idx < 0:
            idx = data.find(b"\n\n")
            sep_len = 2
        if idx >= 0:
            return data[:idx], data[idx + sep_len:]
        if len(data) > limit:
            raise ProxyError(431, "request headers too large")
        chunk = conn.recv(4096)
        if not chunk:
            return None
        data += chunk


def parse_header_lines(head):
    """Return (request_line, [(name, value), ...])."""
    lines = head.decode("latin-1").replace("\r\n", "\n").split("\n")
    if not lines or not lines[0].strip():
        raise ProxyError(400, "empty request")
    request_line = lines[0]
    headers = []
    for line in lines[1:]:
        if not line.strip():
            continue
        if ":" not in line:
            raise ProxyError(400, "malformed header")
        name, value = line.split(":", 1)
        name = name.strip()
        if not name:
            raise ProxyError(400, "malformed header name")
        headers.append((name, value.strip()))
    return request_line, headers


def send_error(conn, status, detail):
    """Send an HTTP error response to a proxy client."""
    phrase = STATUS_TEXT.get(status, "Error")
    body = f"sandbox-tools network proxy: {detail}\n".encode("utf-8")
    response = (
        f"HTTP/1.1 {status} {phrase}\r\n"
        "Content-Type: text/plain; charset=utf-8\r\n"
        f"Content-Length: {len(body)}\r\n"
        "Connection: close\r\n"
        "\r\n"
    ).encode("ascii") + body
    try:
        conn.sendall(response)
    except OSError:
        pass


def relay_sockets(left, right, idle_timeout=None):
    """Copy bytes both ways until both directions are closed."""
    open_left = True
    open_right = True
    while open_left or open_right:
        readers = []
        if open_left:
            readers.append(left)
        if open_right:
            readers.append(right)
        if not readers:
            break
        try:
            readable, _, _ = select.select(readers, [], [], idle_timeout)
        except (OSError, ValueError):
            break
        if not readable:
            break
        for sock in readable:
            other = right if sock is left else left
            try:
                data = sock.recv(65536)
            except OSError:
                data = b""
            if not data:
                if sock is left:
                    open_left = False
                else:
                    open_right = False
                try:
                    other.shutdown(socket.SHUT_WR)
                except OSError:
                    pass
            else:
                try:
                    other.sendall(data)
                except OSError:
                    return


def find_header(headers, wanted):
    """Return all values for header WANTED (case-insensitive)."""
    wanted = wanted.lower()
    return [value for name, value in headers if name.lower() == wanted]


def parse_proxy_request(target, headers):
    """Return (host, port, path) for a non-CONNECT proxy request."""
    host_headers = find_header(headers, "host")
    if len(host_headers) > 1:
        raise ProxyError(400, "multiple Host headers")

    if target.lower().startswith("http://"):
        parsed = urlsplit(target)
        if parsed.username is not None or parsed.password is not None:
            raise ProxyError(400, "userinfo is not allowed in proxy target")
        if not parsed.hostname:
            raise ProxyError(400, "missing host in proxy target")
        try:
            port = parsed.port
        except ValueError as exc:
            raise ProxyError(400, "invalid port in proxy target") from exc
        if port is None:
            port = 80
        elif not 1 <= port <= 65535:
            raise ProxyError(400, "invalid port in proxy target")
        host = parsed.hostname
        path = parsed.path or "/"
        if parsed.query:
            path += "?" + parsed.query
        if parsed.fragment:
            raise ProxyError(400, "fragments are not allowed in proxy requests")
        if host_headers:
            try:
                hhost, hport = parse_host_port(host_headers[0], default_port=80)
            except ValueError as exc:
                raise ProxyError(400, "invalid Host header") from exc
            if (hhost.lower().rstrip(".") != host.lower().rstrip(".")
                    or hport != port):
                raise ProxyError(400, "Host header does not match request target")
    elif target.startswith("/"):
        if not host_headers:
            raise ProxyError(400, "missing Host header")
        try:
            host, port = parse_host_port(host_headers[0], default_port=80)
        except ValueError as exc:
            raise ProxyError(400, "invalid Host header") from exc
        if "/" in host or "?" in host:
            raise ProxyError(400, "invalid Host header")
        path = target
    else:
        raise ProxyError(400, "unsupported proxy request target")

    return host, port, path


class ProxyHandler(socketserver.StreamRequestHandler):
    """Handle one HTTP proxy connection from the sandbox relay."""

    def handle(self):
        conn = self.connection
        try:
            conn.settimeout(60)
            result = read_headers(conn)
            if result is None:
                return
            head, leftover = result
            request_line, headers = parse_header_lines(head)
            parts = request_line.split()
            if len(parts) != 3:
                raise ProxyError(400, "malformed request line")
            method, target, version = parts
            if not method.isalpha():
                raise ProxyError(400, "invalid method")
            if not version.upper().startswith("HTTP/1."):
                raise ProxyError(400, "unsupported HTTP version")

            if method.upper() == "CONNECT":
                self._handle_connect(conn, target, leftover)
            else:
                self._handle_http(conn, method, target, headers, leftover)
        except ProxyError as exc:
            send_error(conn, exc.status, exc.detail)
        except (BrokenPipeError, ConnectionResetError, socket.timeout):
            pass
        except Exception as exc:  # Keep one bad request from killing the proxy.
            send_error(conn, 400, f"proxy error: {exc}")

    def _handle_connect(self, conn, target, leftover):
        try:
            host, port = parse_host_port(target, default_port=443,
                                         require_port=False)
        except ValueError as exc:
            raise ProxyError(400, f"invalid CONNECT target: {exc}") from exc
        host, infos = self.server.policy.authorize(host, port)
        remote = connect_vetted(infos, port)
        try:
            conn.sendall(
                b"HTTP/1.1 200 Connection established\r\n"
                b"Proxy-Agent: sandbox-tools\r\n\r\n")
            if leftover:
                remote.sendall(leftover)
            conn.settimeout(None)
            remote.settimeout(None)
            relay_sockets(conn, remote)
        finally:
            remote.close()

    def _handle_http(self, conn, method, target, headers, leftover):
        host, port, path = parse_proxy_request(target, headers)
        host, infos = self.server.policy.authorize(host, port)
        remote = connect_vetted(infos, port)
        try:
            out_headers = []
            for name, value in headers:
                lname = name.lower()
                if lname in ("host", "proxy-connection", "connection",
                             "keep-alive", "proxy-authorization"):
                    continue
                out_headers.append(f"{name}: {value}")
            host_value = host if port == 80 else f"{host}:{port}"
            out_headers.insert(0, f"Host: {host_value}")
            out_headers.append("Connection: close")
            out = (f"{method} {path} HTTP/1.1\r\n"
                   + "\r\n".join(out_headers) + "\r\n\r\n").encode(
                       "latin-1", "replace")
            remote.sendall(out + leftover)
            conn.settimeout(None)
            remote.settimeout(None)
            # One request per connection: forcing Connection: close
            # prevents a second request from reusing an approved tunnel.
            relay_sockets(conn, remote, idle_timeout=60)
        finally:
            remote.close()


class ThreadingUnixServer(socketserver.ThreadingMixIn,
                          socketserver.UnixStreamServer):
    daemon_threads = True
    allow_reuse_address = True


def run_check(args):
    """Validate declared entries and report whether the policy allows them."""
    try:
        policy = Policy(load_rules(args.rules, args.allow))
        results = []
        for raw in args.entries:
            try:
                rule = normalize_rule(raw, allow_wildcard=False)
            except ValueError as exc:
                raise ValueError(f"invalid domain {raw!r}: {exc}") from exc
            if rule is None:
                raise ValueError(f"invalid domain {raw!r}: empty domain")
            host, _wildcard, port = rule
            reason = blocked_name_reason(host)
            if reason:
                raise ValueError(f"refusing {raw!r}: {reason}")
            if port is not None:
                allowed = policy.allows(host, port)
            else:
                allowed = (policy.allows(host, 80)
                           and policy.allows(host, 443))
            results.append(("allowed" if allowed else "missing",
                            format_rule(rule)))
    except ValueError as exc:
        print(f"sandbox-tools-netproxy: {exc}", file=sys.stderr)
        return 2
    for status, entry in results:
        print(f"{status}\t{entry}")
    return 0


def run_proxy(args):
    """Run the host-side filtering proxy."""
    try:
        policy = Policy(load_rules(args.rules, args.allow))
    except ValueError as exc:
        print(f"sandbox-tools-netproxy: {exc}", file=sys.stderr)
        return 2
    if args.ready_file:
        try:
            os.unlink(args.ready_file)
        except FileNotFoundError:
            pass
    try:
        os.unlink(args.socket)
    except FileNotFoundError:
        pass

    server = ThreadingUnixServer(args.socket, ProxyHandler,
                                 bind_and_activate=False)
    server.policy = policy
    server.request_queue_size = 64
    try:
        server.server_bind()
        os.chmod(args.socket, 0o600)
        server.server_activate()
        if args.ready_file:
            with open(args.ready_file, "w", encoding="utf-8") as handle:
                handle.write("ready\n")
        server.serve_forever(poll_interval=0.2)
    finally:
        server.server_close()


def run_relay(args):
    """Run the in-sandbox TCP-to-Unix-socket relay."""
    listen_host, listen_port = parse_host_port(args.listen,
                                               require_port=True)
    if args.ready_file:
        try:
            os.unlink(args.ready_file)
        except FileNotFoundError:
            pass

    unix_path = args.unix

    class RelayHandler(socketserver.BaseRequestHandler):
        def handle(self):
            upstream = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
            try:
                upstream.connect(unix_path)
                self.request.settimeout(None)
                upstream.settimeout(None)
                relay_sockets(self.request, upstream)
            except OSError:
                pass
            finally:
                try:
                    upstream.close()
                except OSError:
                    pass

    class ThreadingTCPServer(socketserver.ThreadingMixIn,
                             socketserver.TCPServer):
        allow_reuse_address = True
        daemon_threads = True

    server = ThreadingTCPServer((listen_host, listen_port), RelayHandler)
    if args.ready_file:
        with open(args.ready_file, "w", encoding="utf-8") as handle:
            handle.write("ready\n")
    try:
        server.serve_forever(poll_interval=0.2)
    finally:
        server.server_close()


def add_rule_args(parser):
    parser.add_argument("--rules", action="append", default=[],
                        help="whitelist file (repeatable)")
    parser.add_argument("--allow", action="append", default=[],
                        help="inline whitelist entry (repeatable)")


def build_parser():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="mode", required=True)

    proxy = sub.add_parser("proxy", help="host-side filtering HTTP proxy")
    proxy.add_argument("--socket", required=True,
                       help="Unix socket to listen on")
    add_rule_args(proxy)
    proxy.add_argument("--ready-file",
                       help="write this file once the socket is listening")
    proxy.set_defaults(func=run_proxy)

    check = sub.add_parser("check", help="check declared domains")
    add_rule_args(check)
    check.add_argument("entries", nargs="*",
                       help="declared host[:port] entries")
    check.set_defaults(func=run_check)

    relay = sub.add_parser("relay", help="sandbox TCP-to-Unix relay")
    relay.add_argument("--listen", required=True,
                       help="TCP address to listen on inside the sandbox")
    relay.add_argument("--unix", required=True,
                       help="proxy Unix socket path inside the sandbox")
    relay.add_argument("--ready-file",
                       help="write this file once the relay is listening")
    relay.set_defaults(func=run_relay)
    return parser


def main(argv=None):
    parser = build_parser()
    args = parser.parse_args(argv)
    try:
        return args.func(args)
    except KeyboardInterrupt:
        return 130
    except OSError as exc:
        print(f"sandbox-tools-netproxy: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    sys.exit(main())
