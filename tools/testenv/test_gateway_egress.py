"""Check startup, local HTTP, idle, and shutdown of a Linux gateway.

Run inside a fresh network namespace with only loopback up. See gateway-egress.yml.
The parser tests alone can run on any platform: pass --self-test.
"""

import argparse
from contextlib import contextmanager, suppress
import http.client
import ipaddress
import json
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import unittest


TRACE = (
    "execve,execveat,socket,socketpair,connect,sendto,sendmsg,sendmmsg,recvmsg,recvmmsg,"
    "io_uring_setup,io_uring_enter,io_uring_register,pidfd_getfd,setns"
)
CALL = re.compile(r"([a-z0-9_]+)\((.*)\) += (.*)")
EXIT = re.compile(r"\+\+\+ (exited with \d+|killed by SIG\w+(?: \(core dumped\))?) \+\+\+")
TOKEN = re.compile(r'"(?:[^"\\]|\\.)*"|[({\[)}\],"]')
ADDRESS = re.compile(
    r'\{sa_family=(AF_INET6?), sin6?_port=htons\((\d+)\), (?:.*?, )?'
    r'(?:sin_addr=inet_addr\("([^"\n]+)"\)|inet_pton\(AF_INET6, "([^"\n]+)", &sin6_addr\))'
    r'(?:, .*?)?\}'
)


def fields(text):
    """Split strace fields without treating payload text as syscall arguments."""
    stack, parts, start = [], [], 0
    pairs = {"(": ")", "{": "}", "[": "]"}
    for match in TOKEN.finditer(text):
        token = match[0]
        if token in pairs:
            stack.append(pairs[token])
        elif token in pairs.values():
            if not stack or stack.pop() != token:
                raise ValueError("unbalanced strace field")
        elif token == "," and not stack:
            parts.append(text[start:match.start()].strip())
            start = match.end()
        elif token == '"':
            raise ValueError("unterminated strace string")
    if stack:
        raise ValueError("unbalanced strace field")
    return [*parts, text[start:].strip()]


def message_address(text):
    """Extract a decoded msghdr destination, never one hidden in a payload."""
    if not text.startswith("{msg_name=") or not text.endswith("}"):
        raise ValueError("undecoded msghdr")
    return fields(text[1:-1])[0].removeprefix("msg_name=")


def violation(call, address, root):
    """Allow only namespace-local destinations, regardless of the syscall result."""
    if address == "NULL" and call != "connect":
        return None  # The socket is unconnected or its peer was already checked.
    if call == "connect" and re.fullmatch(r'\{sa_family=AF_UNSPEC(?:, sa_data="(?:[^"\\]|\\.)*")?\}', address):
        return None  # Disconnect a datagram socket.
    match = ADDRESS.fullmatch(address)
    if match:
        family, port, ipv4, ipv6 = match.groups()
        ip = ipaddress.ip_address(ipv4 or ipv6)
        if (family == "AF_INET6") != (ip.version == 6) or not 0 <= int(port) <= 65535:
            raise ValueError("invalid decoded IP endpoint")
        mapped = ip.ipv4_mapped if ip.version == 6 else None
        # Local stub resolvers can forward a DNS query on a normal host.
        if not (mapped or ip).is_loopback or int(port) in {53, 853}:
            return f"{call} {ip} port {port}"
        return None
    if re.fullmatch(r"\{sa_family=AF_NETLINK, nl_pid=0, nl_groups=(?:0x)?0+\}", address):
        return None  # Only NETLINK_ROUTE sockets are allowed below.
    if re.fullmatch(r'\{sa_family=AF_UNIX, sun_path=@"(?:[^"\\]|\\.)*"\}', address):
        return None  # Linux scopes abstract UNIX sockets to the network namespace.
    local = re.fullmatch(r'\{sa_family=AF_UNIX, sun_path="(/[^"\\]+)"\}', address)
    if local and Path(local[1]).resolve().is_relative_to(root):
        return None
    return f"{call} outside loopback or undecoded destination: {address[:160]}"


def inspect_call(name, args, result, root):
    """Return violations for one complete syscall record."""
    if name in {"execve", "execveat"}:
        return []
    if name in {"io_uring_setup", "io_uring_enter", "io_uring_register", "pidfd_getfd", "setns"}:
        return [f"{name} bypasses socket auditing or isolation"]
    args = fields(args)
    if name in {"socket", "socketpair"}:
        domain, kind, protocol = args[:3]
        kind = kind.split("|")[0]
        allowed = domain == "AF_UNIX" or (name == "socket" and (
            (domain in {"AF_INET", "AF_INET6"} and kind in {"SOCK_STREAM", "SOCK_DGRAM"})
            or (domain, kind, protocol) == ("AF_NETLINK", "SOCK_RAW", "NETLINK_ROUTE")
            or (domain, kind, protocol) == ("AF_NETLINK", "SOCK_DGRAM", "NETLINK_ROUTE")
        ))
        return [] if allowed else [f"{name} {domain} {kind} {protocol}"]
    if name in {"recvmsg", "recvmmsg"}:
        if result.startswith("-1 ") or (result == "0" and name == "recvmmsg"):
            return []
        # Ancillary data can carry a socket whose peer was never audited.
        if name == "recvmsg" and args[1].startswith("{") and args[1].endswith("}"):
            if "msg_controllen=0" in fields(args[1][1:-1]):
                return []
        return [f"{name} may import an unaudited socket"]
    if name == "connect":
        # glibc probes the local name cache. The namespace hides /run, so
        # only a missing socket rules out forwarding through that daemon.
        if (args[1] == '{sa_family=AF_UNIX, sun_path="/var/run/nscd/socket"}'
                and result == "-1 ENOENT (No such file or directory)"):
            return []
        addresses = [args[1]]
    elif name == "sendto":
        addresses = [args[4]]
    elif name == "sendmsg":
        addresses = [message_address(args[1])]
    elif name == "sendmmsg":
        # strace may show only the successfully sent prefix. A partial batch
        # does not prove that the first failed message stayed on loopback.
        if not re.fullmatch(r"\d+", result) or int(result) != int(args[2]):
            raise ValueError("incomplete sendmmsg batch")
        batch = args[1]
        if not batch.startswith("[") or not batch.endswith("]"):
            raise ValueError("undecoded sendmmsg batch")
        messages = fields(batch[1:-1]) if batch != "[]" else []
        if len(messages) != int(args[2]):
            raise ValueError("abbreviated sendmmsg batch")
        addresses = []
        for message in messages:
            if not message.startswith("{msg_hdr=") or not message.endswith("}"):
                raise ValueError("undecoded sendmmsg entry")
            addresses.append(message_address(fields(message[1:-1])[0].removeprefix("msg_hdr=")))
    else:
        raise ValueError(f"unexpected traced syscall: {name}")
    return [reason for addr in addresses if (reason := violation(name, addr, root))]


def audit(prefix, root):
    """Require a complete per-task trace and return violations with their TID."""
    files = sorted(prefix.parent.glob(prefix.name + ".*"))
    if not files:
        raise ValueError("strace created no task traces")
    exits, violations = {}, []
    for file in files:
        tid = int(file.suffix[1:])
        pending = None
        with file.open(encoding="utf-8", errors="strict") as lines:
            for number, line in enumerate(lines, 1):
                line = line.rstrip("\n")
                try:
                    if tid in exits:
                        raise ValueError("record after task exit")
                    if line.startswith("--- ") and line.endswith(" ---"):
                        continue
                    if match := EXIT.fullmatch(line):
                        if pending is not None:
                            raise ValueError("unfinished syscall at task exit")
                        exits[tid] = match[1]
                        continue
                    if line.endswith(" <unfinished ...>") and pending is None:
                        pending = line.removesuffix(" <unfinished ...>")
                        continue
                    if resume := re.fullmatch(r"<\.\.\. (\w+) resumed>(.*)", line):
                        if pending is None or not pending.startswith(resume[1] + "("):
                            raise ValueError("unmatched syscall resume")
                        line, pending = pending + resume[2], None
                    match = CALL.fullmatch(line)
                    if not match or pending is not None:
                        raise ValueError("unrecognized syscall record")
                    violations.extend((tid, reason) for reason in inspect_call(*match.groups(), root))
                except (IndexError, ValueError) as error:
                    raise ValueError(f"{file.name}:{number}: {error}") from error
        if tid not in exits:
            raise ValueError(f"{file.name}: missing task exit")
    return exits, violations


def check_isolation(host_netns):
    """Refuse to start the trace with host networking or elevated privileges."""
    if sys.platform != "linux" or os.getuid() == 0 or os.geteuid() == 0:
        raise ValueError("run as an unprivileged user on Linux")
    if not re.fullmatch(r"net:\[\d+\]", host_netns) or os.readlink("/proc/self/ns/net") == host_netns:
        raise ValueError("expected a fresh network namespace")
    status = dict(line.split(":", 1) for line in Path("/proc/self/status").read_text().splitlines())
    if status["NoNewPrivs"].strip() != "1" or any(
        int(status[name], 16) for name in ("CapEff", "CapPrm", "CapInh", "CapAmb", "CapBnd")
    ):
        raise ValueError("require no_new_privs and no capabilities")
    links = json.loads(subprocess.check_output(["ip", "-j", "link", "show"]))
    if len(links) != 1 or links[0]["ifname"] != "lo" or not {"LOOPBACK", "UP"} <= set(links[0]["flags"]):
        raise ValueError("network namespace must contain only an active loopback interface")
    for version in ("-4", "-6"):
        routes = json.loads(subprocess.check_output(["ip", "-j", version, "route", "show", "table", "all"]))
        if any(route.get("dev") != "lo" or "gateway" in route for route in routes):
            raise ValueError("unexpected route in isolated network namespace")


@contextmanager
def trace(root, label, command, env, strace):
    """Keep tracer errors separate from program output and kill on timeout."""
    prefix, log, errors = (root / f"{label}.{ext}" for ext in ("trace", "log", "errors"))
    # Redirect only the tracee's stderr. Any strace diagnostic invalidates the run.
    wrapper = "import os, sys; os.dup2(1, 2); os.execv(sys.argv[1], sys.argv[1:])"
    with log.open("wb") as output, errors.open("wb") as diagnostics:
        child = subprocess.Popen(
            [strace, "-ff", "-q", "-v", "-s", "256", "--kill-on-exit", "-o", str(prefix),
             "-e", f"trace={TRACE}", "--", sys.executable, "-I", "-B", "-c", wrapper, *command],
            cwd=env["HOME"], env=env, stdin=subprocess.DEVNULL, stdout=output, stderr=diagnostics,
            start_new_session=True, close_fds=True,
        )
        try:
            yield child, prefix, log
            if child.wait(timeout=20) != 0:
                raise ValueError(f"{label} exited with status {child.returncode}")
            if errors.stat().st_size:
                raise ValueError(f"{label} strace diagnostic: {errors.read_text(errors='replace')[:1000]}")
        except BaseException:
            if child.poll() is None:
                with suppress(ProcessLookupError):
                    os.killpg(child.pid, signal.SIGKILL)
                child.wait(timeout=5)
            if errors.stat().st_size:
                print(errors.read_text(errors="replace")[:1000], file=sys.stderr)
            if log.stat().st_size:
                print(log.read_text(errors="replace")[-4000:], file=sys.stderr)
            raise


PROBE = """
import errno, os, socket, subprocess, sys
if len(sys.argv) == 1:
    print(os.getpid(), flush=True)
    with socket.socket() as server, socket.socket() as client:
        server.bind(('127.0.0.1', 0))
        server.listen()
        client.connect(server.getsockname())
        with server.accept()[0] as peer:
            client.sendall(b'local')
            assert peer.recv(5, socket.MSG_WAITALL) == b'local'
    subprocess.run([sys.executable, '-I', '-B', __file__, 'child'], check=True)
else:
    for family, kind, mode, host, port in (
        (socket.AF_INET, socket.SOCK_STREAM, 'connect', '192.0.2.1', 443),
        (socket.AF_INET, socket.SOCK_DGRAM, 'connect', '192.0.2.2', 53),
        (socket.AF_INET, socket.SOCK_DGRAM, 'sendto', '198.51.100.1', 53),
        (socket.AF_INET6, socket.SOCK_DGRAM, 'sendmsg', '2001:db8::1', 123),
    ):
        with socket.socket(family, kind) as client:
            target = (host, port)
            try:
                if mode == 'connect':
                    client.connect(target)
                elif mode == 'sendto':
                    client.sendto(bytes.fromhex('123401000001000000000000076578616d706c650000010001'), target)
                else:
                    client.sendmsg([b'probe'], [], 0, target)
            except OSError as error:
                if error.errno not in (errno.ENETUNREACH, errno.EHOSTUNREACH):
                    raise
            else:
                raise RuntimeError(f'{mode} to {target} unexpectedly succeeded')
"""


def controls(root, env, strace):
    """Verify loopback succeeds and failed external calls in a child are caught."""
    program = root / "control.py"
    program.write_text(PROBE, encoding="utf-8")
    with trace(root, "control", [sys.executable, "-I", "-B", str(program)], env, strace) as run:
        child, prefix, log = run
        if child.wait(timeout=15) != 0:
            raise ValueError("loopback or failed egress control did not behave as expected")
    exits, found = audit(prefix, root)
    expected = {
        "connect 192.0.2.1 port 443", "connect 192.0.2.2 port 53",
        "sendto 198.51.100.1 port 53", "sendmsg 2001:db8::1 port 123",
    }
    parent = int(log.read_text().strip())
    if len(exits) != 2 or any(status != "exited with 0" for status in exits.values()):
        raise ValueError(f"control task exits were incomplete or unsuccessful: {exits}")
    if len(found) != len(expected) or {reason for _, reason in found} != expected:
        raise ValueError(f"egress controls did not yield the expected violations: {found}")
    if parent not in exits or {tid for tid, _ in found} != exits.keys() - {parent}:
        raise ValueError("expected all egress controls in one traced descendant")
    print("Controls passed: loopback worked; failed TCP, UDP, DNS and IPv6 attempts were detected.")


def health(port, route):
    """Fetch local health without using credentials or an HTTP proxy."""
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=1)
    try:
        conn.request("GET", route)
        response = conn.getresponse()
        if response.status == 200:
            body = json.loads(response.read(65536))
            if body.get("status") == "ok" and type(body.get("pid")) is int and body["pid"] > 1:
                return body["pid"]
    finally:
        conn.close()
    return None


def exercise(child, prefix, log, idle):
    """Wait for the foreground gateway, probe twice around idle, then stop it."""
    deadline = time.monotonic() + 90
    port, pid = None, None
    while child.poll() is None and time.monotonic() < deadline:
        if port is None:
            banner = re.search(rb"^vis-agent gateway listening on http://127\.0\.0\.1:(\d+)$",
                               log.read_bytes(), re.MULTILINE)
            if banner:
                port = int(banner[1])
        if port is not None:
            try:
                pid = health(port, "/readyz")
            except (OSError, http.client.HTTPException):
                pass
        if pid is not None:
            break
        time.sleep(0.1)
    if pid is None or not (prefix.parent / f"{prefix.name}.{pid}").is_file():
        raise ValueError("no ready, traced gateway")
    if health(port, "/healthz") != pid:
        raise ValueError("initial health check failed")
    try:
        child.wait(timeout=idle)
    except subprocess.TimeoutExpired:
        pass
    else:
        raise ValueError("gateway stopped during idle")
    if health(port, "/healthz") != pid:
        raise ValueError("health check after idle failed")
    os.kill(pid, signal.SIGTERM)
    return pid


def run_gateway(binary, idle, host_netns):
    """Start the normal binary with fresh state and a credential-free environment."""
    check_isolation(host_netns)
    strace = shutil.which("strace", path=os.defpath)
    if strace is None:
        raise ValueError("strace is required")
    with tempfile.TemporaryDirectory(prefix="vis-egress-", dir="/tmp") as work:
        root = Path(work).resolve()
        env = {"PATH": os.defpath, "LANG": "C", "LC_ALL": "C"}
        for key in ("HOME", "TMPDIR", "XDG_CONFIG_HOME", "XDG_CACHE_HOME", "XDG_DATA_HOME",
                    "XDG_STATE_HOME", "XDG_RUNTIME_DIR"):
            directory = root / key.lower()
            directory.mkdir(mode=0o700)
            env[key] = str(directory)
        controls(root, env, strace)
        cmd = [binary, "gateway", "start", "--host", "127.0.0.1", "--port", "0"]
        with trace(root, "gateway", cmd, env, strace) as run:
            pid = exercise(*run, idle)
        exits, found = audit(root / "gateway.trace", root)
        if exits.get(pid) != "exited with 0":
            raise ValueError("gateway did not exit cleanly after SIGTERM")
        if found:
            summary = "\n".join(f"  task {tid}: {reason}" for tid, reason in found[:30])
            raise ValueError(f"{len(found)} egress or uninspectable socket operation(s):\n{summary}")
        print(f"No egress attempts during gateway startup, health checks, {idle}s idle, and shutdown.")


class ParserTests(unittest.TestCase):
    def test_loopback_and_failed_dns(self):
        root = Path("/tmp/vis-egress-local")
        local = '{sa_family=AF_INET6, sin6_port=htons(1), sin6_flowinfo=htonl(0), inet_pton(AF_INET6, "::ffff:127.0.0.1", &sin6_addr), sin6_scope_id=0}'
        remote = '{sa_family=AF_INET, sin_port=htons(53), sin_addr=inet_addr("198.51.100.1")}'
        self.assertEqual(inspect_call("connect", f"3, {local}, 28", "0", root), [])
        stub = remote.replace("198.51.100.1", "127.0.0.53")
        self.assertEqual(inspect_call("connect", f"3, {stub}, 16", "0", root),
                         ["connect 127.0.0.53 port 53"])
        self.assertEqual(inspect_call("sendto", f'3, "DNS", 3, 0, {remote}, 16',
                                      "-1 ENETUNREACH (Network is unreachable)", root),
                         ["sendto 198.51.100.1 port 53"])
        msg = f'{{msg_name={remote}, msg_namelen=16, msg_iov=[{{iov_base="}},],...", iov_len=8}}]}}'
        self.assertEqual(inspect_call("sendmsg", f"3, {msg}, 0", "-1 ENETUNREACH", root),
                         ["sendmsg 198.51.100.1 port 53"])
        self.assertEqual(inspect_call("sendmmsg", f"3, [{{msg_hdr={msg}, msg_len=8}}], 1, 0", "1", root),
                         ["sendmmsg 198.51.100.1 port 53"])
        with self.assertRaisesRegex(ValueError, "incomplete sendmmsg"):
            inspect_call("sendmmsg", f"3, [{{msg_hdr={msg}, msg_len=8}}], 2, 0", "1", root)
        self.assertTrue(inspect_call("connect", "3, 0xff, 16", "-1 EFAULT", root))
        self.assertTrue(inspect_call("io_uring_setup", "8, 0xff", "-1 EPERM", root))

    def test_absent_local_name_cache(self):
        root = Path("/tmp/vis-egress-local")
        args = '3, {sa_family=AF_UNIX, sun_path="/var/run/nscd/socket"}, 110'
        absent = "-1 ENOENT (No such file or directory)"
        self.assertEqual(inspect_call("connect", args, absent, root), [])
        for result in ("0", "-1 EINPROGRESS", "-1 EACCES"):
            self.assertTrue(inspect_call("connect", args, result, root))
        self.assertTrue(inspect_call("connect", args.replace("nscd", "other"), absent, root))

    def test_descriptor_import(self):
        root = Path("/tmp/vis-egress-local")
        local = '{msg_name=NULL, msg_iov=[{iov_base="SCM_RIGHTS", iov_len=10}], msg_controllen=0}'
        passed_fd = local.replace("msg_controllen=0",
                                  "msg_control=[{cmsg_type=SCM_RIGHTS}], msg_controllen=24")
        self.assertFalse(inspect_call("recvmsg", f"3, {local}, 0", "10", root))
        self.assertTrue(inspect_call("recvmsg", f"3, {passed_fd}, 0", "10", root))

    def test_missing_and_unfinished_trace(self):
        with tempfile.TemporaryDirectory() as work:
            root = Path(work)
            prefix = root / "trace"
            with self.assertRaisesRegex(ValueError, "no task traces"):
                audit(prefix, root)
            task = root / "trace.1"
            task.write_text('connect(3, {sa_family=AF_UNSPEC}, 16 <unfinished ...>\n')
            with self.assertRaisesRegex(ValueError, "missing task exit"):
                audit(prefix, root)
            with task.open("a") as out:
                out.write('<... connect resumed>) = 0\n+++ exited with 0 +++\n')
            self.assertEqual(audit(prefix, root), ({1: "exited with 0"}, []))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--self-test", action="store_true")
    parser.add_argument("--host-netns", help="readlink /proc/self/ns/net before unshare")
    parser.add_argument("--idle", type=int, default=30, help="idle seconds")
    parser.add_argument("binary", nargs="?", type=Path)
    args = parser.parse_args()
    if args.self_test:
        unittest.main(argv=[sys.argv[0]])
    if args.binary is None or args.host_netns is None or args.idle < 1:
        parser.error("binary, --host-netns and a positive --idle are required")
    try:
        run_gateway(str(args.binary.resolve(strict=True)), args.idle, args.host_netns)
    except (OSError, ValueError, subprocess.SubprocessError) as error:
        sys.exit(f"gateway egress check failed: {error}")


if __name__ == "__main__":
    main()
