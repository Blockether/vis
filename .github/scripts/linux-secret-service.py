"""Exercise only a disposable login collection, never the user's bus or keyring."""

import os
import shutil
import socket
import subprocess
import sys
import tempfile
import time
from pathlib import Path

NAME = "org.freedesktop.secrets"
ROOT = "/org/freedesktop/secrets"
LOGIN = ROOT + "/collection/login"
API = "org.freedesktop.Secret."
TEST = "identity_files::protection::linux::tests::isolated_login"


def require(condition):
    if not condition:
        raise RuntimeError("unexpected keyring fixture state")


def serve(phase):
    import dbus

    home = Path.home()
    require(home.name.startswith("vis-store09-") and home.stat().st_mode & 0o077 == 0)
    require(os.environ["XDG_RUNTIME_DIR"] == str(home / "run"))
    bus = dbus.SessionBus()
    require(not bus.name_has_owner(NAME))
    if phase == "absent":
        print("ready", flush=True)
        for line in sys.stdin.buffer:
            require(line.startswith(b"00") and not bus.name_has_owner(NAME))
            print("02", flush=True)
        return
    daemon = shutil.which("gnome-keyring-daemon")
    with subprocess.Popen(
        [daemon, "--foreground", "--unlock", "--components=secrets"],
        stdin=subprocess.PIPE, stdout=subprocess.DEVNULL,
    ) as child:
        try:
            child.stdin.write(b"public-fixture-password")
            child.stdin.close()
            for _ in range(100):
                if bus.name_has_owner(NAME):
                    break
                time.sleep(0.05)
            with (home / ".local/share/keyrings/login.keyring").open("rb") as keyring:
                require(keyring.read(20) == b"GnomeKeyring\n\r\0\n\0\0\0\0")
            owner = bus.get_name_owner(NAME)
            broker = bus.get_object("org.freedesktop.DBus", "/org/freedesktop/DBus")
            require(broker.GetConnectionUnixProcessID(owner) == child.pid)
            require(bus.get_unix_user(owner) == os.getuid())

            def interface(path, kind):
                return dbus.Interface(bus.get_object(owner, path), API + kind)

            service = interface(ROOT, "Service")
            collection = interface(LOGIN, "Collection")
            if phase == "locked":
                _, prompt = service.Lock([dbus.ObjectPath(LOGIN)])
                require(prompt == "/")
            # The plain session carries only authenticated ciphertext.
            _, session = service.OpenSession("plain", dbus.String("", variant_level=1))
            print("ready", flush=True)
            for line in sys.stdin.buffer:
                request = bytes.fromhex(line.decode())
                require(request[0] in (0, 1) and len(request) == 33 + 60 * request[0])
                require(bus.get_name_owner(NAME) == owner)
                locked = collection.Get(API + "Collection", "Locked",
                                        dbus_interface="org.freedesktop.DBus.Properties")
                require(bool(locked) == (phase == "locked"))
                if locked:
                    require(not request[0])
                    print("02", flush=True)
                    continue
                attrs = {"vis-test": request[1:33].hex()}
                items = collection.SearchItems(attrs)
                if request[0]:
                    require(phase == "create" and not items)
                    props = {API + "Item.Label": "Vis fixture",
                             API + "Item.Attributes": dbus.Dictionary(attrs, signature="ss")}
                    secret = (session, dbus.ByteArray(b""), dbus.ByteArray(request[33:]),
                              "application/octet-stream")
                    item, prompt = collection.CreateItem(props, secret, False)
                    items = collection.SearchItems(attrs)
                    require(prompt == "/" and items == [item])
                if not items:
                    print("00", flush=True)
                    continue
                require(len(items) == 1 and items[0].startswith(LOGIN + "/"))
                result = interface(items[0], "Item").GetSecret(session, byte_arrays=True)
                require(result[0] == session and not result[1] and len(result[2]) == 60)
                print("01" + bytes(result[2]).hex(), flush=True)
        finally:
            child.terminate()


def exercise(binary, command, root):
    (root / "slot").mkdir(mode=0o700)
    with socket.socket(socket.AF_UNIX) as listener:
        listener.bind(str(root / "bus"))
        listener.listen()
        listener.settimeout(0.1)
        for phase in ("create", "locked", "reopen", "absent", "reopen"):
            with subprocess.Popen(command + [phase], stdin=subprocess.PIPE,
                                  stdout=subprocess.PIPE) as adapter:
                require(adapter.stdout.readline() == b"ready\n")
                with subprocess.Popen([binary, "--exact", TEST, "--ignored"], cwd=root,
                                      env={"VIS_TEST_LOGIN": phase}, stdout=subprocess.PIPE) as test:
                    count = 0
                    while test.poll() is None:
                        try:
                            channel, _ = listener.accept()
                        except TimeoutError:
                            continue
                        with channel:
                            request = channel.recv(33, socket.MSG_WAITALL)
                            if request[0]:
                                request += channel.recv(60, socket.MSG_WAITALL)
                            adapter.stdin.write(request.hex().encode() + b"\n")
                            adapter.stdin.flush()
                            response = bytes.fromhex(adapter.stdout.readline().decode())
                            require(response)
                            channel.sendall(response)
                            count += 1
                    output = test.stdout.read()
                    if test.returncode:
                        sys.stderr.buffer.write(output)
                    require(count and test.returncode == 0 and b"1 passed" in output)
                adapter.stdin.close()
                require(adapter.wait(timeout=10) == 0)
            print(phase, "ok")


if __name__ == "__main__":
    if sys.argv[1] == "--fixture":
        serve(sys.argv[2])
    else:
        with tempfile.TemporaryDirectory(prefix="vis-store09-") as temp:
            root = Path(temp).resolve()
            (root / "run").mkdir(mode=0o700)
            command = ["env", "-i", "PATH=/usr/bin:/bin", f"HOME={root}",
                       f"XDG_RUNTIME_DIR={root}/run", "dbus-run-session", "--",
                       "/usr/bin/python3", "-I", str(Path(__file__).resolve()), "--fixture"]
            exercise(Path(sys.argv[1]).resolve(), command, root)
