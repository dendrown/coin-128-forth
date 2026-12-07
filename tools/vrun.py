#!/usr/bin/env python3
"""Drive Coin-128 FORTH in VICE (x128) via the remote monitor.

Types input lines into the running program and prints the 40-column
(VIC-II) screen as text.  Optionally runs raw monitor commands first.

usage:
    vrun.py [--prg FILE] [--mon "monitor cmd"]... ["forth line"]...

examples:
    vrun.py "41 emit 42 emit" "1 2 + ."
    vrun.py --prg '' --mon "bank rom" --mon "d 4f93 4fc0"
"""
import argparse, re, socket, subprocess, sys, time

def _free_port():
    """Private monitor port, so we never attach to the user's own VICE."""
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


HOST = "127.0.0.1"
PORT = _free_port()
X128 = ["x128", "-default", "-warp", "+sound", "-hidevdcwindow",
        "-windowxpos", "0", "-windowypos", "0",       # keep out of the way
        "-remotemonitor", "-remotemonitoraddress", f"ip4://{HOST}:{PORT}"]


def mon(cmds, wait=0.5, timeout=5):
    """Send monitor commands; return everything the monitor printed."""
    s = socket.create_connection((HOST, PORT), timeout=timeout)
    out = b""
    for c in cmds:
        s.sendall((c + "\n").encode())
        time.sleep(wait)
        s.settimeout(0.5)
        try:
            while True:
                d = s.recv(65536)
                if not d:
                    break
                out += d
        except socket.timeout:
            pass
    s.close()
    return out.decode(errors="replace")


def wait_for_monitor(limit=15):
    end = time.time() + limit
    while time.time() < end:
        try:
            socket.create_connection((HOST, PORT), timeout=1).close()
            return
        except OSError:
            time.sleep(0.25)
    sys.exit("vrun: VICE remote monitor never came up")


def scr2asc(b):
    """Screen code -> printable ASCII (uppercase/graphics charset shown lowercase)."""
    if b >= 0x80: b -= 0x80          # reverse video
    if b == 0: return "@"
    if 1 <= b <= 26: return chr(ord("a") + b - 1)
    if 32 <= b <= 63: return chr(b)
    if 65 <= b <= 90: return chr(ord("A") + b - 65)
    return {27: "[", 29: "]", 30: "^", 31: "<"}.get(b, "~")


def screen_bytes():
    start, end = 0x0400, 0x07e8
    raw = mon([f"m {start:04x} {end - 1:04x}"], wait=1.0)
    mem = {}
    for line in raw.splitlines():
        m = re.search(r">C:([0-9a-f]{4})\s+(.*)", line)
        if not m:
            continue
        addr = int(m.group(1), 16)
        # The monitor appends a text rendering of the row after the hex
        # bytes; it can look like hex too ("12 0c"), so take exactly as
        # many bytes as this row holds and ignore the rest.
        n = min(16, end - addr)
        for i, tok in enumerate(m.group(2).split()[:n]):
            mem[addr + i] = int(tok, 16)
    return [mem.get(a, 0x20) for a in range(start, end)]


def screen():
    data = screen_bytes()
    rows = ["".join(scr2asc(b) for b in data[r*40:(r+1)*40]).rstrip()
            for r in range(25)]
    while rows and not rows[-1]:
        rows.pop()
    return "\n".join(rows)


def start(prg):
    """Launch x128 (autostarting PRG unless empty) and wait for its monitor."""
    cmd = X128 + (["-autostart", prg] if prg else [])
    p = subprocess.Popen(cmd, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    wait_for_monitor()
    return p


def stop(p):
    try:
        mon(["quit"])
    except OSError:
        pass
    p.terminate()
    try:
        p.wait(timeout=5)
    except subprocess.TimeoutExpired:
        p.kill()


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--prg", default="src/coin-128",
                    help="program to autostart ('' for plain BASIC)")
    ap.add_argument("--mon", action="append", default=[],
                    help="monitor command to run after boot (repeatable)")
    ap.add_argument("--boot", type=float, default=5.0,
                    help="seconds to let the machine boot/autostart")
    ap.add_argument("lines", nargs="*", help="lines to type into FORTH")
    args = ap.parse_args()

    p = start(args.prg)
    try:
        time.sleep(args.boot)
        if args.mon:
            print(mon(args.mon, wait=1.0))
        for ln in args.lines:
            mon([f"keybuf {ln}\\x0d", "x"])
            time.sleep(2)
        if args.lines or not args.mon:
            print(screen())
    finally:
        stop(p)


if __name__ == "__main__":
    main()
