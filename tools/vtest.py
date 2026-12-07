#!/usr/bin/env python3
"""Golden-output regression tests for Coin-128 FORTH, run in VICE (x128).

Each tests/*.t file is a sequence of cases.  A case is one input line,
written after "> ", followed by the screen rows expected after it runs:

    # Comments start with '#' in column 0.
    > 1 2 + .
    1 2 + . 0003  ok

Before typing each input line the runner sends CLR/HOME, so the expected
rows start at the top of the screen and show the echoed input followed by
whatever FORTH printed.  Interior blank rows count; trailing blank rows are
ignored.  FORTH state (stack, dictionary) carries over from case to case
within a file; each file gets a freshly booted machine.

An input written as just ">" types an empty line.  VICE keybuf escapes
such as \\x93 can be used in input lines.

usage:
    vtest.py [--prg FILE] [--record] [-v] [tests/foo.t ...]

    --record   rewrite each file's expected rows from what actually
               appeared (review the result with git diff)
"""
import argparse, difflib, glob, os, re, socket, sys, time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import vrun

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def show(path):
    rel = os.path.relpath(path, ROOT)
    return path if rel.startswith("..") else rel
PROMPT = re.compile(rb"\(C:\$[0-9a-f]{4}\) $")
NDX = 0xD0                      # C128 keyboard-buffer count


class Monitor:
    """One remote-monitor connection; each command returns when the prompt does."""

    def __init__(self, timeout=5):
        self.timeout = timeout
        self.s = socket.create_connection((vrun.HOST, vrun.PORT), timeout=timeout)

    def _read(self):
        """Read until a prompt arrives and nothing follows it for a moment.
        (Connecting may or may not produce a prompt of its own first.)"""
        buf = b""
        self.s.settimeout(self.timeout)
        while True:
            try:
                d = self.s.recv(65536)
            except socket.timeout:
                if PROMPT.search(buf):
                    break
                raise
            if not d:
                raise OSError("monitor closed the connection")
            buf += d
            if PROMPT.search(buf):
                self.s.settimeout(0.05)
        return buf.decode(errors="replace")

    def cmd(self, c):
        self.s.sendall((c + "\n").encode())
        return self._read()

    def resume(self):
        """Let the machine run again (there is no prompt after 'x')."""
        self.s.sendall(b"x\n")
        self.s.close()


def snapshot():
    """Stop the machine briefly; return (screen rows, keys still buffered)."""
    m = Monitor()
    try:
        raw = m.cmd("m 0400 07e7")
        ndx = m.cmd(f"m {NDX:04x} {NDX:04x}")
    finally:
        m.resume()
    mem = {}
    for line in raw.splitlines():
        hit = re.search(r">C:([0-9a-f]{4})\s+(.*)", line)
        if hit:
            addr = int(hit.group(1), 16)
            n = min(16, 0x07e8 - addr)
            for i, tok in enumerate(hit.group(2).split()[:n]):
                mem[addr + i] = int(tok, 16)
    data = [mem.get(a, 0x20) for a in range(0x0400, 0x07e8)]
    rows = ["".join(vrun.scr2asc(b) for b in data[r*40:(r+1)*40]).rstrip()
            for r in range(25)]
    keys = int(re.search(r">C:00d0\s+([0-9a-f]{2})", ndx).group(1), 16)
    return trim(rows), keys


def trim(rows):
    rows = list(rows)
    while rows and not rows[-1]:
        rows.pop()
    return rows


def settle(limit=15.0, every=0.25, need=3, until=lambda rows: True):
    """Wait until the keyboard buffer is empty and the screen stops changing
    (and, optionally, until the screen satisfies UNTIL)."""
    end = time.time() + limit
    last, same = None, 0
    while time.time() < end:
        time.sleep(every)
        rows, keys = snapshot()
        if keys == 0 and rows == last and until(rows):
            same += 1
            if same >= need:
                return rows
        else:
            same = 0
        last = rows
    return last                 # still changing: report what we have


def crashed(rows):
    """The C128 ML monitor's register header means FORTH hit a BRK."""
    return any(re.search(r"pc\s+sr\s+ac\s+xr\s+yr", r) for r in rows)


# --- test files -------------------------------------------------------------

def parse(path):
    """Return [(comments, input, expected_rows)], plus trailing comments."""
    cases, comments, cur = [], [], None
    for raw in open(path).read().splitlines():
        if raw.startswith("#"):
            if cur:
                cases.append(cur)
                cur = None
            comments.append(raw)
        elif raw == ">" or raw.startswith("> "):
            if cur:
                cases.append(cur)
            cur = (comments, raw[2:], [])
            comments = []
        elif cur:
            cur[2].append(raw.rstrip())
        elif raw.strip():
            sys.exit(f"{path}: expected rows before any '> ' input: {raw!r}")
        else:
            comments.append(raw)
    if cur:
        cases.append(cur)
    return [(c, i, trim(e)) for c, i, e in cases], comments


def write(path, cases, tail):
    out = []
    for comments, inp, rows in cases:
        out += comments
        out.append(f"> {inp}" if inp else ">")
        out += rows
        out.append("")
    out += tail
    while out and not out[-1]:
        out.pop()
    open(path, "w").write("\n".join(out) + "\n")


def run_file(path, prg, record, verbose):
    cases, tail = parse(path)
    name = show(path)
    p = vrun.start(prg)
    fails, results = 0, []
    try:
        # Boot: wait for autostart to have typed RUN and the program to idle.
        settle(limit=30, until=lambda rows: "run" in rows)
        dead = False
        for n, (comments, inp, want) in enumerate(cases, 1):
            if dead:
                results.append((comments, inp, want))
                print(f"  SKIP {name}:{n}  {inp!r}  (machine crashed)")
                fails += 1
                continue
            m = Monitor()
            m.cmd(f"keybuf \\x93{inp}\\x0d")  # CLR/HOME, the line, RETURN
            m.resume()
            got = settle()
            results.append((comments, inp, got))
            if got == want:
                if verbose:
                    print(f"  ok   {name}:{n}  {inp!r}")
                continue
            fails += 1
            print(f"  FAIL {name}:{n}  {inp!r}")
            if not record:
                for d in difflib.unified_diff(want, got, "expected", "actual",
                                              lineterm="", n=25):
                    print("       " + d)
            if crashed(got):
                print("       (crashed into the ML monitor; skipping the rest)")
                dead = True
    finally:
        vrun.stop(p)
    if record:
        write(path, results, tail)
    return len(cases), fails


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--prg", default=os.path.join(ROOT, "src", "coin-128"))
    ap.add_argument("--record", action="store_true",
                    help="rewrite expected rows from actual output")
    ap.add_argument("-v", "--verbose", action="store_true")
    ap.add_argument("files", nargs="*")
    args = ap.parse_args()
    files = args.files or sorted(glob.glob(os.path.join(ROOT, "tests", "*.t")))
    total = failed = 0
    for f in files:
        print(show(f))
        n, bad = run_file(f, args.prg, args.record, args.verbose)
        total += n
        failed += bad
    if args.record:
        print(f"\n{total} cases recorded ({failed} changed); review with git diff tests/")
    else:
        print(f"\n{total - failed}/{total} passed")
    sys.exit(1 if failed and not args.record else 0)


if __name__ == "__main__":
    main()
