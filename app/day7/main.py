#!/usr/bin/env python3
from z3 import *
import re
import sys

def parse(line: str):
    line = line.strip()
    if not line:
        return None

    # NAME is at X,Y
    m = re.match(r'^([A-Z]+) is at (-?\d+),(-?\d+)$', line)
    if m:
        return ('at', m.group(1), int(m.group(2)), int(m.group(3)))

    # NAME is DX,DY from OTHER
    m = re.match(r'^([A-Z]+) is ([+-]?\d+),([+-]?\d+) from ([A-Z]+)$', line)
    if m:
        return ('from', m.group(1), int(m.group(2)), int(m.group(3)), m.group(4))

    # NAME is between A and B
    m = re.match(r'^([A-Z]+) is between ([A-Z]+) and ([A-Z]+)$', line)
    if m:
        return ('between', m.group(1), m.group(2), m.group(3))

    raise ValueError(f"Cannot parse: {line}")

def main(path: str):
    with open(path) as f:
        stmts = [parse(line) for line in f if line.strip()]

    s = Solver()
    vars = {}          # name -> (x, y) Real variables

    def get(name: str):
        if name not in vars:
            vars[name] = (Real(f"{name}_x"), Real(f"{name}_y"))
        return vars[name]

    for st in stmts:
        if st[0] == 'at':
            _, n, x, y = st
            nx, ny = get(n)
            s.add(nx == x, ny == y)

        elif st[0] == 'from':
            _, n, dx, dy, other = st
            nx, ny = get(n)
            ox, oy = get(other)
            s.add(nx == ox + dx, ny == oy + dy)

        elif st[0] == 'between':
            _, n, a, b = st
            nx, ny = get(n)
            ax, ay = get(a)
            bx, by = get(b)
            s.add(nx == (ax + bx) / 2, ny == (ay + by) / 2)

    if s.check() != sat:
        print("UNSAT – something is wrong with the constraints")
        return

    m = s.model()

    def show(name: str):
        if name not in vars:
            print(f"{name}: not present")
            return
        x, y = vars[name]
        # force integer display
        xv = m[x].as_long() if m[x].is_int() else m[x].as_decimal(10)
        yv = m[y].as_long() if m[y].is_int() else m[y].as_decimal(10)
        print(f"{name} is at {xv},{yv}")

    show("SHOVEL")
    show("X")

if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else "input7")
