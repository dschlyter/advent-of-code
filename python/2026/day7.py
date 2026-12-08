import util
from collections import deque, defaultdict
import math
import glob
import shutil
import os
import sys

from util import get

def main():
    if len(sys.argv) > 1 and not str(sys.argv[1]).isdigit():
        run(sys.argv[1])
    else:
        n = None
        if len(sys.argv) > 1 and sys.argv[1].isdigit():
            n = int(sys.argv[1])
        for i, path in enumerate(sorted(glob.glob("input/day7*.txt"), key=lambda f: ("_test" not in f, f))):
            if n is not None and i != n:
                continue
            print("Running file", path)
            run(path)

def run(path):
    file_lines = util.read_input(path)
    for lines in util.list_split(file_lines, "---"):
        p1(lines)
        p2(lines)
        print("===")

def p1(lines):
    params = parse(lines)
    ans = find(params, "SHOVEL", dict())
    print(ans[0], ans[1], sep=",")

def parse(lines):
    params = defaultdict(lambda: [])
    for l in lines:
        node, ref = l.split(" is ")
        s = ref.split(" ")
        if "at" in ref:
            r = ("at", pos(s[1]))
        elif "from" in ref:
            r = ("from", pos(s[0]), s[2])
        elif "between" in ref:
            r = ("between", s[1], s[3])
        params[node].append(r)
    return params

def pos(s):
    sp = s.split(",")
    return (int(sp[0]), int(sp[1]))

def find(params, node, mem):
    if node in mem:
        return mem[node]

    refs = params[node]

    for r in refs:
        if r[0] == "at":
            return r[1]

    for r in refs:
        if r[0] == "from":
            n2 = find(params, r[2], mem)
            if n2:
                ans = util.add(n2, r[1])
                mem[node] = ans
                return ans
        elif r[0] == "between":
            n2 = find(params, r[1], mem)
            n3 = find(params, r[2], mem)
            if n2 and n3:
                ans = (int((n2[0] + n3[0])/2), int((n2[1] + n3[1])/2))
                mem[node] = ans
                return ans

    # this node cannot be found, don't try next time
    mem[node] = None
    return None

def p2(lines):
    params = parse(lines)
    loc = dict()

    while True:
        loc_before = len(loc)
        for p, refs in params.items():
            for r in refs:
                if r[0] == "at":
                    loc[p] = r[1]
                elif r[0] == "from":
                    p1 = p
                    p2 = r[2]
                    d = r[1]
                    if p2 in loc:
                        loc[p1] = util.add(loc[p2], d)
                    elif p1 in loc:
                        loc[p2] = util.add(loc[p1], util.neg(d))
                elif r[0] == "between":
                    p1 = r[1]
                    p2 = p
                    p3 = r[2]
                    if p1 in loc and p3 in loc:
                        l1 = loc[p1]
                        l3 = loc[p3]
                        loc[p2] = (int((l1[0] + l3[0])/2), int((l1[1] + l3[1])/2))
                    elif p2 in loc and p3 in loc:
                        l2 = loc[p2]
                        l3 = loc[p3]
                        loc[p1] = util.add(l2, util.sub(l2, l3))
                    elif p1 in loc and p2 in loc:
                        l1 = loc[p1]
                        l2 = loc[p2]
                        loc[p3] = util.add(l2, util.sub(l2, l1))

        loc_after = len(loc)
        if loc_after > loc_before:
            print(loc_after, "/", len(params), "added:", loc_after - loc_before)
        else:
            print("No new locations found")
            break

    # 327/631 pos found

    print("Shovel loc (part 1)", loc.get("SHOVEL"))
    ans = loc.get("X")
    if ans:
        print(ans[0], ans[1], sep=",")
    else:
        print("X not found (ok for test input)")

if __name__ == "__main__":
    main()