#!/usr/bin/env python3
"""Generate tests/regex.cbl and tests/regex.out.

Expected results for FIND, MATCH, COUNT and REPLACE come from Python's `re`
module, so STD-REGEX is checked against an independent engine. Pattern
errors and the step limit have hand-written expectations.

    python3 tests/gen_regex.py
"""
import re
from pathlib import Path

HERE = Path(__file__).resolve().parent

FIND = [
    (r"([A-Z]{3})-(\d+)", "order ABC-1042 shipped", ""),
    (r"a+b", "xaaab", ""),
    (r"colou?r", "my color", ""),
    (r"colou?r", "colour me", ""),
    (r"^abc", "xabc", ""),
    (r"abc$", "xxabc", ""),
    (r"a.c", "xxa-cxx", ""),
    (r"[^0-9]+", "123abc456", ""),
    (r"\w+@\w+\.com", "mail me at bob@example.com now", ""),
    (r"(cat|dog)s?", "hotdogs", ""),
    (r"(a|ab)(c|bcd)(d*)", "abcd", ""),
    (r"a{2,3}", "aaaa", ""),
    (r"a{2,3}?", "aaaa", ""),
    (r"a{2,}", "baaaaab", ""),
    (r"(ab){2}", "xababab", ""),
    (r"x*", "abc", ""),
    (r"<.+?>", "<a><b>", ""),
    (r"<.+>", "<a><b>", ""),
    (r"(?:ab)+", "zabababx", ""),
    (r"\$\d+\.\d\d", "total $42.50 due", ""),
    (r"HELLO", "say hello", "i"),
    (r"[a-z]+", "123 ABC def", "i"),
    (r"(a)|(b)", "b", ""),
    (r"x{y}", "ax{y}b", ""),
    (r"\d{3}-\d{4}", "call 555-1234 now", ""),
    (r"[\d.]+", "v1.2.3!", ""),
    (r"\s\S+\s", "one two three", ""),
    (r"[]a]+", "x]a]y", ""),
    (r"[a\-z]+", "b-az", ""),
    (r"(\w+)\s(\w+)$", "first second third", ""),
    (r"(x)?y", "y", ""),
    (r"((a)(b(c)))", "zabc", ""),
    (r"a|b|", "c", ""),
    (r"\(\d\)", "f(7)", ""),
    (r"[^\s]+", "  word  ", ""),
]

MATCH = [
    (r"\d+", "12345"),
    (r"\d+", "123a"),
    (r"(a|b)*c", "ababc"),
    (r"a*", ""),
    (r"[A-Z][a-z]*( [A-Z][a-z]*)*", "Grace Murray Hopper"),
    (r"\d{4}-\d{2}-\d{2}", "2026-12-19"),
    (r"\d{4}-\d{2}-\d{2}", "2026-12-1"),
    (r"(a+)(b?)", "aaab"),
]

COUNT = [
    (r"\d+", "a1b22c333"),
    (r"", "abc"),
    (r"a*", "baaa"),
    (r"the", "the cat and the hat and the bat"),
]

REPLACE = [
    (r"(\w+)@(\w+)", "x bob@site y", "$2 at $1"),
    (r"\s+", "a  b   c", " "),
    (r"a*", "baaa", "-"),
    (r"o", "foo", "$$"),
    (r"(\d+)", "item 7 of 12", "<$1>"),
    (r"^", "line", "> "),
    (r"z", "abc", "-"),
]

# (pattern, status, error position)
ERRORS = [
    (r"a(b", "PE", 4),
    (r"a)b", "PE", 2),
    (r"*a", "PE", 1),
    (r"[a-", "PE", 4),
    (r"[z-a]", "PE", 5),
    (r"\b", "PE", 2),
    (r"a{2,1}", "PE", 2),
    (r"a**", "PE", 3),
    (r"(?:x)(y)", "00", 0),
]

STEP_LIMIT = (r"(a+)+b", "a" * 30)


def cobol_lit(s):
    return '"' + s.replace('"', '""') + '"'


def ed(n):
    return f"{n:5d}"


def show_text(s):
    return "[" + s + "]"


def groups(m, n=3):
    out = []
    for g in range(1, n + 1):
        if m is None or g > (m.re.groups) or m.start(g) < 0:
            out.append(f"{g}=-")
        else:
            out.append(f"{g}={show_text(m.group(g))}")
    return " ".join(out)


def py_repl(w):
    # $n -> group n, $$ -> $
    out, i = [], 0
    while i < len(w):
        if w[i] == "$" and i + 1 < len(w) and w[i + 1].isdigit():
            out.append(("g", int(w[i + 1])))
            i += 2
        elif w[i] == "$" and i + 1 < len(w) and w[i + 1] == "$":
            out.append(("s", "$"))
            i += 2
        else:
            out.append(("s", w[i]))
            i += 1

    def fn(m):
        r = ""
        for k, v in out:
            if k == "s":
                r += v
            elif v <= (m.re.groups) and m.group(v) is not None:
                r += m.group(v)
        return r
    return fn


def main():
    prog, expect = [], []

    def setup(op, pat, text, flags="", with_=None):
        prog.append(f'           MOVE "{op}" TO STD-REGEX-OP')
        prog.append("           MOVE SPACES TO STD-REGEX-PATTERN STD-REGEX-TEXT")
        prog.append("           MOVE SPACES TO STD-REGEX-WITH STD-REGEX-FLAGS")
        prog.append(f'           MOVE "{flags}" TO STD-REGEX-FLAGS' if flags else "           CONTINUE")
        if pat:
            prog.append(f"           MOVE {cobol_lit(pat)}")
            prog.append("             TO STD-REGEX-PATTERN")
        prog.append(f"           MOVE {len(pat)} TO STD-REGEX-PATTERN-LEN")
        if text:
            prog.append(f"           MOVE {cobol_lit(text)}")
            prog.append("             TO STD-REGEX-TEXT")
        prog.append(f"           MOVE {len(text)} TO STD-REGEX-TEXT-LEN")
        if with_ is not None:
            if with_:
                prog.append(f"           MOVE {cobol_lit(with_)} TO STD-REGEX-WITH")
            prog.append(f"           MOVE {len(with_)} TO STD-REGEX-WITH-LEN")
        prog.append('           CALL "STD-REGEX" USING STD-REGEX')

    n = 0
    for pat, text, flags in FIND:
        n += 1
        prog.append(f"           MOVE {n} TO CASE-NO")
        setup("FIND", pat, text, flags)
        prog.append("           PERFORM SHOW-FIND")
        m = re.search(pat, text, re.I if "i" in flags else 0)
        if m:
            expect.append(f"F{n:03d} 00 Y {ed(m.start() + 1)} {ed(m.end() - m.start())} "
                          f"{show_text(m.group(0))} {groups(m)}")
        else:
            expect.append(f"F{n:03d} 00 N {ed(0)} {ed(0)} [] {groups(None)}")
    for pat, text in MATCH:
        n += 1
        prog.append(f"           MOVE {n} TO CASE-NO")
        setup("MATCH", pat, text)
        prog.append("           PERFORM SHOW-FIND")
        m = re.fullmatch(pat, text)
        if m:
            expect.append(f"F{n:03d} 00 Y {ed(1)} {ed(len(text))} {show_text(text)} {groups(m)}")
        else:
            expect.append(f"F{n:03d} 00 N {ed(0)} {ed(0)} [] {groups(None)}")
    for pat, text in COUNT:
        n += 1
        prog.append(f"           MOVE {n} TO CASE-NO")
        setup("COUNT", pat, text)
        prog.append("           PERFORM SHOW-COUNT")
        expect.append(f"C{n:03d} 00 {ed(len(re.findall(pat, text)))}")
    for pat, text, w in REPLACE:
        n += 1
        prog.append(f"           MOVE {n} TO CASE-NO")
        setup("REPLACE", pat, text, with_=w)
        prog.append("           PERFORM SHOW-REPLACE")
        res, cnt = re.subn(pat, py_repl(w), text)
        expect.append(f"R{n:03d} 00 {ed(cnt)} {show_text(res)}")
    for pat, st, pos in ERRORS:
        n += 1
        prog.append(f"           MOVE {n} TO CASE-NO")
        setup("COMPILE", pat, "")
        prog.append("           PERFORM SHOW-ERROR")
        expect.append(f"E{n:03d} {st} {ed(pos)}")
    n += 1
    prog.append(f"           MOVE {n} TO CASE-NO")
    setup("FIND", *STEP_LIMIT)
    prog.append("           PERFORM SHOW-ERROR")
    expect.append(f"E{n:03d} TL {ed(0)}")

    src = (HERE / "regex.tmpl").read_text().replace("      *> CASES\n", "\n".join(prog) + "\n")
    for i, line in enumerate(src.splitlines(), 1):
        assert len(line) <= 72, f"regex.cbl:{i} is {len(line)} columns: {line}"
    (HERE / "regex.cbl").write_text(src)
    (HERE / "regex.out").write_text("\n".join(expect) + "\n")
    print(f"{n} cases")


if __name__ == "__main__":
    main()
