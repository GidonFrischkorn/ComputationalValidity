"""Recompute the cumulative time stamps of the main slides from their durations,
set each cap to round(duration * 2.1), and print slide, time, words, cap."""
import re, sys
path = sys.argv[1]; write = len(sys.argv) > 2 and sys.argv[2] == "--write"
s = open(path, encoding="utf-8").read()
fmt = lambda t: f"{t // 60}:{t % 60:02d}"
pat = re.compile(r"\*\*(\d+:\d\d)–(\d+:\d\d) \((\d+) s\)\.\*\*( Cap (\d+) words\.)?")
t = 0; rows = []
def rep(m):
    global t
    d = int(m.group(3)); a, b = t, t + d; t = b
    cap = f" Cap {round(d * 2.1)} words." if m.group(4) else ""
    return f"**{fmt(a)}–{fmt(b)} ({d} s).**{cap}"
out = pat.sub(rep, s)
# words per Say block, in order of the timed notes
for m in re.finditer(r"::: \{\.notes\}\n\*\*(\d+:\d\d–\d+:\d\d) \((\d+) s\)\.\*\*.*?\*\*Say\.\*\* (.*?)(?:\n\n|\n:::)", out, re.S):
    words = len(m.group(3).replace("▸", " ").split())
    d = int(m.group(2)); cap = round(d * 2.1)
    rows.append((m.group(1), d, words, cap))
for i, r in enumerate(rows, 1):
    flag = "  OVER" if r[2] > r[3] else ("  slack %d" % (r[3] - r[2]) if r[3] - r[2] > 25 else "")
    print(f"{i:2d}  {r[0]:>12}  {r[1]:4d} s  {r[2]:4d} words  cap {r[3]:4d}{flag}")
print("total", fmt(t), "words", sum(r[2] for r in rows), "timed notes", len(rows))
if write: open(path, "w", encoding="utf-8").write(out)
