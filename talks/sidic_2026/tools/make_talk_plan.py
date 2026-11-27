"""Generate talk_plan.md's slide-by-slide section from the deck's notes.
Usage: python3 make_talk_plan.py <deck.qmd> <header.md> > talk_plan.md
The Say blocks are copied verbatim from the notes, so the two cannot drift."""
import re, sys
qmd = open(sys.argv[1], encoding="utf-8").read()
header = open(sys.argv[2], encoding="utf-8").read()
body = re.sub(r"\A---\n.*?\n---\n", "", qmd, count=1, flags=re.S)
body = re.sub(r"```\{r\}.*?```", "", body, flags=re.S)   # code chunks: no headings inside
slides = re.split(r"\n(?=#{1,2} )", body)
out = [header, "\n## Slide by slide\n"]
n = 1; total = 0; rows = [(1, "Title", "0:00–0:15 (15 s)", 0)]   # the title slide has no heading in the qmd
for sl in slides:
    m = re.match(r"(#{1,2}) (.+?)(?: \{.*\})?\n", sl)
    if not m: continue
    title = m.group(2).strip()
    if sl.startswith("# Backup"): continue
    is_backup = ".backup" in sl.split("\n", 1)[0]
    notes = re.search(r"::: \{\.notes\}\n(.*?)\n:::", sl, re.S)
    say = ""; timing = ""
    if notes:
        t = notes.group(1)
        tm = re.search(r"\*\*([0-9:–\-]+ \(\d+ s\))\.\*\*", t)
        timing = tm.group(1) if tm else ""
        sm = re.search(r"\*\*Say\.\*\* (.*?)(?:\n\n|\Z)", t, re.S)
        say = sm.group(1).strip() if sm else ""
    words = len([w for w in re.sub(r"▸", " ", say).split() if w.strip()])
    if not is_backup:
        n += 1; total += words
        rows.append((n, title, timing, words))
        out.append(f"\n### {n}. {title} ({timing})\n\n**Say ({words} words).** {say or '—'}\n")
    else:
        out.append(f"\n### Backup: {title}\n\n**Say ({words} words).** {say or '—'}\n")
out.insert(2, "\n| # | Slide | Time | words |\n|---|---|---|---|\n" +
           "\n".join(f"| {a} | {b} | {c} | {d} |" for a, b, c, d in rows) +
           f"\n| | **Total** | | **{total}** |\n")
sys.stdout.write("".join(out))
