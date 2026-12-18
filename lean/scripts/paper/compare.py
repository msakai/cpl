"""Compare two typesettings of the thesis page by page and word by word.

python3 -I compare.py ORIGINAL.pdf GENERATED.pdf

ORIGINAL is thesis.dvi converted by dvipdfmx; GENERATED is cpl.pdf. Reports
the pages whose words differ (other page breaks), and the words that occur a
different number of times in the two, ignoring running heads, page numbers,
ligatures and the glyphs that only one of them maps to Unicode.
The report is informational: the exit status is 0 unless the page counts
differ.
"""

import re
import subprocess
import sys
import unicodedata
from collections import Counter

# The dvipdfmx output has no Unicode mapping for cmsy10, cmmi12 and cmex10,
# so pdftotext reports their glyphs by character code there (right), while
# other sizes of the same glyphs are mapped. Map both PDFs to those codes.
GLYPHS = {"⟨": "h", "⟩": "i", "⊤": ">", "⊑": "v", "⊔": "t", "⃗": "~", "⋆": "?",
          "⋄": "",  # dropped on purpose: no code of its own in the original
          "▷": ".", "⊢": "`", "̸": "6", "ε": "²"}


def norm(word):
    w = unicodedata.normalize("NFKC", word)
    return "".join(GLYPHS.get(c, c) for c in w)


def pages(pdf):
    info = subprocess.run(["pdfinfo", pdf], capture_output=True, text=True, check=True).stdout
    n = int(re.search(r"Pages:\s+(\d+)", info).group(1))
    result = []
    for p in range(1, n + 1):
        text = subprocess.run(["pdftotext", "-f", str(p), "-l", str(p), pdf, "-"],
                              capture_output=True, text=True, check=True).stdout
        lines = [l for l in text.split("\n") if l.strip()]
        if lines and re.match(r"(CHAPTER \d+\. |BIBLIOGRAPHY|CONTENTS)", lines[0]):
            lines = lines[1:]
        words = [norm(w) for w in " ".join(lines).split()
                 if not re.fullmatch(r"[0-9ivx]+", w)]
        result.append([w for w in words if w])
    return result


def main():
    orig, gen = pages(sys.argv[1]), pages(sys.argv[2])
    print(f"pages: {len(orig)} original, {len(gen)} generated")
    differ = []
    for p, ws in enumerate(orig):
        a, b = Counter(ws), Counter(gen[p] if p < len(gen) else [])
        d = sum((a - b).values()) + sum((b - a).values())
        if d > max(10, len(ws) // 20):
            differ.append(f"{p + 1} ({d})")
    print("pages that differ in more than max(10 words, 5% of their words)"
          f" (number of words): {', '.join(differ)}")
    o = Counter(w for ws in orig for w in ws)
    g = Counter(w for ws in gen for w in ws)
    print(f"words: {sum(o.values())} original, {sum(g.values())} generated")
    print("only in original:", " ".join(f"{w}×{c}" if c > 1 else w for w, c in sorted((o - g).items())))
    print("only in generated:", " ".join(f"{w}×{c}" if c > 1 else w for w, c in sorted((g - o).items())))
    if len(orig) != len(gen):
        sys.exit("page counts differ")


if __name__ == "__main__":
    main()
