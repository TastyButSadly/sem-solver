"""Generate the static project page with native MathML (pip install latex2mathml)."""
import re
from html import unescape
from pathlib import Path

from latex2mathml.converter import convert

root = Path(__file__).resolve().parents[1]
source = (root / "scripts/article.html.in").read_text(encoding="utf-8-sig")


def typeset(match):
    delimiter, tex = match.groups()
    inline = delimiter == "@@"
    math = convert(unescape(tex), display="inline" if inline else "block")
    if inline:
        return math
    style = "solution" if delimiter == "!!" else "equation"
    return f'<div class="{style}">{math}</div>'


page = re.sub(r"(@@|\$\$|!!)(.+?)\1", typeset, source)
(root / "docs/index.html").write_text(page, encoding="utf-8")
