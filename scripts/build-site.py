"""Generate the static project page with native MathML (pip install latex2mathml)."""
import re
from html import unescape
from pathlib import Path

from latex2mathml.converter import convert

root = Path(__file__).resolve().parents[1]
source = (root / "scripts/article.html.in").read_text(encoding="utf-8-sig")

OP_FIX = re.compile(r"<mi>(tanh|coth|sinh|cosh|sech|csch|tan|cot|sec|csc)</mi>")


def typeset(match):
    delimiter, tex = match.groups()
    inline = delimiter == "@@"
    math = convert(unescape(tex), display="inline" if inline else "block")
    math = OP_FIX.sub(r"<mo>\1</mo>", math)
    if inline:
        return math
    style = "solution" if delimiter == "!!" else "equation"
    return f'<div class="{style}">{math}</div>'


page = re.sub(r"(@@|\$\$|!!)(.+?)\1", typeset, source)
head, _, body = page.partition("<main>")
intro = (root / "scripts/intro.html.in").read_text(encoding="utf-8")
home = head.replace("https://github.com/TastyButSadly/sem-solver/tree/main/examples", "examples.html")
(root / "docs/index.html").write_text(home + intro, encoding="utf-8")
examples = head.split("<h1>")[0] + """<h1>SEM Solver: Worked Examples</h1>
<a href="./" class="start">Back to SEM Solver</a>
</header>
<main>
""" + body
(root / "docs/examples.html").write_text(examples, encoding="utf-8")
