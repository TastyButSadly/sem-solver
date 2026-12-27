"""Render the grouped results. Request include_logs for per-run steps."""

from __future__ import annotations

import re
import textwrap

from .compact import compact_groups, preferred_solution_group_key
from .errors import InvalidRequestError


def _text(value: str) -> str:
    special = {"\\": r"\textbackslash{}", "^": r"\textasciicircum{}", "~": r"\textasciitilde{}"}
    return "".join(special.get(char, "\\" + char if char in "#$%&_{}" else char) for char in value)


def _math(record: dict, key: str) -> str:
    tex = record.get(key + "_latex")
    if not tex:
        return r"\noindent\texttt{" + _text(record[key]) + r"}\par"
    tex = tex.replace(r"SEMUser$\grave{ }$", "").replace(r"SimplestEquation$\grave{ }$Private$\grave{ }$", "")
    tex = re.sub(r"\bsem([AC])_?", r"\1_", tex)
    tex = re.sub(r"\\text\{([A-Za-z]+_\d+)\}", r"\1", tex)
    tex = re.sub(r"\b([A-Za-z]+)\$(\d+)", r"\1_{\2}", tex)
    tex = re.sub(r"\\text\{c(\d+)\}", r"C_{\1}", tex)
    return r"\eqn{" + tex + "}"


def render_union(data: dict, options: dict) -> None:
    run = next((run for run in data["runs"] if run.get("wave_substitution")), {})
    lines = [r"\section*{Equation}"]
    if run or options.get("is_pde"):
        lines.append(_math({
            "original": options.get("equation", run.get("request", {}).get("equation", "")),
            "original_latex": run.get("original_pde_latex"),
        }, "original"))
        lines.append(r"\subsection*{Traveling-wave reduction}")
        if run.get("wave_profile_latex"):
            lines.append(_math(run, "wave_profile"))
        if run.get("wave_substitution"):
            lines.append(_math(run, "wave_substitution"))
        count = run.get("integration_count", 0)
        if count:
            lines.append("The reduced equation follows after " +
                         ("one integration." if count == 1 else f"{count} integrations."))
        lines.append(r"\subsection*{Reduced ODE}")
    lines.append(_math(data, "reduced_ode"))
    lines.append(r"\section*{Solutions}")
    if not data["families"]:
        lines.append("The search found no solution families.")
    if data["failures"] or data["unresolved_count"]:
        lines.append("Some search attempts could not be completed.")
    solution_target = options.get("solution_target")
    if not solution_target:
        request = next((entry["request"] for entry in data["runs"] if entry.get("request")), {})
        target_spec = request.get("ode_target" if run else "target", "")
        if re.fullmatch(r"[A-Za-z]+\[[A-Za-z]+\]", target_spec):
            solution_target = target_spec.replace("[", "(").replace("]", ")")
    lookup = {f["index"]: f for f in data["families"]}
    group_key = preferred_solution_group_key(data)
    groups = data[group_key] if group_key else compact_groups(data["families"])
    for group in groups:
        members = [lookup[i] for i in group["indices"]]
        compact = group.get("compact", {})
        row = dict(members[0], formula_latex=compact.get("formula_latex", group["formula_latex"]))
        title = ("Families " if len(members) > 1 else "Family ") + ", ".join(map(str, group["indices"]))
        if solution_target and row["formula_latex"]:
            row["formula_latex"] = solution_target + " = " + row["formula_latex"]
        formula = _math(row, "formula")
        if formula.startswith(r"\eqn{"):
            formula = r"\eqn{\SEMsolution{" + formula[len(r"\eqn{"):-1] + "}}"
        lines += [r"\subsection*{" + title + "}", formula]
        for definition in compact.get("definitions_latex", []):
            lines.append(_math({"definition_latex": definition}, "definition"))
        if sign := group.get("sign_parameter"):
            lines.append(r"\noindent $" + sign + r"\in\{-1,1\}$\par")
        elif group.get("correlated_signs"):
            lines.append(r"\noindent Use the upper signs together or the lower signs together.\par")
        elif "upper_sign" not in group and group.get("paired", len(members) > 1 and "formula" not in group):
            lines.append(r"\noindent Both sign choices are allowed. Use signs consistently.\par")
        if "common" in group:
            for n, sections in enumerate([group["common"], *group["cases"]]):
                if n:
                    lines.append(r"\noindent " + ("Or " if n > 1 else "") + f"Case {n}" + r"\par")
                for label, terms in zip(("Parameters", "Restrictions"), sections, strict=True):
                    if terms:
                        lines.append(r"\noindent " + label + r"\par")
                        for i in range(0, len(terms), 2):
                            lines.append(_math({"terms_latex": r",\quad ".join(terms[i:i+2])}, "terms"))
            sources = group.get("sources")
            if sources is None:
                sources = [ref for member in members for case in member["alternatives"] for ref in case["sources"]]
            origins = (f"{run}.{index}" for run, index in sources)
            lines.append(r"\noindent Sources " + ", ".join(origins) + r"\par")
            continue
        for number, case in enumerate(row["alternatives"], 1):
            origins = ", ".join(f"{run}.{idx}" for member in members for run, idx in member["alternatives"][number - 1]["sources"])
            lines.append(r"\noindent " + ("Or " if number > 1 else "") + f"(sources {origins})" + r"\par")
            run, idx = case["sources"][0]
            source = next(f for f in data["runs"][run - 1]["families"] if f["index"] == idx)
            for field in ("conditions", "domain_condition", "reality_condition"):
                if source.get(field, "True") not in ("True", ""):
                    lines.append(_math(source, field))
    if options.get("include_logs"):
        steps = [(i, run["steps"]) for i, run in enumerate(data["runs"], 1) if run.get("steps")]
        if steps:
            lines.append(r"\section*{Calculation steps}")
            for i, trace in steps:
                lines.append(r"\subsection*{Attempt " + str(i) + "}")
                for trace_line in trace.splitlines():
                    for part in textwrap.wrap(trace_line, width=88):
                        lines.append(r"\noindent{\small\texttt{" + _text(part) + r"}}\par")
    body = "\n".join(lines)
    preamble = r"""\documentclass[11pt,a4paper]{article}
\usepackage[margin=16mm]{geometry}
\usepackage{amsmath,amssymb,graphicx,xcolor,needspace}
\setlength{\parindent}{0pt}
\raggedbottom
\newsavebox{\eqbox}
\newcommand{\eqn}[1]{%
  \begin{center}\sbox{\eqbox}{$\displaystyle #1$}%
  \ifdim\wd\eqbox>\linewidth\resizebox{\linewidth}{!}{\usebox{\eqbox}}%
  \else\usebox{\eqbox}\fi\end{center}}
\newcommand{\SEMsolution}[1]{\colorbox[rgb]{1,0.963,0.79}{$\displaystyle #1$}}
\let\oldsubsection\subsection
\renewcommand{\subsection}{\Needspace{5\baselineskip}\oldsubsection}
\begin{document}
"""
    end = "\n\\end{document}\n"
    mode = options.get("latex_mode", "both")
    body = (
        r"\providecommand{\eqn}[1]{\[\displaystyle #1\]}" "\n"
        r"\providecommand{\SEMsolution}[1]{#1}" "\n" + body
    )
    if mode in ("content", "both", "wrapper"):
        data["latex_content"] = body
    if mode in ("standalone", "both", "wrapper"):
        data["latex_document"] = preamble + body + end
    if mode == "wrapper":
        path = options.get("content_path", "solutions-content.tex")
        if not isinstance(path, str) or not re.fullmatch(r"[\w ./-]+", path):
            raise InvalidRequestError("Invalid content_path for LaTeX wrapper")
        data["latex_wrapper"] = preamble + r"\input{" + path + "}" + end
