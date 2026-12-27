"""Render numerical samples from the Wolfram bridge for the local web UI."""
from __future__ import annotations

import base64
from io import BytesIO
from threading import Lock

_renderer_lock = Lock()


def plot_image(sample: dict) -> str | None:
    try:
        from matplotlib.backends.backend_agg import FigureCanvasAgg
        from matplotlib.figure import Figure
    except ImportError:
        return None

    points = [p for p in sample["points"] if p is not None]
    if len(points) < 2:
        return None
    imaginary = any(abs(p[2]) > 1e-8 for p in points)

    with _renderer_lock:
        fig = Figure(figsize=(7.1, 2.85), dpi=144, layout="constrained")
        canvas = FigureCanvasAgg(fig)
        ax = fig.subplots()
        xs = [p[0] if p is not None else float("nan") for p in sample["points"]]
        for column, color, label in ((1, "#49409b", "Re"), (2, "#ae531f", "Im")):
            if column == 2 and not imaginary:
                break
            ys = [p[column] if p is not None else float("nan") for p in sample["points"]]
            ax.plot(xs, ys, color=color, linewidth=1.65, label=label)

        ordinates = sorted(v for p in points for v in (p[1:] if imaginary else p[1:2]))
        lo = ordinates[int((len(ordinates) - 1) * 0.02)]
        hi = ordinates[int((len(ordinates) - 1) * 0.98)]
        padding = (hi - lo) * 0.12 if lo != hi else 0.1 * max(1, abs(lo))
        ax.set_ylim(lo - padding, hi + padding)
        ax.set_xlabel(sample["variable"], parse_math=False)
        ax.spines[["top", "right"]].set_visible(False)
        ax.grid(True, color="#e4e3ed", linewidth=0.8)
        ax.set_axisbelow(True)
        if imaginary:
            ax.legend(frameon=False, loc="upper right")
        with BytesIO() as output:
            canvas.print_png(output)
            return "data:image/png;base64," + base64.b64encode(output.getvalue()).decode("ascii")
