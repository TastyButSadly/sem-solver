"""Render the README banner with NumPy and Matplotlib."""
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
from matplotlib.colors import LinearSegmentedColormap

paper = "#17191e"
ink = "#f6f5ef"
palette = ("#829fbe", "#c5deeb", "#ffae70")
fig = plt.figure(figsize=(12, 3), dpi=200, facecolor=paper)
ax = fig.add_axes([0, 0, 1, 1], xlim=(0, 1200), ylim=(0, 300))
ax.axis("off")

# Focusing mKdV breather: u = 2 d/dx arctan(f), u_t + 6 u^2 u_x + u_xxx = 0.
x = np.linspace(-9, 9, 2000)
X = 909 + 34*x
a, b = 1.65, 0.53
colors = LinearSegmentedColormap.from_list("ice", palette[:2])
for i, t in enumerate(np.linspace(-0.37, 0.37, 33)):
    phase = a*(x + (a*a-3*b*b)*t)
    envelope = b*(x + (3*a*a-b*b)*t)
    h = b/np.cosh(envelope)
    f = h*np.sin(phase)/a
    u = 2*(h*np.cos(phase) - b*f*np.tanh(envelope))/(1+f*f)
    y = 221 - 4.5*i + 61*u
    ax.fill_between(X, 0, y, color=paper, lw=0, zorder=2*i)
    ax.plot(X, y, color=palette[2] if 13 <= i <= 19 else colors(i/32), lw=1.0, zorder=2*i+1)

ax.text(50, 165, "SEM Solver", color=ink, size=58, family="DejaVu Serif")
ax.text(55, 102, "Find and verify exact solutions", color="#d3d5da", size=20)
ax.text(55, 63, "of nonlinear ODEs and PDEs", color="#d3d5da", size=20)
fig.savefig(Path(__file__).resolve().parents[1] / "docs/assets/kdv.png")
