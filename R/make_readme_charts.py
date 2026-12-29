import csv
import matplotlib.pyplot as plt
import matplotlib.ticker as mtick
BLUE, ORANGE, GRAY, TEXT, TEXT2, GRID = "#257de0", "#f47230", "#b5b5b5", "#191919", "#666666", "#e6e6e6"
plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 10, "axes.edgecolor": GRID,
    "axes.labelcolor": TEXT2, "xtick.color": TEXT2, "ytick.color": TEXT2,
    "axes.spines.top": False, "axes.spines.right": False, "axes.grid": True, "axes.grid.axis": "y",
    "grid.color": GRID, "grid.linewidth": 0.8, "axes.axisbelow": True, "figure.dpi": 150})
def title(ax, main, sub):
    ax.set_title(main, loc="left", fontsize=13, fontweight="bold", color=TEXT, pad=22)
    ax.text(0, 1.02, sub, transform=ax.transAxes, fontsize=9.5, color=TEXT2)

rows = list(csv.DictReader(open("wyniki/09_porownanie_modeli.csv", encoding="utf-8")))
auc = {r["Model"]: float(r["AUC"]) for r in rows}
countries = [("Poland", "Polska"), ("Sweden", "Szwecja")]
lw = [auc[f"{pl} — Listwise deletion"] for _, pl in countries]
mi = [auc[f"{pl} — MICE"] for _, pl in countries]
fig, ax = plt.subplots(figsize=(8, 3.6))
ax.grid(axis="x"); ax.grid(axis="y", visible=False)
for i, ((c, _), a, b) in enumerate(zip(countries, lw, mi)):
    ax.plot([a, b], [i, i], color=GRID, linewidth=3, zorder=1)
    ax.plot(a, i, "o", color=GRAY, markersize=10, zorder=2, label="Listwise deletion" if i == 0 else None)
    ax.plot(b, i, "o", color=BLUE, markersize=10, zorder=2, label="Multiple imputation (MICE)" if i == 0 else None)
    ax.text(a, i + 0.18, f"{a:.3f}", ha="center", color=TEXT, fontsize=9)
    ax.text(b, i + 0.18, f"{b:.3f}", ha="center", color=TEXT, fontsize=9)
    ax.text(b + 0.004, i, f"+{b - a:.3f}", va="center", color=BLUE, fontsize=9, fontweight="bold")
ax.set_yticks([0, 1]); ax.set_yticklabels([c for c, _ in countries]); ax.set_ylim(-0.6, 1.7)
ax.set_xlim(0.70, 0.78); ax.set_xlabel("Test-set AUC")
ax.legend(frameon=False, loc="upper left", fontsize=9, ncol=2)
title(ax, "MICE improves predictive performance in both countries",
      "AUC of the weighted logistic regression on the 30% test set")
fig.tight_layout(); fig.savefig("images/01_auc_comparison.png"); plt.close(fig)

rows = list(csv.DictReader(open("wyniki/12_religia_PL_vs_SE.csv", encoding="utf-8")))
groups = [("1_niska", "Low"), ("2_srednia", "Medium"), ("3_wysoka", "High")]
fig, ax = plt.subplots(figsize=(8, 4.2))
for k, (kraj, name, col, off) in enumerate([("Polska", "Poland", BLUE, -0.12), ("Szwecja", "Sweden", ORANGE, 0.12)]):
    for i, (g, _) in enumerate(groups):
        r = next(r for r in rows if r["Kraj"] == kraj and r["Grupa"] == g)
        orr, lo, hi = float(r["OR"]), float(r["OR_lower"]), float(r["OR_upper"])
        ax.plot([i + off, i + off], [lo, hi], color=col, linewidth=2)
        ax.plot(i + off, orr, "o", color=col, markersize=8, markeredgecolor="white", markeredgewidth=1.5,
                label=name if i == 0 else None)
        if g == "3_wysoka":
            ax.text(i + off + 0.08, orr, f"OR {orr:.2f}", va="center", color=TEXT, fontsize=9)
ax.axhline(1, color=TEXT2, linewidth=1, linestyle="--")
ax.set_yscale("log"); ax.set_yticks([0.5, 1, 2, 5, 10]); ax.yaxis.set_major_formatter(mtick.FuncFormatter(lambda v, _: f"{v:g}")); ax.yaxis.set_minor_formatter(mtick.NullFormatter())
ax.set_xticks(range(3)); ax.set_xticklabels([f"{n} religiosity" for _, n in groups])
ax.set_xlim(-0.5, 2.7); ax.set_ylabel("Odds ratio vs. non-religious (log scale)")
ax.legend(frameon=False, loc="upper left", fontsize=9)
title(ax, "Religiosity matters for happiness in Sweden, not in Poland",
      "Odds ratios with 95% confidence intervals, MICE models (OR = 1: no effect)")
fig.tight_layout(); fig.savefig("images/02_religiosity_or.png"); plt.close(fig)
print("ok")
