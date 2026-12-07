"""
Generate the 'garden of forking paths' build-up slides as inline SVG.

Writes zurich/_forking-paths.qmd, which uncertainty.qmd pulls in with
{{< include _forking-paths.qmd >}}. Text in the SVG inherits the slide font (Jost).

Re-run after editing:  python3 zurich/code/forking-paths.py
"""
from pathlib import Path

OUT = Path(__file__).resolve().parent.parent / "_forking-paths.qmd"

# Palette (matches deck + KSI plots)
INK = "#252525"
FADE = "#d3d3d3"
FADE_TXT = "#bdbdbd"
GUIDE = "#bdbdbd"
GUIDE_TXT = "#737373"
ACCENT = "#2f6db5"   # = .anal blue in theme/style.css

# Geometry (SVG units)
W, H = 1400, 680
CY = 425                      # vertical centre of the tree
X_DATA, X_F1, X_F2, X_F3, X_LEAF = 40, 320, 510, 700, 890
L1 = [CY - 140, CY + 140]
L2 = [y + d for y in L1 for d in (-70, 70)]
LEAVES = [y + d for y in L2 for d in (-35, 35)]
OUTCOMES = [">", ">", ">", "<", ">", "<", ">", ">"]
HIGHLIGHT = (0, 1, 3)         # indices of the path: level-1, level-2, leaf

GUIDES = [
    (X_F1, "outlier removal", 40),
    (X_F2, "data transformation", 76),
    (X_F3, "statistical models", 112),
]

FOOTER = "::: footer\n&nbsp;\n:::\n"
CITE = "<span style='font-size:0.45em; color:#737373; font-weight:400;'>"


def line(x1, y1, x2, y2, colour, width=2, arrow=None):
    m = f' marker-end="url(#{arrow})"' if arrow else ""
    return (f'<line x1="{x1}" y1="{y1}" x2="{x2}" y2="{y2}" stroke="{colour}" '
            f'stroke-width="{width}" stroke-linecap="round"{m}/>')


def text(x, y, s, colour=INK, size=30, anchor="start", weight=400):
    return (f'<text x="{x}" y="{y}" fill="{colour}" font-size="{size}" '
            f'font-weight="{weight}" text-anchor="{anchor}" '
            f'dominant-baseline="middle">{s}</text>')


def svg(sid, depth=0, outcomes=False, mode="plain", spec_label=False,
        p_main=False, prereg_result=False):
    """
    depth: 0 = no forks, 1..3 = number of fork levels drawn
    mode:  'plain' (all ink), 'highlight' (one accent path, rest faded),
           'all' (every path accent)
    """
    a_ink, a_acc, a_fade = f"ai{sid}", f"aa{sid}", f"af{sid}"
    defs = "".join(
        f'<marker id="{i}" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" '
        f'markerHeight="7" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="{c}"/></marker>'
        for i, c in ((a_ink, INK), (a_acc, ACCENT), (a_fade, FADE))
    )
    el = [f"<defs>{defs}</defs>"]

    def style(on_path):
        if mode == "plain":
            return INK, 2, a_ink
        if mode == "all" or on_path:
            return ACCENT, 4, a_acc
        return FADE, 2, a_fade

    # Guides
    if depth >= 1:
        el.append(text(X_F1 - 12, GUIDES[0][2], "Different choices for …", GUIDE_TXT, 26, "end"))
    for i, (gx, label, ty) in enumerate(GUIDES[:depth]):
        el.append(f'<line x1="{gx}" y1="{ty - 16}" x2="{gx}" y2="{H - 10}" stroke="{GUIDE}" '
                  f'stroke-width="1.5" stroke-dasharray="2 5"/>')
        el.append(text(gx + 12, ty, label, GUIDE_TXT, 26))

    # Trunk: data --analysis-->
    c, w, arr = style(True)
    trunk_colour = INK if mode == "plain" else c
    el.append(text(X_DATA, CY, "data"))
    el.append(line(X_DATA + 80, CY, X_F1, CY, trunk_colour, w,
                   arr if depth == 0 else None))
    el.append(text((X_DATA + 80 + X_F1) / 2, CY - 28, "analysis", anchor="middle"))
    if depth == 0 and p_main:
        el.append(text(X_F1 + 20, CY, "p &lt; 0.05"))

    # Forks (draw faded first so highlighted path sits on top)
    segs = []
    if depth >= 1:
        for i, y in enumerate(L1):
            segs.append((i == HIGHLIGHT[0], X_F1, CY, X_F2 if depth > 1 else X_F2, y, False))
    if depth >= 2:
        for j, y in enumerate(L2):
            parent = L1[j // 2]
            on = j // 2 == HIGHLIGHT[0] and j == HIGHLIGHT[1]
            segs.append((on, X_F2, parent, X_F3, y, False))
    if depth >= 3:
        for k, y in enumerate(LEAVES):
            parent = L2[k // 2]
            on = k // 2 == HIGHLIGHT[1] and k == HIGHLIGHT[2]
            segs.append((on, X_F3, parent, X_LEAF, y, True))
    for on, x1, y1, x2, y2, is_leaf in sorted(segs, key=lambda s: s[0]):
        c, w, arr = style(on)
        el.append(line(x1, y1, x2, y2, c, w, arr if is_leaf else None))

    # Outcomes
    if depth >= 3:
        for k, y in enumerate(LEAVES):
            on = k == HIGHLIGHT[2]
            label = f"p {'&lt;' if OUTCOMES[k] == '<' else '&gt;'} 0.05"
            if outcomes:
                if mode == "plain":
                    el.append(text(X_LEAF + 18, y, label))
                elif mode == "all":
                    el.append(text(X_LEAF + 18, y, label, ACCENT, weight=600))
                else:
                    el.append(text(X_LEAF + 18, y, label,
                                   ACCENT if on else FADE_TXT, weight=600 if on else 400))
                    if on and p_main:
                        el.append(text(X_LEAF + 150, y, "publish!", ACCENT, weight=600))
            elif prereg_result and on:
                el.append(text(X_LEAF + 18, y, label, ACCENT, weight=600))

    if spec_label:
        el.append(f'<foreignObject x="1090" y="{CY - 110}" width="320" height="220">'
                  f'<div xmlns="http://www.w3.org/1999/xhtml" style="font-size:44px; line-height:1.25; color:{INK};">'
                  f'This is<br><span class="anal" style="font-weight:600;">specification</span><br>'
                  f'<span class="anal" style="font-weight:600;">uncertainty</span></div></foreignObject>')

    body = "\n".join(el)
    return (f'```{{=html}}\n<svg viewBox="0 0 {W} {H}" '
            f'style="width:100%; height:560px; font-family:inherit; overflow:visible;" '
            f'preserveAspectRatio="xMinYMin meet">\n{body}\n</svg>\n```\n')


def slide(title, body):
    head = (f"## {title} {{transition=\"none\"}}" if title
            else "## [Garden of forking paths]{style=\"visibility:hidden\"} {transition=\"none\"}")  # hidden title keeps the tree in the same place
    return f"{head}\n\n{body}\n{CREDIT}\n{FOOTER}\n"


CREDIT = ('::: {style="font-size: 60%; color:#525252; margin-top: -0.5em;"}\n'
          '-- via Matt Kay\n:::\n')

GOFP = f"Garden of forking paths {CITE}[Gelman &amp; Loken 2014]</span>"
MULTI = f"Multiverse analysis {CITE}[Steegen, Tuerlinckx, Gelman &amp; Vanpaemel 2016]</span>"

slides = [
    slide(GOFP, svg(1, depth=0, p_main=True)),
    slide(GOFP, svg(2, depth=0)),
    slide(GOFP, svg(3, depth=1)),
    slide(GOFP, svg(4, depth=2)),
    slide(GOFP, svg(5, depth=3)),
    slide(GOFP, svg(6, depth=3, outcomes=True)),
    slide(GOFP, svg(7, depth=3, outcomes=True, spec_label=True)),
    slide(GOFP, svg(8, depth=3, outcomes=True, mode="highlight", p_main=True)),
    slide(MULTI, svg(11, depth=3, outcomes=True, mode="all")),
]

header = ("<!-- Generated by code/forking-paths.py; edit that script and re-run "
          "rather than editing this file. -->\n\n")
OUT.write_text(header + "\n".join(slides))
print(f"Wrote {OUT}")
