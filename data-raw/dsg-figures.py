"""Generate the SVG figures of the DSG article."""

FONT = "font-family='Helvetica, Arial, sans-serif'"
# Okabe-Ito colours. Each entry: light tint for fills, a darkened shade with a
# contrast of at least 4.5:1 against white for text and table headers, and the
# Okabe-Ito hue itself for marks (always drawn with a dark outline).
C = {
    "inst": ("#d1e6f1", "#0072b2", "#0072b2"),   # instance level: blue
    "prof": ("#faeed1", "#9c6c00", "#e69f00"),   # intermediate level: orange
    "elem": ("#d1eee6", "#008561", "#009e73"),   # element level: bluish green
    "feat": ("#f3d2b8", "#c05500", "#d55e00"),   # highlighted feature: vermillion
    "grey": ("#f2f2f2", "#555555", "#555555"),
    "pad":  ("#ffffff", "#bdbdbd", "#bdbdbd"),
    "ink": "#333333",
}
MARK_EDGE = "#333333"


class SVG:
    def __init__(self, w, h):
        self.w, self.h, self.parts = w, h, []

    def add(self, s):
        self.parts.append(s)

    def rect(self, x, y, w, h, fill, stroke, sw=1, rx=0, dash=None):
        d = f" stroke-dasharray='{dash}'" if dash else ""
        self.add(f"<rect x='{x}' y='{y}' width='{w}' height='{h}' rx='{rx}' fill='{fill}' "
                 f"stroke='{stroke}' stroke-width='{sw}'{d}/>")

    def text(self, x, y, s, size=12, anchor="start", weight="normal", fill=C["ink"],
             style="normal", family=None):
        fam = family or FONT
        s = s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
        self.add(f"<text x='{x}' y='{y}' {fam} font-size='{size}' text-anchor='{anchor}' "
                 f"font-weight='{weight}' font-style='{style}' fill='{fill}'>{s}</text>")

    def mono(self, x, y, s, size=11, anchor="start", weight="normal", fill=C["ink"]):
        self.text(x, y, s, size, anchor, weight, fill,
                  family="font-family='Menlo, Consolas, monospace'")

    def line(self, x1, y1, x2, y2, stroke=C["ink"], sw=1.2, arrow=False, dash=None):
        a = " marker-end='url(#arrow)'" if arrow else ""
        d = f" stroke-dasharray='{dash}'" if dash else ""
        self.add(f"<line x1='{x1}' y1='{y1}' x2='{x2}' y2='{y2}' stroke='{stroke}' "
                 f"stroke-width='{sw}'{a}{d}/>")

    def path(self, d, stroke=C["ink"], sw=1.2, fill="none", arrow=False, dash=None):
        a = " marker-end='url(#arrow)'" if arrow else ""
        ds = f" stroke-dasharray='{dash}'" if dash else ""
        self.add(f"<path d='{d}' stroke='{stroke}' stroke-width='{sw}' fill='{fill}'{a}{ds}/>")

    def circle(self, x, y, r=3, fill="#888888", stroke=MARK_EDGE):
        self.add(f"<circle cx='{x}' cy='{y}' r='{r}' fill='{fill}' stroke='{stroke}' stroke-width='0.8'/>")

    def square(self, x, y, r=3.5, fill="#888888", stroke=MARK_EDGE):
        self.add(f"<rect x='{x - r}' y='{y - r}' width='{2 * r}' height='{2 * r}' fill='{fill}' "
                 f"stroke='{stroke}' stroke-width='0.8'/>")

    def diamond(self, x, y, r=5, fill="#888888", stroke=MARK_EDGE):
        self.add(f"<path d='M{x},{y - r} L{x + r},{y} L{x},{y + r} L{x - r},{y} z' fill='{fill}' "
                 f"stroke='{stroke}' stroke-width='0.8'/>")

    # Marks per role: observations circles, profiles squares, features diamonds
    def obs(self, x, y, r=3):
        self.circle(x, y, r, C["elem"][2])

    def prof(self, x, y, r=3.5):
        self.square(x, y, r, C["prof"][2])

    def feat(self, x, y, r=5):
        self.diamond(x, y, r, C["inst"][2])

    def save(self, fn):
        head = (f"<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 {self.w} {self.h}' "
                f"width='{self.w}' height='{self.h}'>"
                "<defs><marker id='arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='7' "
                "markerHeight='7' orient='auto-start-reverse'><path d='M0,0 L10,5 L0,10 z' "
                f"fill='{C['ink']}'/></marker></defs>"
                f"<rect width='{self.w}' height='{self.h}' fill='white'/>")
        with open(fn, "w") as f:
            f.write(head + "\n".join(self.parts) + "</svg>\n")


def table(svg, x, y, title, cols, widths, rows, colour, highlight=(), rh=20, sub=None):
    """Draw a table; returns the y of each row's centre and the table bottom."""
    fill, stroke = C[colour][0], C[colour][1]
    w = sum(widths)
    svg.text(x, y - 8, title, 13, weight="bold", fill=stroke)
    if sub:
        svg.text(x + w, y - 8, sub, 11, anchor="end", style="italic", fill="#666666")
    svg.rect(x, y, w, rh, stroke, stroke)
    cx = x
    for c, cw in zip(cols, widths):
        svg.mono(cx + 6, y + 14, c, 11, weight="bold", fill="white")
        cx += cw
    centres = []
    for i, r in enumerate(rows):
        ry = y + rh * (i + 1)
        f = C["feat"][0] if i in highlight else fill
        svg.rect(x, ry, w, rh, f, stroke, 0.8)
        cx = x
        for v, cw in zip(r, widths):
            if v == "":
                svg.rect(cx + 1, ry + 1, cw - 2, rh - 2, "#ffffff", "#ffffff", 0)
            else:
                svg.mono(cx + 6, ry + 14, v, 11)
            cx += cw
        centres.append(ry + rh / 2)
    # border around each run of highlighted rows, so that the highlight does
    # not depend on colour alone
    run = []
    for i in list(range(len(rows))) + [None]:
        if i is not None and i in highlight:
            run.append(i)
        elif run:
            svg.rect(x, y + rh * (run[0] + 1), w, rh * len(run), "none", C["feat"][1], 2.2)
            run = []
    return centres, y + rh * (len(rows) + 1)


# ---------------------------------------------------------------------------
# Figure 1: relational view of a timeSeries collection
def fig_relational():
    s = SVG(680, 330)
    inst = [["CAT01", "0.62", "41.62", "155"], ["CAT02", "2.82", "41.98", "76"],
            ["CAT03", "1.25", "41.12", "68"]]
    ic, ib = table(s, 20, 60, "station", ["station_id", "lon", "lat", "alt"], [88, 50, 56, 44],
                   inst, "inst", highlight=(1,), sub="instance dimension")
    obs = [["CAT01", "2024-07-01", "27.1"], ["CAT01", "2024-07-02", "28.4"], ["CAT01", "2024-07-03", "29.0"],
           ["CAT02", "2024-07-01", "25.3"], ["CAT02", "2024-07-02", "26.0"], ["CAT02", "2024-07-03", "26.8"],
           ["CAT02", "2024-07-04", "27.5"], ["CAT03", "2024-07-03", "26.1"], ["CAT03", "2024-07-04", "26.9"]]
    oc, ob = table(s, 420, 60, "obs", ["station", "time", "tas"], [84, 96, 60], obs, "elem",
                   highlight=(3, 4, 5, 6), sub="sample dimension")
    # key arrow from CAT02 to its element rows
    s.path(f"M258,{ic[1]} C330,{ic[1]} 340,{(oc[3] + oc[6]) / 2} 412,{(oc[3] + oc[6]) / 2}",
           stroke=C["feat"][1], sw=1.6, arrow=True)
    s.path(f"M416,{oc[3] - 9} L410,{oc[3] - 9} L410,{oc[6] + 9} L416,{oc[6] + 9}",
           stroke=C["feat"][1], sw=1.4)
    s.text(335, ic[1] - 14, "key: count or", 11, anchor="middle", fill=C["feat"][1])
    s.text(335, ic[1] - 1, "index variable", 11, anchor="middle", fill=C["feat"][1])
    # annotations under the instance table
    s.text(20, ib + 24, "instance variables: identifier (cf_role),", 11, fill=C["inst"][1])
    s.text(20, ib + 38, "coordinates and other variables of the station", 11, fill=C["inst"][1])
    s.text(420, ob + 22, "element coordinate and data variables", 11, fill=C["elem"][1])
    # feature legend
    s.rect(20, 238, 300, 56, "#ffffff", C["feat"][1], 1.4, rx=6)
    s.text(32, 258, "feature CAT02", 12, weight="bold", fill=C["feat"][1])
    s.text(32, 274, "= 1 row of the instance table", 11)
    s.text(32, 287, "+ the 4 rows of the element table that refer to it", 11)
    s.text(20, 22, "Collection (featureType = timeSeries)", 14, weight="bold")
    s.save("dsg-relational.svg")


# ---------------------------------------------------------------------------
# Figure 2: the six feature types
def axes(s, x, y, w, h, xl, yl):
    s.line(x, y + h, x + w, y + h, sw=1, arrow=True)
    s.line(x, y + h, x, y, sw=1, arrow=True)
    s.text(x + w, y + h + 14, xl, 11, anchor="end", style="italic")
    s.text(x - 6, y + 8, yl, 11, anchor="end", style="italic")


def fig_types():
    s = SVG(680, 470)
    pw, ph = 170, 120
    panels = [(40, 40), (265, 40), (490, 40), (40, 270), (265, 270), (490, 270)]
    titles = ["point", "timeSeries", "trajectory", "profile", "timeSeriesProfile", "trajectoryProfile"]
    subs = ["single observations", "fixed x, y; varying t", "x, y, t vary along a path",
            "fixed x, y, t; varying z", "profiles over time at fixed x, y",
            "profiles along a path"]
    for (x, y), t, sb in zip(panels, titles, subs):
        s.text(x + pw / 2, y - 14, t, 13, anchor="middle", weight="bold",
               family="font-family='Menlo, Consolas, monospace'")
        s.text(x + pw / 2, y + ph + 34, sb, 11, anchor="middle", fill="#555555")
    dot = "#7a7a7a"
    # point: x-y scatter
    x, y = panels[0]
    axes(s, x, y, pw, ph, "x", "y")
    for px, py in [(25, 90), (60, 40), (95, 75), (120, 25), (140, 95), (40, 60), (110, 55)]:
        s.obs(x + px, y + py, 3.5)
    # timeSeries: t on horizontal, value marks at fixed station
    x, y = panels[1]
    axes(s, x, y, pw, ph, "t", "station")
    for j, (sy, n) in enumerate([(30, 9), (60, 6), (90, 8)]):
        s.line(x + 10, y + sy, x + pw - 10, y + sy, stroke=C["inst"][1], sw=1, dash="3,3")
        s.feat(x + 4, y + sy)
        for i in range(n):
            s.obs(x + 20 + i * (130 / max(n - 1, 1)) * (1 if j != 1 else 0.8), y + sy)
    # trajectory: curved path in x-y with dots
    x, y = panels[2]
    axes(s, x, y, pw, ph, "x", "y")
    s.path(f"M{x+15},{y+100} C{x+50},{y+20} {x+90},{y+120} {x+150},{y+30}",
           stroke=C["inst"][1], sw=1.2, dash="3,3")
    import math
    for i in range(11):
        tt = i / 10
        bx = (1 - tt) ** 3 * 15 + 3 * (1 - tt) ** 2 * tt * 50 + 3 * (1 - tt) * tt ** 2 * 90 + tt ** 3 * 150
        by = (1 - tt) ** 3 * 100 + 3 * (1 - tt) ** 2 * tt * 20 + 3 * (1 - tt) * tt ** 2 * 120 + tt ** 3 * 30
        s.obs(x + bx, y + by)
    s.text(x + 15, y + 116, "t₀", 10, anchor="middle", fill="#555555")
    s.text(x + 156, y + 24, "tₙ", 10, anchor="middle", fill="#555555")
    # profile: z downward
    x, y = panels[3]
    s.line(x, y, x + pw, y, sw=1, arrow=True)
    s.line(x, y, x, y + ph, sw=1, arrow=True)
    s.text(x + pw, y - 4, "x, y", 11, anchor="end", style="italic")
    s.text(x - 6, y + ph, "z", 11, anchor="end", style="italic")
    for px in (55, 115):
        s.line(x + px, y + 8, x + px, y + ph - 8, stroke=C["inst"][1], sw=1, dash="3,3")
        s.feat(x + px, y + 4)
        for i in range(6):
            s.obs(x + px, y + 18 + i * 17)
    # timeSeriesProfile: grid t x z
    x, y = panels[4]
    s.line(x, y, x + pw, y, sw=1, arrow=True)
    s.line(x, y, x, y + ph, sw=1, arrow=True)
    s.text(x + pw, y - 4, "t", 11, anchor="end", style="italic")
    s.text(x - 6, y + ph, "z", 11, anchor="end", style="italic")
    for k in range(5):
        px = 25 + k * 30
        s.line(x + px, y + 8, x + px, y + ph - 8, stroke=C["prof"][1], sw=1, dash="3,3")
        s.prof(x + px, y + 4)
        for i in range(5 + (k % 2)):
            s.obs(x + px, y + 18 + i * 18)
    s.text(x + pw / 2, y + ph + 16, "one station", 10, anchor="middle", fill="#555555")
    # trajectoryProfile: curtain along a path (oblique)
    x, y = panels[5]
    axes(s, x, y, pw, ph, "x", "y")
    track = [(20, 40), (55, 30), (90, 42), (125, 30), (155, 38)]
    s.path("M" + " L".join(f"{x+a},{y+b}" for a, b in track), stroke=C["inst"][1], sw=1.2, dash="3,3")
    for a, b in track:
        s.prof(x + a, y + b)
        s.line(x + a, y + b + 4, x + a, y + b + 70, stroke=C["prof"][1], sw=1, dash="2,3")
        for i in range(4):
            s.obs(x + a, y + b + 18 + i * 16, 2.6)
    s.text(x + 182, y + 100, "z", 11, style="italic")
    s.line(x + 176, y + 66, x + 176, y + 104, sw=1, arrow=True)
    # legend
    lx, ly = 40, 452
    s.feat(lx, ly - 4)
    s.text(lx + 10, ly, "feature (station, path)", 11)
    s.prof(lx + 200, ly - 4)
    s.text(lx + 210, ly, "profile", 11)
    s.obs(lx + 320, ly - 4, 3.5)
    s.text(lx + 330, ly, "observation", 11)
    s.save("dsg-feature-types.svg")


# ---------------------------------------------------------------------------
# Figure 3: nested timeSeriesProfile
def fig_nested():
    s = SVG(680, 360)
    # table positions and column widths; the arrows are derived from these
    sx, sw = 20, [84, 44, 50]
    px, pw = 240, [64, 84, 86]
    ox, ow = 510, [58, 52, 46]
    stc, stb = table(s, sx, 70, "station", ["station_id", "lon", "lat"], sw,
                     [["M1", "3.20", "41.80"], ["M2", "3.45", "41.95"]], "inst", highlight=(0,),
                     sub="level 1")
    prc, prb = table(s, px, 70, "profile", ["station", "profile_id", "time"], pw,
                     [["M1", "101", "2024-07-01"], ["M2", "102", "2024-07-01"], ["M1", "103", "2024-07-02"]], "prof",
                     highlight=(0, 2), sub="level 2")
    obs = [["101", "0", "24.1"], ["101", "10", "21.3"], ["101", "20", "17.8"],
           ["102", "0", "24.6"], ["102", "10", "22.0"], ["102", "20", "18.4"],
           ["103", "0", "24.4"], ["103", "10", "21.1"]]
    obc, obb = table(s, ox, 70, "obs", ["profile", "depth", "temp"], ow, obs, "elem",
                     highlight=(0, 1, 2, 6, 7), sub="level 3")
    def link(x1, y1, x2, y2):
        # S-curve from the right edge of one table to the left edge of the next
        xm = (x1 + x2) / 2
        s.path(f"M{x1},{y1} C{xm},{y1} {xm},{y2} {x2},{y2}", stroke=C["feat"][1], sw=1.3, arrow=True)

    s_right, p_right = sx + sum(sw), px + sum(pw)
    for r in (0, 2):                                   # station M1 -> profiles 101, 103
        link(s_right, stc[0], px - 3, prc[r])
    link(p_right, prc[0], ox - 3, obc[1])              # profile 101 -> its observations
    link(p_right, prc[2], ox - 3, (obc[6] + obc[7]) / 2)  # profile 103 -> its observations
    s.text(20, 274, "Links: profiles refer to their station through the index variable station_index;",
           11, fill="#555555", style="italic")
    s.text(20, 288, "observations refer to their profile through the count variable row_size.",
           11, fill="#555555", style="italic")
    s.text(20, 24, "Collection (featureType = timeSeriesProfile)", 14, weight="bold")
    s.rect(20, 298, 640, 58, "#ffffff", C["feat"][1], 1.4, rx=6)
    s.text(32, 318, "feature M1 (featureType timeSeriesProfile, level 1)", 12, weight="bold",
           fill=C["feat"][1])
    s.text(32, 334, "= station M1 + its profiles 101 and 103 + their 5 observations.", 11)
    s.text(32, 348, "Profile 103 is a feature too (featureType profile, level 2), with parent M1.", 11)
    s.save("dsg-nested.svg")


# ---------------------------------------------------------------------------
# Figure 4: storage representations
def grid(s, x, y, rows, cols, cells, colours, cw=26, ch=20):
    for i in range(rows):
        for j in range(cols):
            v = cells[i][j]
            if v is None:
                s.rect(x + j * cw, y + i * ch, cw, ch, "#ffffff", C["pad"][1], 0.8, dash="2,2")
            else:
                s.rect(x + j * cw, y + i * ch, cw, ch, colours[i], "#666666", 0.8)
                s.mono(x + j * cw + cw / 2, y + i * ch + 14, v, 10, anchor="middle")


def fig_storage():
    s = SVG(680, 440)
    cols = ["#b8d8e9", "#f8e4b8", "#b8e4d8"]
    names = ["A", "B", "C"]
    # orthogonal
    s.text(20, 28, "Orthogonal multidimensional", 13, weight="bold")
    s.text(20, 44, "all features share the element coordinate", 11, fill="#555555")
    grid(s, 60, 60, 3, 4, [["a1", "a2", "a3", "a4"], ["b1", "b2", "b3", "b4"],
                           ["c1", "c2", "c3", "c4"]], cols)
    for i, n in enumerate(names):
        s.mono(48, 74 + i * 20, n, 11, anchor="end", weight="bold")
    s.mono(60, 136, "time(obs)", 10, fill="#555555")
    s.mono(60, 150, "tas(station, obs)", 10, fill="#555555")
    # incomplete
    s.text(360, 28, "Incomplete multidimensional", 13, weight="bold")
    s.text(360, 44, "own element coordinates, padded", 11, fill="#555555")
    grid(s, 400, 60, 3, 4, [["a1", "a2", "a3", None], ["b1", "b2", "b3", "b4"],
                            ["c1", "c2", None, None]], cols)
    for i, n in enumerate(names):
        s.mono(388, 74 + i * 20, n, 11, anchor="end", weight="bold")
    s.mono(400, 136, "time(station, obs)", 10, fill="#555555")
    s.mono(400, 150, "tas(station, obs)", 10, fill="#555555")
    s.rect(520, 64, 12, 12, "#ffffff", C["pad"][1], 0.8, dash="2,2")
    s.text(538, 74, "missing value", 10, fill="#555555")
    # contiguous ragged
    s.text(20, 196, "Contiguous ragged", 13, weight="bold")
    s.text(20, 212, "blocks per feature; count variable on the instance dimension", 11, fill="#555555")
    vals = ["a1", "a2", "a3", "b1", "b2", "b3", "b4", "c1", "c2"]
    who = [0, 0, 0, 1, 1, 1, 1, 2, 2]
    for k, (v, w) in enumerate(zip(vals, who)):
        s.rect(60 + k * 26, 228, 26, 20, cols[w], "#666666", 0.8)
        s.mono(73 + k * 26, 242, v, 10, anchor="middle")
    s.mono(60, 266, "tas(obs)", 10, fill="#555555")
    s.mono(60, 290, "row_size(station) = 3, 4, 2", 10, weight="bold")
    s.mono(60, 304, ':sample_dimension = "obs"', 10, fill="#555555")
    # indexed ragged
    s.text(360, 196, "Indexed ragged", 13, weight="bold")
    s.text(360, 212, "any order; index variable on the sample dimension", 11, fill="#555555")
    order = [(0, "a1"), (1, "b1"), (1, "b2"), (0, "a2"), (2, "c1"), (1, "b3"), (0, "a3"),
             (2, "c2"), (1, "b4")]
    for k, (w, v) in enumerate(order):
        s.rect(400 + k * 26, 228, 26, 20, cols[w], "#666666", 0.8)
        s.mono(413 + k * 26, 242, v, 10, anchor="middle")
    s.mono(400, 266, "tas(obs)", 10, fill="#555555")
    s.mono(400, 290, "station_index(obs) = 0,1,1,0,2,1,0,2,1", 10, weight="bold")
    s.mono(400, 304, ':instance_dimension = "station"', 10, fill="#555555")
    # common result
    s.rect(20, 340, 640, 76, "#f7f7f7", "#999999", 1, rx=6)
    s.text(36, 362, "ncdfCF reads all four into the same structure:", 12, weight="bold")
    s.text(36, 380, "an instance table of 3 stations and an observation table of 9 observations, each", 11)
    s.text(36, 396, "observation linked to its station (padding removed).", 11)
    s.save("dsg-storage.svg")


# ---------------------------------------------------------------------------
# Figure 5: ncdfCF classes
def box(s, x, y, w, h, title, lines, colour, mono_title=True):
    fill, stroke = C[colour][0], C[colour][1]
    s.rect(x, y, w, h, fill, stroke, 1.4, rx=6)
    if mono_title:
        s.mono(x + 10, y + 20, title, 12, weight="bold", fill=stroke)
    else:
        s.text(x + 10, y + 20, title, 12, weight="bold", fill=stroke)
    for i, l in enumerate(lines):
        s.text(x + 10, y + 40 + i * 15, l, 11)


def fig_classes():
    s = SVG(680, 470)
    box(s, 20, 20, 185, 90, "CFDataset", ["file_type: discrete sampling", "geometry", "collection",
                                           "[[ name ]]"], "grey")
    box(s, 260, 20, 400, 150, "CFFeatureCollection", [
        "the tables: features, profiles, observations",
        "identifiers and coordinates read on opening",
        "featureType, size, extent",
        "instances(), profiles(), observations()",
        "subset(...), variables(), features(), find_by_name()",
        "inherits CFObject"], "inst")
    s.line(205, 60, 256, 60, arrow=True)
    s.text(231, 52, "collection", 10, anchor="middle", fill="#555555")
    box(s, 260, 220, 190, 165, "CFFeature", [
        "a handle into the collection",
        "feature_id, featureType",
        "parent, properties, extent",
        "features(), profiles()  (nested)",
        "observations(vars)",
        "subset(...), variables(),",
        "find_by_name()", "inherits CFObject"], "feat")
    box(s, 470, 220, 190, 165, "CFFeatureVariable", [
        "a column + its attributes",
        "role, table, extent",
        "values(), data.table()",
        "subset(...)",
        "time: CFTime instance",
        "feature: scope, or NULL",
        "inherits CFObject"], "elem")
    s.line(355, 170, 355, 216, arrow=True)
    s.line(565, 170, 565, 216, arrow=True)
    s.text(361, 196, "created on request", 10, fill="#555555")
    s.text(571, 196, "created on request", 10, fill="#555555")
    s.line(450, 300, 466, 300, arrow=True)
    s.text(460, 292, "scope", 9, anchor="middle", fill="#555555")
    # netCDF objects and output
    box(s, 20, 135, 200, 80, "NC objects", ["NCVariable for every netCDF", "variable, including count",
                                             "and index variables"], "grey", mono_title=False)
    s.line(222, 168, 256, 150, dash="4,3", arrow=True)
    s.text(224, 138, "read", 10, fill="#555555")
    box(s, 20, 245, 200, 80, "data.table", ["one row per feature, profile", "or observation, with the columns",
                                             "of its feature (and profile)"], "grey")
    s.line(258, 160, 222, 278, arrow=True)
    s.text(229, 236, "tables", 10, anchor="end", fill="#555555")
    box(s, 470, 410, 190, 50, "CFTime (package CFtime)", ["timestamps in any CF calendar"], "grey",
        mono_title=False)
    s.line(565, 385, 565, 406, arrow=True)
    s.save("dsg-classes.svg")


if __name__ == "__main__":
    fig_relational()
    fig_types()
    fig_nested()
    fig_storage()
    fig_classes()
