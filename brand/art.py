#!/usr/bin/env python3
"""Draw the front page illustration: the mark as a building, with the three products around it.

Needs fonttools and brotli. Writes static/brand/site.svg.
"""
import math
import os
import re

from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
from fontTools.ttLib import TTFont

import logo

W, H, CX, CY, S = 860, 700, 408, 318, 3.15
COS, SIN = math.cos(math.radians(30)), .5


def iso(x, y, z=0):
    """Ground coordinates, with (0, 0) at the centre, to the drawing."""
    return CX + (x - y) * COS * S, CY + (x + y) * SIN * S - z * S


def path(points, close=True):
    return "M" + "L".join(f"{x:.1f} {y:.1f}" for x, y in points) + ("Z" if close else "")


def outline(d, steps=22):
    """The points along a parenthesis drawn by logo.paren."""
    n = [float(v) for v in re.findall(r"-?[\d.]+", d)]
    pts = [(n[0], n[1]), (n[2], n[3])]
    curve = lambda a, b, c, e: [tuple((1 - t) ** 3 * p + 3 * (1 - t) ** 2 * t * q + 3 * (1 - t) * t * t * r + t ** 3 * s
                                      for p, q, r, s in zip(a, b, c, e)) for t in (i / steps for i in range(1, steps + 1))]
    pts += curve(pts[-1], (n[4], n[5]), (n[6], n[7]), (n[8], n[9]))
    pts.append((n[10], n[11]))
    pts += curve(pts[-1], (n[12], n[13]), (n[14], n[15]), (n[16], n[17]))[:-1]
    return pts


def solid(points, base, top, face, edge, wall):
    """An extruded shape. WALL gives the colour of a side from how much it faces the viewer."""
    area = sum(a[0] * b[1] - b[0] * a[1] for a, b in zip(points, points[1:] + points[:1]))
    if area < 0:
        points = points[::-1]
    sides = []
    for a, b in zip(points, points[1:] + points[:1]):
        nx, ny = b[1] - a[1], a[0] - b[0]
        size = math.hypot(nx, ny) or 1
        if nx + ny > 0:
            sides.append((a[0] + a[1] + b[0] + b[1], wall((nx + ny) / size / math.sqrt(2), nx / size),
                          path([iso(*a, base), iso(*b, base), iso(*b, top), iso(*a, top)])))
    out = "".join(f'<path d="{d}" fill="{c}" stroke="{c}" stroke-width=".6"/>' for _, c, d in sorted(sides))
    return out + f'<path d="{path([iso(*p, top) for p in points])}" fill="{face}" stroke="{edge}" stroke-width="1.6"/>'


def mix(a, b, t):
    a, b = ([int(c[i:i + 2], 16) for i in (1, 3, 5)] for c in (a, b))
    return "#" + "".join(f"{round(p + (q - p) * max(0, min(1, t))):02x}" for p, q in zip(a, b))


def label(text, x, y, colour, size=12):
    font = TTFont(os.path.join(logo.HERE, "..", "static", "fonts", "ibm-plex-mono.woff2"))
    glyphs, cmap, k, d, at = font.getGlyphSet(), font.getBestCmap(), size / font["head"].unitsPerEm, "", 0
    for ch in text:
        pen = SVGPathPen(glyphs, ntos=lambda n: f"{n:.1f}")
        glyphs[cmap[ord(ch)]].draw(TransformPen(pen, (k, 0, 0, -k, at, 0)))
        d, at = d + pen.getCommands(), at + glyphs[cmap[ord(ch)]].width * k
    return (f'<g transform="translate({x:.1f} {y:.1f})"><rect x="-9" y="-15" width="{at + 18:.1f}" height="22" rx="5" fill="#0c141c" '
            f'stroke="{colour}" stroke-opacity=".75"/><path d="{d}" fill="{colour}"/></g>')


def square(x, y, r):
    return [(x - r, y - r), (x + r, y - r), (x + r, y + r), (x - r, y + r)]


def main():
    T, G = "#55c5b7", "#ffc474"
    out = [f'''<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}">
<defs>
<radialGradient id="haze"><stop offset="0" stop-color="#1c6d6b" stop-opacity=".62"/><stop offset=".55" stop-color="#12424c" stop-opacity=".26"/><stop offset="1" stop-color="#101923" stop-opacity="0"/></radialGradient>
<linearGradient id="roof" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#a6f3e6"/><stop offset=".55" stop-color="#6fdccd"/><stop offset="1" stop-color="#3fb5a7"/></linearGradient>
<linearGradient id="plate" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#1a3641"/><stop offset="1" stop-color="#101f2a"/></linearGradient>
<filter id="glow" x="-30%" y="-30%" width="160%" height="160%"><feGaussianBlur stdDeviation="17"/></filter>
<filter id="soft" x="-60%" y="-60%" width="220%" height="220%"><feGaussianBlur stdDeviation="5"/></filter>
</defs>
<ellipse cx="{CX}" cy="{CY + 30}" rx="400" ry="330" fill="url(#haze)"/>''']
    add = out.append

    # Ground lines and dots, fading out by distance.
    for i in range(-9, 10):
        for a, b in (((i * 12, -112), (i * 12, 112)), ((-112, i * 12), (112, i * 12))):
            add(f'<path d="{path([iso(*a, -9), iso(*b, -9)], False)}" stroke="{T}" stroke-opacity="{.13 if i % 3 else .2}" stroke-width=".8" stroke-dasharray="1 5"/>')

    # The products: a line runs from the plate to each.
    products = [("fluxion", -104, 8, "#57e4c0", (-60, 8), 3), ("kairos", 34, -104, "#ffc474", (34, -60), 2), ("findfixprove", 106, 44, "#d8f24a", (60, 44), 1)]
    for _, x, y, c, start, _ in products:
        add(f'<path d="{path([iso(*start, -9), iso(x, y, -9)], False)}" stroke="{c}" stroke-width="2" stroke-opacity=".8" stroke-dasharray="7 6"/>')
    for x, y, to in ((-30, 60, (-30, 100)), (10, 60, (10, 116)), (60, -20, (112, -20)), (-60, -34, (-100, -34)), (-14, -60, (-14, -100))):
        add(f'<path d="{path([iso(x, y, -9), iso(*to, -9)], False)}" stroke="{T}" stroke-opacity=".5"/>')
        px, py = iso(*to, -9)
        add(f'<circle cx="{px:.1f}" cy="{py:.1f}" r="7" fill="{T}" fill-opacity=".16"/><circle cx="{px:.1f}" cy="{py:.1f}" r="3" fill="{T}"/>')

    # The plate the mark stands on, over a second one.
    shade = lambda dark, light: (lambda facing, right: mix(dark, light, .25 + .6 * right))
    add(solid(square(0, 0, 60), -30, -26, "#0f1f2a", "#2c6f70", shade("#0c1922", "#1f5458")))
    for x, y in ((-60, 60), (60, 60), (60, -60)):
        add(f'<path d="{path([iso(x, y, -26), iso(x, y, -9)], False)}" stroke="{T}" stroke-opacity=".55" stroke-dasharray="2 5"/>')
    add(solid(square(0, 0, 60), -9, -3, "url(#plate)", "#4fb9ad", shade("#12303a", "#2f8580")))
    for i in range(-4, 5):
        for a, b in (((i * 12, -56), (i * 12, 56)), ((-56, i * 12), (56, i * 12))):
            add(f'<path d="{path([iso(*a, -3), iso(*b, -3)], False)}" stroke="{T}" stroke-opacity=".12"/>')

    # The mark. Its shadow first, as light on the plate.
    k = .86
    place = lambda pts: [((x - 63) * k, (y - 60) * k) for x, y in pts]
    stem, bowl = place(outline(logo.STEM)), place(outline(logo.BOWL))
    r = logo.STOP[2] * k
    sx, sy = (logo.STOP[0] - 63) * k, (logo.STOP[1] - 60) * k
    dot = [(sx + r * math.cos(t / 20 * math.pi), sy + r * math.sin(t / 20 * math.pi)) for t in range(40)]
    add('<g filter="url(#glow)" opacity=".85">' + "".join(f'<path d="{path([iso(*p, -2) for p in s])}" fill="{c}"/>' for s, c in ((stem, T), (bowl, T), (dot, G))) + "</g>")
    teal = lambda facing, right: mix("#0d4d50", "#38a99d", .15 + .8 * right)
    gold = lambda facing, right: mix("#8a5216", "#eba750", .15 + .8 * right)
    for shape, top, face, edge, wall in sorted(((stem, 21, "url(#roof)", "#c9fff5", teal), (bowl, 21, "url(#roof)", "#c9fff5", teal), (dot, 11, G, "#ffe3b8", gold)),
                                               key=lambda s: min(x + y for x, y in s[0])):
        add(solid(shape, -3, top, face, edge, wall))

    # Product tiles, each a small stack.
    for name, x, y, c, _, layers in products:
        px, py = iso(x, y, -4)
        add(f'<ellipse cx="{px:.1f}" cy="{py:.1f}" rx="44" ry="26" fill="{c}" fill-opacity=".34" filter="url(#soft)"/>')
        for n in range(layers):
            z = -9 + n * 6
            add(solid(square(x, y, 9), z, z + 3.4, c if n == layers - 1 else mix(c, "#101923", .45), mix(c, "#ffffff", .5),
                      lambda facing, right, c=c: mix(mix(c, "#101923", .72), mix(c, "#101923", .3), right)))
        width = len(name) * 7.2
        add(label(name, px - width / 2, py + 48, c))
    add("</svg>")
    with open(os.path.join(logo.OUT, "site.svg"), "w") as f:
        f.write("".join(out))


main()
