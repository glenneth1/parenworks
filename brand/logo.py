#!/usr/bin/env python3
"""Draw the Paren.Works mark, wordmarks and icons as plain SVG paths.

Two parentheses make a P, and the full stop is the one in the name.
Needs fonttools and brotli. Writes to static/brand/.
"""
import os

from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
from fontTools.ttLib import TTFont
from fontTools.varLib.instancer import instantiateVariableFont

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "..", "static", "brand")
DARK = {"paren": "#55c5b7", "stop": "#ffc474", "text": "#f7f9fa"}
LIGHT = {"paren": "#087f78", "stop": "#e08a1e", "text": "#101923"}
NAVY = "#101923"


def paren(x, top, bottom, reach, weight, side):
    """A parenthesis with flat ends and a heavier middle. SIDE is -1 for '(' and 1 for ')'."""
    h, end, half = bottom - top, weight * .34, weight / 2
    a, b = top + h * .26, bottom - h * .26
    c, d = top + h * .24, bottom - h * .24
    outer, inner = x + side * (reach + half) * 1.18, x + side * (reach - half) * 1.18
    p = lambda *v: " ".join(f"{n:.2f}".rstrip("0").rstrip(".") for n in v)
    return (f"M{p(x - side * end, top)}L{p(x + side * end, top)}"
            f"C{p(outer, a, outer, b, x + side * end, bottom)}L{p(x - side * end, bottom)}"
            f"C{p(inner, d, inner, c, x - side * end, top)}Z")


# On a 120 unit square.
STEM = paren(48, 12, 108, 19, 17, -1)
BOWL = paren(61, 12, 71, 25, 17, 1)
STOP = (84, 97, 11)


def mark(c):
    return (f'<path fill="{c["paren"]}" d="{STEM}{BOWL}"/>'
            f'<circle cx="{STOP[0]}" cy="{STOP[1]}" r="{STOP[2]}" fill="{c["stop"]}"/>')


def lettering(size):
    """'Paren.Works' in Manrope as paths: (before the stop, the stop, after it, width)."""
    font = instantiateVariableFont(TTFont(os.path.join(HERE, "..", "static", "fonts", "manrope.woff2")), {"wght": 680})
    glyphs, cmap, scale = font.getGlyphSet(), font.getBestCmap(), size / font["head"].unitsPerEm
    x, parts = 0, {"text": "", "stop": ""}
    for ch in "Paren.Works":
        name = cmap[ord(ch)]
        pen = SVGPathPen(glyphs, ntos=lambda n: f"{n:.1f}".rstrip("0").rstrip("."))
        glyphs[name].draw(TransformPen(pen, (scale, 0, 0, -scale, x, 0)))
        parts["stop" if ch == "." else "text"] += pen.getCommands()
        x += glyphs[name].width * scale - size * .032
    return parts, x


def save(name, w, h, body, label="Paren.Works"):
    with open(os.path.join(OUT, name), "w") as f:
        f.write(f'<svg xmlns="http://www.w3.org/2000/svg" width="{w:g}" height="{h:g}" viewBox="0 0 {w:g} {h:g}" '
                f'role="img" aria-label="{label}"><title>{label}</title>{body}</svg>\n')


def main():
    os.makedirs(OUT, exist_ok=True)
    parts, width = lettering(62)
    for name, c in (("dark", DARK), ("light", LIGHT)):
        save("mark.svg" if name == "dark" else "mark-light.svg", 120, 120, mark(c))
        save(f"wordmark-{name}.svg", round(112 + width), 120,
             mark(c) + f'<g transform="translate(112 81)"><path fill="{c["text"]}" d="{parts["text"]}"/>'
                       f'<path fill="{c["stop"]}" d="{parts["stop"]}"/></g>')
    for name, ink in (("black", "#000000"), ("white", "#ffffff")):
        save(f"mark-{name}.svg", 120, 120, mark({"paren": ink, "stop": ink}))
    save("icon.svg", 120, 120, f'<rect width="120" height="120" rx="27" fill="{NAVY}"/>'
         f'<g transform="translate(16.5 16) scale(.73)">{mark(DARK)}</g>')


if __name__ == "__main__":
    main()
