"""Draw the four atlas chapter plates. Run by hand with Pillow + NumPy, not in CI."""

from math import cos, pi, sin
from pathlib import Path
from random import Random

import numpy as np
from PIL import Image, ImageDraw

OUT = Path(__file__).resolve().parents[1] / "static/all/plates"
OUT.mkdir(exist_ok=True)
S = 3
W, H = 840, 360
paper = "#f4ecd8"
orange = "#e95128"


def xy(x, y):
    return (round(x * S), round(y * S))


def line(points, c, w=1):
    draw.line(
        [xy(*p) for p in points], fill=c, width=max(1, round(w * S)), joint="curve"
    )


def poly(points, c):
    draw.polygon([xy(*p) for p in points], fill=c)


def box(x, y, w, h, c):
    draw.rectangle([xy(x, y), xy(x + w, y + h)], fill=c)


def disk(x, y, r, c):
    draw.ellipse([xy(x - r, y - r), xy(x + r, y + r)], fill=c)


def arc(x, y, r, a, b, c, w=1):
    draw.arc([xy(x - r, y - r), xy(x + r, y + r)], a, b, fill=c, width=round(S * w))


def hills(points, rough=1):
    xs = np.arange(W + 1)
    ys = np.interp(xs, *zip(*points))
    for pitch in [37, 15, 7, 3, 1]:
        ys += np.interp(
            xs,
            np.arange(0, W + pitch, pitch),
            [
                rng.uniform(-1, 1) * pitch**0.58 * rough
                for _ in range(0, W + pitch, pitch)
            ],
        )
    return list(zip(xs, ys))


def ridge(points, col, rough=1, hatch=0):
    edge = hills(points, rough)
    poly(edge + [(W, H), (0, H)], col)
    if hatch:
        for x, y in edge[::3]:
            n = rng.uniform(2, 32) * abs(hatch)
            line([(x, y + 2), (x + n / hatch, y + n + 2)], paper, 0.54)
    return edge


def pine(x, y, h, c):
    line([(x, y), (x, y - h)], c, max(0.65, h / 38))
    for i in range(1, 12):
        w = h * (0.006 * i + 0.026) * rng.uniform(0.76, 1.3)
        yy = y - h + h * i / 14
        poly(
            [
                (x, yy - 0.12 * h),
                (x - w, yy + h * 0.06),
                (x, yy),
                (x + w, yy + h * 0.045),
            ],
            c,
        )


def forest(edge, col, h):
    for x, y in edge[::2]:
        if rng.random() < 0.54:
            pine(x, y + 2, rng.uniform(0.13, 1) * h, col)


def flock(x, y):
    for a, b, r in [(0, 0, 6), (23, -9, 4), (11, 10, 3), (50, 4, 5), (36, 17, 3)]:
        line(
            [
                (x + a - r, y + b - r * 0.38),
                (x + a, y + b),
                (x + a + r, y + b - r * 0.6),
            ],
            ink,
            1.6,
        )


def sky(cx, cy, r):
    disk(cx, cy, r, orange)
    for i in range(16):
        y = cy + r - i * 2.6
        q = max(0, r * r - (cy - y) ** 2) ** 0.5
        line([(cx - q, y), (cx + q, y)], paper, 1.8 - i * 0.09)
    for x, y, span in [
        (238, 115, 60),
        (329, 86, 64),
        (635, 62, 81),
        (791, 113, 47),
        (438, 133, 90),
    ]:
        for i in range(6):
            l = rng.uniform(8, span)
            line([(x - l, y + 3 * i), (x + l * 0.6, y + 3 * i)], "#d7c9a8", 0.74)


def mast(x, y, h):
    a = h * 0.105
    for i in (-1, 1):
        line([(x + i * a, y), (x + i * 2, y - h * 0.78), (x, y - h)], ink, 2.4)
    for i in range(9):
        p = x + (a - (a - 2) * i / 9) * (-1) ** i
        q = x + (a - (a - 2) * (i + 1) / 9) * (-1) ** (i + 1)
        line([(p, y - h * i * 0.087), (q, y - h * (i + 1) * 0.087)], ink, 1.6)
    for i in [0.59, 0.76]:
        box(x - a * 0.82, y - i * h, 1.64 * a, 3, ink)
    for i in (-1, 1):
        line([(x, y - h * 0.7), (x + i * 0.33 * h, y + 12)], ink, 0.8)
    disk(x, y - h, 4.5, orange)
    for r in (11, 22, 35, 51, 70):
        for theta in [0, 180]:
            arc(x, y - h, r, theta - 47, theta + 47, ink, 1.6 if r < 40 else 1)


def signals():
    sky(495, 156, 94)
    flock(293, 128)
    ridge(
        [
            (0, 319),
            (215, 262),
            (337, 163),
            (417, 214),
            (565, 150),
            (640, 201),
            (819, 132),
        ],
        pale,
        1.35,
        1,
    )
    ridge(
        [(0, 311), (270, 247), (407, 198), (565, 241), (690, 181), (855, 200)],
        medium,
        1,
        -1,
    )
    ridge(
        [
            (0, 364),
            (290, 292),
            (374, 254),
            (483, 268),
            (577, 225),
            (670, 247),
            (840, 194),
        ],
        deep,
        0.9,
    )
    mast(391, 276, 92)
    edge = ridge(
        [
            (0, 382),
            (310, 338),
            (465, 303),
            (574, 264),
            (615, 220),
            (707, 215),
            (840, 276),
        ],
        ink,
        0.83,
    )
    forest(edge, ink, 24)
    mast(660, 223, 144)
    box(611, 203, 31, 18, paper)
    box(616, 206, 7, 13, ink)
    box(630, 207, 7, 7, orange)
    poly([(605, 204), (615, 195), (639, 195), (647, 204)], orange)
    for i in range(4):
        line(
            [(614, 223 + i * 3), (594 - i * 5, 239 + i * 4), (485 - i * 5, 317)],
            medium,
            0.7,
        )
    for i in range(48):
        x = 735 + rng.random() * 112
        pine(x, 305, rng.uniform(21, 75) + (x - 738) * 0.85, ink)
    for x in [261, 275, 282, 319, 333, 348]:
        pine(x, 364, rng.uniform(24, 60), ink)


def port():
    sky(557, 131, 92)
    flock(387, 98)
    ridge(
        [
            (0, 277),
            (280, 161),
            (338, 192),
            (435, 147),
            (580, 232),
            (720, 145),
            (840, 153),
        ],
        pale,
        1.2,
        -1,
    )
    ridge(
        [(0, 251), (255, 189), (342, 209), (373, 222), (740, 219), (873, 159)],
        medium,
        1,
    )
    box(0, 215, W, 155, deep)
    for _ in range(650):
        x = rng.uniform(110, W)
        y = rng.uniform(216, H)
        c = (
            rng.choice([orange, paper])
            if abs(x - 555) < rng.uniform(2, 82)
            else rng.choice([medium, pale])
        )
        line([(x, y), (x + rng.uniform(1, 45), y)], c, rng.uniform(0.3, 1.45))
    for x, y, h in [(410, 238, 40), (459, 229, 27), (344, 260, 61)]:
        poly([(x, y), (x + h * 0.66, y), (x + h * 0.56, y + 4), (x + 4, y + 4)], ink)
        poly([(x + 2, y - 3), (x + 0.44 * h, y - h), (x + 0.44 * h, y - 3)], paper)
        poly(
            [
                (x + 0.49 * h, y - h * 0.78),
                (x + 0.66 * h, y - 3),
                (x + 0.49 * h, y - 3),
            ],
            orange,
        )
    ridge(
        [(0, 402), (390, 364), (543, 312), (631, 213), (718, 209), (871, 149)],
        ink,
        1.3,
        -0.78,
    )
    x = 669
    poly([(x - 26, 222), (x - 13, 101), (x + 13, 101), (x + 26, 222)], paper)
    poly([(x + 4, 101), (x + 13, 101), (x + 26, 222), (x + 11, 222)], pale)
    for i in range(2):
        w = 15 + i * 4
        y = 121 + i * 43
        poly([(x - w, y), (x + w, y), (x + w + 2, y + 20), (x - w - 2, y + 20)], orange)
    box(x - 16, 74, 32, 26, ink)
    box(x - 11, 80, 21, 14, orange)
    box(x - 6, 82, 8, 10, paper)
    poly([(x - 22, 75), (x, 58), (x + 22, 75)], ink)
    line([(x, 61), (x, 44)], ink, 2)
    box(x - 22, 98, 44, 4, ink)
    box(x - 5, 197, 10, 25, ink)
    for i in range(13):
        pine(rng.randrange(750, 845), 218, rng.uniform(45, 132), ink)


def sound():
    sky(591, 136, 93)
    flock(331, 116)
    for j in range(47):
        path = []
        for x in range(1, W + 2, 2):
            a = x - j * 3.6
            y = (
                184
                + 4 * j
                + (50 + 28 * cos(j / 12)) * sin(a * 0.027) * sin(x * 0.012 + j * 0.03)
                + 22 * cos(x * 0.015 + j * 0.07)
            )
            path.append((x, y))
        poly(path + [(W, H), (0, H)], paper)
        line(path, ink if j > 21 else deep, 1 + j * 0.029)
    for i in range(103):
        a = i / 102
        h = (sin(a * 7 * pi) ** 2 * 58 + sin(a * 37 * pi) ** 2 * 15 + 5) * sin(
            a * pi
        ) ** 2
        x = 421 + 3.36 * i
        line([(x, 118 - h), (x, 118 + h)], ink, 1.72)


def systems():
    sky(466, 158, 89)
    flock(293, 99)
    for i in range(6):
        y = 195 + i * 31
        pts = [
            (x, y + 21 * sin(x * 0.018 + i * 0.32) + 39 * cos(0.009 * x + i * 0.1))
            for x in range(0, 860, 8)
        ]
        ridge(
            pts, [pale, medium, deep, ink, orange, ink][i], 0.37, [0, 1, -1, 0, 1, 0][i]
        )
    for j in range(3):
        x = 506 + j * 84
        y = 195 - 38 * j
        for k in range(3):
            t = y - 26 * k
            poly([(x - 54, t), (x, t + 27), (x + 54, t), (x, t - 27)], paper)
            for a in range(-50, 51, 6):
                z = 25 - abs(a) / 2
                line([(x + a, t - z), (x + a, t + z)], medium, 0.7)
            for sign, col in [(-1, ink), (1, deep)]:
                poly(
                    [
                        (x, t + 27),
                        (x + sign * 54, t),
                        (x + sign * 54, t + 17),
                        (x, t + 44),
                    ],
                    col,
                )
            for a in range(4):
                disk(x + 7 + a * 6, t + 32 - a * 3, 1.4, orange if a == 1 else paper)


for i, (scene, colors) in enumerate(
    [
        (signals, ["#142e38", "#275265", "#74949a", "#b9c7bb"]),
        (port, ["#142e38", "#285865", "#6e9995", "#b5cab4"]),
        (sound, ["#432d42", "#854054", "#c87653", "#e8b589"]),
        (systems, ["#213238", "#42655c", "#88a28b", "#cbca97"]),
    ]
):
    ink, deep, medium, pale = colors
    rng = Random(312 + i)
    im = Image.new("RGB", (W * S, H * S), paper)
    draw = ImageDraw.Draw(im)
    scene()
    width, height = 1260, 540
    tex = np.asarray(im.resize((width, height), Image.Resampling.LANCZOS), dtype=float)
    rand = np.random.default_rng(i)
    tex += rand.normal(0, 3, (height, width, 1))
    # The panel's background colour shows through at the left edge.
    blend = np.clip((np.arange(width) / 1.5 - 30) / 198, 0, 1)[None, :, None]
    tex = tex * blend + [244, 236, 216] * (1 - blend)
    Image.fromarray(np.clip(tex, 0, 255).astype("uint8")).save(
        OUT / (scene.__name__ + ".webp"), quality=74, method=6
    )
