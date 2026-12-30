"""Generate the placeholder sprite sheets and the stage 1 backdrop.

Drawn at 1x on whole pixels, read by src/Render/Sprites.elm:

    public/sprites/hero.png     16 x 24 cells: down, down step, up, up step, left,
                                left step, right, right step; rows: normal, white
                                flash, goo 1 to 4, then knocked out and cheer.
    public/sprites/aliens.png   24 x 24 cells: drone, walker, carrier rows (two
                                frames, warning, white), a blank row, then items:
                                bottle, bubble with J, J; then the turret pod
                                and the trolley rows, the mimic (bin, twitch, eye
                                open, white, eye wide) and the pupil.
    public/sprites/street1.png  each stage (content/stage1.json, stage2.json, ...), 192 px
                                wide; stage 2 is tinted for sunset.
    public/sprites/boss.png     the train.
    home.png, room.png and ending.png come from ending.py.
    art/gen/preview.png         the sheets at 4x, to check by eye.

Rules from the Art style doc: the street is muted and mid-bright, so the three
reserved colours stand out (alien bullets pink, goo and his shots acid green,
bottles cyan; nothing else uses them). Upright things get an outline and a
shadow; anything he can walk over is drawn flat.

Run from the repo root:  nix develop -c python art/gen/sprites.py
"""

import json
import random
from pathlib import Path

from PIL import Image

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / 'public' / 'sprites'


def rgb(h):
    h = h.lstrip('#')
    return tuple(int(h[i:i + 2], 16) for i in (0, 2, 4)) + (255,)


# ---------------------------------------------------------------- palette
INK = rgb('#1a1626')
WHITE = rgb('#ffffff')
GOO = [rgb('#4e8a1e'), rgb('#7cc22c'), rgb('#a6f23c'), rgb('#e2ff9c')]
CYAN = [rgb('#16607a'), rgb('#3fd9ff'), rgb('#bff4ff')]
SKIN = [rgb('#b86e50'), rgb('#e8a47c'), rgb('#f6c8a0')]
HAIR_DARK = [rgb('#1e1820'), rgb('#3a2c2a'), rgb('#5a443a')]
HAIR_BLONDE = [rgb('#a07830'), rgb('#e0b850'), rgb('#f8e09a')]
TOP = [rgb('#a8301e'), rgb('#e8553a'), rgb('#ff8a5c')]
SHORTS = [rgb('#1c2440'), rgb('#2e3c66'), rgb('#46588c')]
SHOE = [rgb('#7a7a8a'), rgb('#d8dae4'), rgb('#e8553a')]
VIOLET = [rgb('#3c2470'), rgb('#6a44b0'), rgb('#9a74e0'), rgb('#cdb4ff')]
PLUM = [rgb('#3a1c48'), rgb('#6a3478'), rgb('#9a5aa8'), rgb('#c890d0')]
SILVER = [rgb('#4a4e60'), rgb('#8a90a4'), rgb('#c4c8d6'), rgb('#eef0f6')]
EYE_WARN = rgb('#ffd23c')

# the street: muted, mid-bright
ASPHALT = [rgb('#3e424c'), rgb('#4a4e58'), rgb('#545864')]
SLAB = [rgb('#6e6c68'), rgb('#86847e'), rgb('#96948c')]
KERB = rgb('#a4a29a')
GRASS = [rgb('#3e5a36'), rgb('#4c6a3e'), rgb('#5a7a46'), rgb('#6a8a50')]
HEDGE = [rgb('#24402e'), rgb('#30553a'), rgb('#3e6a44'), rgb('#52804e')]
DASH = rgb('#b8b4a0')
WALL = [rgb('#8a7c66'), rgb('#b4a488'), rgb('#ccbc9e')]
ROOF = [rgb('#2c303c'), rgb('#3c4250'), rgb('#4e5666')]
BRICK = [rgb('#5a2e2a'), rgb('#7e4236'), rgb('#9a5a46')]
GLASS = [rgb('#3a4e66'), rgb('#5a7896'), rgb('#9ab4c8')]
CAR_COLOURS = ['#7a3a3a', '#3a5a7a', '#6a6a72', '#2e3a32', '#8a7442', '#4a3a5a']
RUBBER = [rgb('#4e3430'), rgb('#5a3a36'), rgb('#6e4840')]
PATH = [rgb('#8a8070'), rgb('#9e9482')]
WOOD = [rgb('#4a3020'), rgb('#7a5434'), rgb('#9a7048')]
METAL = [rgb('#2a2e38'), rgb('#4a5060'), rgb('#7a8294')]
BALLAST = [rgb('#4a4440'), rgb('#5c5650'), rgb('#6e6860')]
RAIL = rgb('#9a9aa6')
SLEEPER = rgb('#3a2e28')
YELLOW = rgb('#c8a838')
CLEAR = (0, 0, 0, 0)


def shade(c, k):
    return tuple(max(0, min(255, int(v * k))) for v in c[:3]) + (255,)


class Canvas:
    def __init__(self, w, h, bg=CLEAR):
        self.img = Image.new('RGBA', (w, h), bg)
        self.px = self.img.load()
        self.w, self.h = w, h

    def put(self, x, y, c):
        if 0 <= x < self.w and 0 <= y < self.h:
            self.px[x, y] = c

    def get(self, x, y):
        if 0 <= x < self.w and 0 <= y < self.h:
            return self.px[x, y]
        return CLEAR

    def rect(self, x, y, w, h, c):
        for j in range(y, y + h):
            for i in range(x, x + w):
                self.put(i, j, c)

    def ellipse(self, cx, cy, rx, ry, c):
        for j in range(int(cy - ry) - 1, int(cy + ry) + 2):
            for i in range(int(cx - rx) - 1, int(cx + rx) + 2):
                if ((i + 0.5 - cx) / rx) ** 2 + ((j + 0.5 - cy) / ry) ** 2 <= 1:
                    self.put(i, j, c)


def outline(cv, x0, y0, w, h, colour=INK):
    """A dark outline round everything painted inside the cell."""
    painted = {(x, y) for y in range(y0, y0 + h) for x in range(x0, x0 + w) if cv.get(x, y)[3] > 0}
    for (x, y) in list(painted):
        for dx, dy in ((1, 0), (-1, 0), (0, 1), (0, -1)):
            p = (x + dx, y + dy)
            if p not in painted and x0 <= p[0] < x0 + w and y0 <= p[1] < y0 + h:
                cv.put(p[0], p[1], colour)


def silhouette(cv, x0, y0, w, h):
    return {(x, y) for y in range(y0, y0 + h) for x in range(x0, x0 + w) if cv.get(x, y)[3] > 0}


# ---------------------------------------------------------------- him
def person(cv, ox, oy, facing, step, hair=HAIR_DARK, top=TOP, arms_up=False):
    """16 x 24. facing: down, up, left, right. Feet at row 23."""
    side = facing in ('left', 'right')
    flip = facing == 'left'

    def P(x, y, c):
        cv.put(ox + (15 - x if flip else x), oy + y, c)

    def R(x, y, w, h, c):
        for j in range(y, y + h):
            for i in range(x, x + w):
                P(i, j, c)

    if not side:
        # legs and shoes
        left_up = step == 1
        R(5, 19, 2, 3 - (1 if left_up else 0), SKIN[1])
        R(9, 19, 2, 3, SKIN[1])
        R(4, 22 - (1 if left_up else 0), 3, 2, SHOE[1])
        R(9, 22, 3, 2, SHOE[1])
        P(4, 23 - (1 if left_up else 0), SHOE[2])
        P(11, 23, SHOE[2])
        # shorts
        R(5, 16, 6, 3, SHORTS[1])
        R(5, 16, 6, 1, SHORTS[2])
        P(7, 18, CLEAR)
        P(8, 18, CLEAR)
        # torso
        R(4, 9, 8, 7, top[1])
        R(4, 9, 2, 7, top[2] if facing == 'down' else top[1])
        R(10, 9, 2, 7, top[0])
        R(6, 9, 4, 1, top[2])
        # arms
        if arms_up:
            R(2, 4, 2, 6, SKIN[1])
            R(12, 4, 2, 6, SKIN[1])
            R(2, 8, 2, 2, top[1])
            R(12, 8, 2, 2, top[1])
        else:
            swing = 1 if step == 1 else 0
            R(3, 9, 1, 2, top[1])
            R(12, 9, 1, 2, top[0])
            R(3, 11, 1, 3 + swing, SKIN[1])
            R(12, 11, 1, 3 - swing, SKIN[0])
        # neck and head
        R(7, 8, 2, 1, SKIN[0])
        R(5, 2, 6, 6, SKIN[1])
        R(5, 2, 2, 2, SKIN[2])
        R(4, 0, 8, 2, hair[1])
        R(5, 0, 4, 1, hair[2])
        if facing == 'down':
            R(4, 2, 1, 3, hair[1])
            R(11, 2, 1, 3, hair[0])
            R(5, 2, 6, 1, hair[1])
            P(6, 4, INK)
            P(9, 4, INK)
            P(7, 6, SKIN[0])
            P(8, 6, SKIN[0])
        else:
            R(4, 2, 8, 5, hair[1])
            R(4, 2, 2, 3, hair[2])
            R(10, 2, 2, 5, hair[0])
            R(5, 7, 6, 1, SKIN[0])
    else:
        # side view, facing right
        a, b = (1, 0) if step == 1 else (0, 1)
        R(6 - a, 19, 2, 3, SKIN[0])
        R(8 + a, 19, 2, 3, SKIN[1])
        R(5 - a, 22, 3, 2, SHOE[0])
        R(8 + a, 22, 4, 2, SHOE[1])
        P(11 + a, 23, SHOE[2])
        R(5, 16, 6, 3, SHORTS[1])
        R(5, 16, 6, 1, SHORTS[2])
        R(5, 9, 6, 7, top[1])
        R(9, 9, 2, 7, top[2])
        R(5, 9, 1, 7, top[0])
        R(7, 10, 2, 2, top[0])
        R(7 + b, 12, 2, 3, SKIN[1])
        R(7, 8, 2, 1, SKIN[0])
        R(6, 2, 5, 6, SKIN[1])
        R(9, 3, 2, 2, SKIN[2])
        R(5, 0, 6, 2, hair[1])
        R(5, 2, 2, 5, hair[1])
        R(6, 0, 3, 1, hair[2])
        P(9, 4, INK)
        P(11, 5, SKIN[1])


def goo_overlay(cv, ox, oy, sil, stage, seed):
    rnd = random.Random(seed)
    top_row = {1: 21, 2: 15, 3: 9, 4: 0}[stage]
    for (x, y) in sil:
        lx, ly = x - ox, y - oy
        edge = top_row + (rnd.random() < 0.35)
        cover = ly >= edge
        if stage == 2 and 10 <= ly <= 14 and lx >= 11:
            cover = True  # one arm dripping
        if stage == 1 and ly >= 21 and rnd.random() < 0.4:
            cover = False
        if stage == 4 and cv.get(x, y) == INK and ly == 4:
            cover = False  # only his eyes showing
        if cover:
            c = GOO[2]
            if ly == edge or rnd.random() < 0.12:
                c = GOO[3]
            elif lx >= 10 or ly >= 22:
                c = GOO[1]
            if stage >= 3 and rnd.random() < 0.08:
                c = GOO[3]
            cv.put(x, y, c)
    # drips below the goo line
    for (x, y) in sil:
        ly = y - oy
        if ly == top_row - 1 and rnd.random() < 0.25 and stage > 1:
            cv.put(x, y, GOO[1])


def hero_sheet():
    cv = Canvas(16 * 8, 24 * 7)
    frames = [('down', 0), ('down', 1), ('up', 0), ('up', 1), ('left', 0), ('left', 1), ('right', 0), ('right', 1)]
    for col, (facing, step) in enumerate(frames):
        ox = col * 16
        for row in range(6):
            oy = row * 24
            person(cv, ox, oy, facing, step)
            outline(cv, ox, oy, 16, 24)
            sil = silhouette(cv, ox, oy, 16, 24)
            if row == 1:
                for (x, y) in sil:
                    cv.put(x, y, WHITE)
            elif row >= 2:
                # an overlay holds only goo pixels
                inner = {(x, y) for (x, y) in sil if cv.get(x, y) != INK or (y - oy) == 4}
                base = {p: cv.get(*p) for p in sil}
                goo_overlay(cv, ox, oy, inner, row - 1, col * 10 + row)
                for p in sil:
                    if cv.get(*p) == base[p]:
                        cv.put(p[0], p[1], CLEAR)
    # knocked out: slumped, goo everywhere, crossed eyes
    ox, oy = 0, 6 * 24
    tmp = Canvas(16, 24)
    person(tmp, 0, 0, 'down', 0)
    for y in range(24):
        for x in range(16):
            c = tmp.get(x, y)
            if c[3] and y < 20:
                cv.put(ox + x, oy + y + 4, c)
    for (x, y) in [(6, 8), (9, 8)]:
        cv.put(ox + x, oy + y, INK)
        cv.put(ox + x - 1, oy + y - 1, INK)
        cv.put(ox + x + 1, oy + y + 1, INK)
    sil = silhouette(cv, ox, oy, 16, 24)
    goo_overlay(cv, ox, oy, {p for p in sil if p[1] - oy > 14}, 2, 99)
    outline(cv, ox, oy, 16, 24)
    # cheer
    person(cv, 16, oy, 'down', 0, arms_up=True)
    outline(cv, 16, oy, 16, 24)
    return cv


# ---------------------------------------------------------------- aliens
def drone(cv, ox, oy, frame, warn):
    cx = ox + 12
    cv.ellipse(cx, oy + 13, 8, 6, VIOLET[1])
    cv.rect(cx - 8, oy + 13, 16, 3, CLEAR)
    cv.ellipse(cx - 2, oy + 10, 4, 2.5, VIOLET[2])
    cv.put(cx - 4, oy + 9, VIOLET[3])
    cv.rect(cx - 9, oy + 13, 18, 2, VIOLET[0])
    cv.rect(cx - 7, oy + 15, 14, 1, shade(VIOLET[0], 0.8))
    # antenna
    cv.put(cx, oy + 6, VIOLET[2])
    cv.put(cx, oy + 5, VIOLET[3] if frame == 0 else EYE_WARN)
    # one eye
    r = 3.2 if warn else 2.4
    cv.ellipse(cx, oy + 11.5, r, r * 0.9, WHITE)
    cv.rect(cx - (1 if warn else 0), oy + 11 - (1 if warn else 0), 2 if warn else 1, 2 if warn else 1, INK)
    if warn:
        cv.put(cx - 3, oy + 8, EYE_WARN)
        cv.put(cx + 3, oy + 8, EYE_WARN)
    # underside glow
    cv.rect(cx - 3, oy + 16 + frame, 6, 1, VIOLET[3])


def walker(cv, ox, oy, frame, warn):
    cx = ox + 12
    lean = -2 if warn else 0
    # three thin legs
    feet = [(cx - 6, 22), (cx, 23), (cx + 6, 22)] if frame == 0 else [(cx - 5, 23), (cx + 1, 22), (cx + 5, 23)]
    for fx, fy in feet:
        for t in range(6):
            x = round(cx + (fx - cx) * t / 5)
            cv.put(x, oy + 16 + t + (fy - 22) * (t // 5), PLUM[0])
    cv.ellipse(cx, oy + 12 + lean, 7, 5.5, PLUM[1])
    cv.ellipse(cx - 2, oy + 10 + lean, 4, 2.5, PLUM[2])
    cv.put(cx - 4, oy + 9 + lean, PLUM[3])
    cv.rect(cx - 6, oy + 15 + lean, 12, 1, PLUM[0])
    cv.put(cx + 5, oy + 8 + lean, PLUM[1])
    cv.put(cx - 6, oy + 9 + lean, PLUM[1])
    r = 3 if warn else 2.2
    cv.ellipse(cx + 1, oy + 11 + lean, r, r, WHITE)
    cv.rect(cx + 1, oy + 11 + lean - (1 if warn else 0), 1, 1 + (1 if warn else 0), INK)
    if warn:
        cv.put(cx + 5, oy + 7 + lean, EYE_WARN)


def carrier(cv, ox, oy, frame):
    cx = ox + 12
    cv.ellipse(cx, oy + 8, 4.5, 3.5, VIOLET[2])
    cv.put(cx - 2, oy + 6, VIOLET[3])
    cv.ellipse(cx, oy + 11, 11, 3.5, SILVER[1])
    cv.rect(cx - 10, oy + 10, 20, 1, SILVER[3])
    cv.rect(cx - 9, oy + 13, 18, 1, SILVER[0])
    for k, x in enumerate(range(cx - 8, cx + 9, 4)):
        cv.put(x, oy + 12, EYE_WARN if (k + frame) % 2 == 0 else SILVER[2])
    # the bottle hanging in its beam
    for j in range(15, 22):
        for i in range(cx - 3, cx + 4):
            cv.put(i, oy + j, (230, 240, 255, 70))
    bottle(cv, cx - 2, oy + 16, small=True)


def turret(cv, ox, oy, frame, warn):
    """A pod that lands and stays put: a squat dome on stubby legs, eyes all round."""
    cx = ox + 12
    for fx in (cx - 7, cx + 6):
        cv.rect(fx, oy + 17, 2, 4, SILVER[0])
        cv.rect(fx - 1, oy + 20, 4, 1, SILVER[1])
    cv.ellipse(cx, oy + 15, 9, 4, SILVER[1])
    cv.ellipse(cx, oy + 14, 8, 2.5, SILVER[2])
    cv.ellipse(cx, oy + 11, 6.5, 6, PLUM[1])
    cv.ellipse(cx - 2, oy + 9, 3, 2.5, PLUM[2])
    cv.put(cx - 3, oy + 8, PLUM[3])
    for k, dx in enumerate((-6, -2, 2, 6)):
        lit = warn or (k + frame) % 2 == 0
        cv.put(cx + dx, oy + 15, EYE_WARN if lit else SILVER[0])
    if warn:
        cv.ellipse(cx, oy + 10, 2.5, 2.5, WHITE)
        cv.put(cx, oy + 10, INK)
        cv.put(cx, oy + 5, EYE_WARN)
    else:
        cv.rect(cx - 1, oy + 10, 3, 1, WHITE)


def trolley(cv, ox, oy, frame):
    """A shopping trolley from above, rolling: a wire basket and a red handle."""
    x0, y0 = ox + 6, oy + 7
    cv.rect(x0, y0, 12, 10, METAL[1])
    for i in range(x0 + 1, x0 + 11):
        for j in range(y0 + 1, y0 + 9):
            cv.put(i, j, METAL[2] if (i + j) % 2 == 0 else SILVER[1])
    cv.rect(x0, y0, 12, 1, SILVER[3])
    cv.rect(x0 - 1, y0 + 2, 1, 6, rgb('#c83a2a'))
    cv.put(x0 - 1, y0 + 1, METAL[0])
    cv.put(x0 - 1, y0 + 8, METAL[0])
    for wx in (x0 + 1, x0 + 10):
        for wy in (y0 - 1, y0 + 10):
            cv.put(wx + (frame if wy > y0 else 0), wy, INK)


BIN = [rgb('#1e3a2c'), rgb('#2e4a3a'), rgb('#4a6a56')]


def mimic(cv, ox, oy, frame):
    """A wheelie bin with a secret. 0 bin, 1 twitch, 2 eye open, 4 eye wide."""
    dx = 1 if frame == 1 else 0
    x, y, w, h = ox + 7 + dx, oy + 6, 10, 12
    for j in range(y + h, y + h + 2):
        for i in range(x + 2, x + w + 2):
            cv.put(i, j, (0, 0, 0, 70))
    cv.rect(x, y, w, h, BIN[1])
    cv.rect(x, y, w, 1, BIN[2])
    cv.rect(x + 1, y + 1, w - 2, 3, shade(BIN[1], 1.25))
    cv.rect(x, y + h - 1, w, 1, BIN[0])
    if frame >= 2:
        wide = frame == 4
        r = 3 if wide else 2.2
        cv.ellipse(x + w / 2, y + 7.5, r, r, WHITE)
        cv.rect(x + w // 2 - (1 if wide else 0), y + 7 - (1 if wide else 0), 2 if wide else 1, 2 if wide else 1, INK)
        cv.rect(x + 1, y - 1, w - 2, 1, BIN[2])
        if wide:
            cv.put(x + 1, y + 4, EYE_WARN)
            cv.put(x + w - 2, y + 4, EYE_WARN)
    outline(cv, ox, oy, 24, 24)


def pupil(cv, ox, oy, frame, warn):
    """A small one-eyed alien pupil with a school jumper."""
    cx = ox + 12
    bob = frame
    cv.rect(cx - 4, oy + 15 + bob, 8, 5, rgb('#2e3c66'))
    cv.rect(cx - 1, oy + 15 + bob, 2, 3, rgb('#c8a038'))
    cv.ellipse(cx, oy + 11 + bob, 5, 4.5, VIOLET[2])
    cv.ellipse(cx - 1.5, oy + 9 + bob, 2, 1.5, VIOLET[3])
    r = 2.6 if warn else 1.8
    cv.ellipse(cx, oy + 11 + bob, r, r, WHITE)
    cv.put(cx, oy + 11 + bob, INK)
    if warn:
        cv.rect(cx + 5, oy + 5, 2, 9, VIOLET[2])
        cv.rect(cx + 5, oy + 4, 2, 2, WHITE)


def bottle(cv, x, y, small=False):
    if small:
        cv.rect(x + 1, y, 2, 1, WHITE)
        cv.rect(x, y + 1, 4, 5, CYAN[1])
        cv.put(x, y + 2, CYAN[2])
        return
    cv.rect(x + 2, y, 4, 2, WHITE)
    cv.rect(x + 2, y + 2, 4, 1, CYAN[0])
    cv.rect(x + 1, y + 3, 6, 9, CYAN[1])
    cv.rect(x + 1, y + 3, 1, 9, CYAN[2])
    cv.rect(x + 2, y + 4, 1, 3, WHITE)
    cv.rect(x + 1, y + 7, 6, 2, CYAN[2])
    cv.rect(x + 6, y + 3, 1, 9, CYAN[0])


def kid(cv, ox, oy, wave=False):
    """J: blonde, about half his height, 10 x 15."""
    c = Canvas(16, 24)
    person(c, 0, 0, 'down', 0, hair=HAIR_BLONDE, top=[rgb('#2a5a9a'), rgb('#3a7ac8'), rgb('#6aa4e8')], arms_up=wave)
    small = c.img.resize((10, 15), Image.NEAREST)
    cv.img.alpha_composite(small, (ox, oy))
    cv.px = cv.img.load()


def aliens_sheet():
    cv = Canvas(24 * 5, 24 * 9)
    for col in range(4):
        ox = col * 24
        drone(cv, ox, 0, col % 2, col == 2)
        walker(cv, ox, 24, col % 2, col == 2)
        carrier(cv, ox, 48, col % 2)
        for row in range(3):
            outline(cv, ox, row * 24, 24, 24)
            if col == 3:
                for (x, y) in silhouette(cv, ox, row * 24, 24, 24):
                    cv.put(x, y, WHITE)
    # items
    bottle(cv, 8, 4 * 24 + 6)
    outline(cv, 0, 4 * 24, 24, 24, rgb('#0c2a3a'))
    bx, by = 24, 4 * 24
    kid(cv, bx + 7, by + 5)
    outline(cv, bx + 4, by + 2, 16, 20)
    for j in range(24):
        for i in range(24):
            d = ((i + 0.5 - 12) ** 2 + (j + 0.5 - 12) ** 2) ** 0.5
            if 10 <= d < 11.2:
                cv.put(bx + i, by + j, GOO[2])
            elif d < 10 and cv.get(bx + i, by + j)[3] == 0:
                cv.put(bx + i, by + j, (166, 242, 60, 60))
    for col in range(4):
        ox = col * 24
        turret(cv, ox, 5 * 24, col % 2, col == 2)
        trolley(cv, ox, 6 * 24, col % 2)
        for row in (5, 6):
            outline(cv, ox, row * 24, 24, 24)
            if col == 3:
                for (x, y) in silhouette(cv, ox, row * 24, 24, 24):
                    cv.put(x, y, WHITE)
    for col in range(5):
        ox = col * 24
        if col == 3:
            mimic(cv, ox, 7 * 24, 2)
            pupil(cv, ox, 8 * 24, 0, False)
            for row in (7, 8):
                for (x, y) in silhouette(cv, ox, row * 24, 24, 24):
                    cv.put(x, y, WHITE)
        else:
            mimic(cv, ox, 7 * 24, col)
            if col < 3:
                pupil(cv, ox, 8 * 24, col % 2, col == 2)
                outline(cv, ox, 8 * 24, 24, 24)
    cv.put(bx + 7, by + 5, GOO[3])
    cv.put(bx + 6, by + 6, GOO[3])
    kid(cv, 48 + 7, 4 * 24 + 6, wave=True)
    outline(cv, 48, 4 * 24, 24, 24)
    return cv


# ---------------------------------------------------------------- the train
TRAIN = [rgb("#1e4a36"), rgb("#2e6e4c"), rgb("#4a9068"), rgb("#7ab894")]
TRAIN_BAND = rgb("#d8c050")


def carriage(cv, ox, oy, doors_open, engine):
    """64 x 32, the body on rows 4 to 27, the front of the engine facing right."""
    top, h = oy + 4, 24
    cv.rect(ox, top, 64, h, TRAIN[1])
    cv.rect(ox, top, 64, 3, TRAIN[2])
    cv.rect(ox, top + 1, 64, 1, TRAIN[3])
    cv.rect(ox, top + h - 4, 64, 4, TRAIN[0])
    cv.rect(ox, top + 14, 64, 2, TRAIN_BAND)
    for wx in range(ox + 4, ox + 60, 12):
        cv.rect(wx, top + 5, 8, 7, GLASS[1])
        cv.put(wx + 1, top + 6, GLASS[2])
    # alien passengers peering out
    for k, wx in enumerate(range(ox + 4, ox + 60, 12)):
        if (k + (1 if engine else 0)) % 2 == 0:
            cv.ellipse(wx + 4, top + 9, 2.5, 2.5, VIOLET[1])
            cv.put(wx + 4, top + 9, WHITE)
    if engine:
        cv.rect(ox + 52, top, 12, h, TRAIN[1])
        cv.rect(ox + 54, top + 4, 9, 9, GLASS[0])
        cv.ellipse(ox + 58, top + 8, 3.5, 3.5, WHITE)
        cv.rect(ox + 58, top + 7, 2, 2, INK)
        cv.rect(ox + 62, top + 18, 2, 3, rgb("#fff0a0"))
        for _ in range(10):
            cv.put(ox + 40 + random.randint(0, 22), top + random.randint(0, h - 1), GOO[1])
    dx = ox + 28
    if doors_open:
        cv.rect(dx, top + 3, 8, h - 6, INK)
        cv.rect(dx + 2, top + 8, 4, 4, VIOLET[2])
        cv.put(dx + 3, top + 9, EYE_WARN)
        cv.put(dx + 4, top + 9, EYE_WARN)
    else:
        cv.rect(dx, top + 3, 8, h - 6, TRAIN[2])
        cv.rect(dx + 3, top + 3, 1, h - 6, TRAIN[0])
    for wx in (ox + 10, ox + 50):
        cv.rect(wx, top + h, 6, 2, METAL[0])


def saucer(cv, ox, oy, warn):
    """64 x 32: the saucer parked on the shops' roof, legs down."""
    cx = ox + 32
    for lx in (cx - 20, cx + 19):
        cv.rect(lx, oy + 20, 2, 8, SILVER[0])
        cv.rect(lx - 2, oy + 27, 6, 2, SILVER[1])
    cv.ellipse(cx, oy + 12, 11, 9, VIOLET[3] if warn else VIOLET[1])
    cv.ellipse(cx - 3, oy + 9, 5, 4, VIOLET[3] if warn else VIOLET[2])
    cv.ellipse(cx - 4, oy + 7, 2, 1.5, WHITE)
    cv.ellipse(cx, oy + 18, 30, 6, SILVER[1])
    cv.ellipse(cx, oy + 17, 28, 4, SILVER[2])
    cv.ellipse(cx - 8, oy + 16, 14, 1.5, SILVER[3])
    cv.ellipse(cx, oy + 22, 22, 2.5, SILVER[0])
    for k in range(7):
        x = cx - 21 + k * 7
        cv.rect(x, oy + 19, 2, 2, EYE_WARN if warn or k % 2 == 0 else WHITE)
    if warn:
        cv.ellipse(cx, oy + 24, 8, 2, EYE_WARN)


def teacher(cv, ox, oy, pose):
    """48 x 48. pose 0 standing, 1 pointing, 2 about to throw chalk."""
    cx = ox + 24
    # skirt and legs
    cv.rect(cx - 8, oy + 34, 16, 8, rgb('#3a4a5a'))
    cv.rect(cx - 6, oy + 42, 3, 4, PLUM[0])
    cv.rect(cx + 3, oy + 42, 3, 4, PLUM[0])
    # cardigan body and one big eye in a soft head
    cv.ellipse(cx, oy + 28, 10, 8, rgb('#a05a3a'))
    cv.rect(cx - 1, oy + 22, 2, 12, rgb('#e8d8c0'))
    cv.ellipse(cx, oy + 15, 10, 9, PLUM[2])
    cv.ellipse(cx - 3, oy + 11, 4, 3, PLUM[3])
    # hair in a bun
    cv.ellipse(cx, oy + 6, 9, 3.5, rgb('#5a4a6a'))
    cv.ellipse(cx, oy + 2, 4, 3, rgb('#5a4a6a'))
    # the eye behind big round glasses
    r = 4.5 if pose == 2 else 3.5
    cv.ellipse(cx, oy + 15, r, r, WHITE)
    cv.rect(cx - (1 if pose == 2 else 0), oy + 14, 2, 2, INK)
    for j in range(-5, 6):
        for i in range(-5, 6):
            d = (i * i + j * j) ** 0.5
            if 4.3 <= d < 5.3:
                cv.put(cx + i, oy + 15 + j, INK)
    cv.rect(cx + 5, oy + 14, 4, 1, INK)
    cv.rect(cx - 9, oy + 14, 4, 1, INK)
    # arms: a pointer stick, or chalk raised
    if pose == 1:
        cv.rect(cx + 9, oy + 24, 6, 2, PLUM[2])
        for k in range(12):
            cv.put(cx + 15 + k, oy + 23 - k // 2, WOOD[2])
    elif pose == 2:
        cv.rect(cx + 9, oy + 14, 2, 10, PLUM[2])
        cv.rect(cx + 8, oy + 11, 4, 3, WHITE)
        cv.put(cx + 12, oy + 10, EYE_WARN)
        cv.put(cx + 7, oy + 9, EYE_WARN)
    else:
        cv.rect(cx + 9, oy + 24, 2, 8, PLUM[2])
    cv.rect(cx - 11, oy + 24, 2, 8, PLUM[2])
    if pose == 2:
        cv.put(cx - 8, oy + 4, EYE_WARN)
        cv.put(cx + 8, oy + 4, EYE_WARN)
    outline(cv, ox, oy, 48, 48)


def bell(cv, ox, oy, frame):
    """16 x 16: the school bell on its bracket."""
    cv.rect(ox + 2, oy + 1, 12, 2, METAL[1])
    sway = (-1, 1)[frame]
    cx = ox + 8 + sway
    cv.ellipse(cx, oy + 9, 5, 5, YELLOW)
    cv.rect(cx - 6, oy + 10, 12, 4, YELLOW)
    cv.rect(cx - 4, oy + 6, 3, 2, rgb('#f8e8a0'))
    cv.rect(cx - 1, oy + 13, 2, 2, METAL[0])
    outline(cv, ox, oy, 16, 16)


def school_sheet():
    cv = Canvas(48 * 3, 48 * 2 + 16)
    for pose in range(3):
        for row in range(2):
            teacher(cv, pose * 48, row * 48, pose)
            if row == 1:
                for (x, y) in silhouette(cv, pose * 48, 48, 48, 48):
                    cv.put(x, y, WHITE)
    bell(cv, 0, 96, 0)
    bell(cv, 16, 96, 1)
    return cv


def boss_sheet():
    cv = Canvas(64 * 5, 32 * 2)
    for col, (opened, engine) in enumerate([(False, True), (False, False), (True, False)]):
        for row in range(2):
            carriage(cv, col * 64, row * 32, opened, engine)
            outline_rect(cv, col * 64, row * 32 + 4, 64, 24)
            if row == 1:
                for (x, y) in silhouette(cv, col * 64, 32, 64, 32):
                    cv.put(x, y, WHITE)
    for col, warn in ((3, False), (4, True)):
        for row in range(2):
            saucer(cv, col * 64, row * 32, warn)
            outline(cv, col * 64, row * 32, 64, 32)
            if row == 1:
                for (x, y) in silhouette(cv, col * 64, 32, 64, 32):
                    cv.put(x, y, WHITE)
    return cv


# ---------------------------------------------------------------- the street
def street(stage):
    W, H = 192, int(stage['length'])
    cv = Canvas(W, H, ASPHALT[1])
    rnd = random.Random(17)

    def noise_fill(x, y, w, h, ramp, p=0.18):
        for j in range(y, y + h):
            for i in range(x, x + w):
                r = rnd.random()
                c = ramp[1] if r > p else (ramp[0] if r < p / 2 else ramp[2])
                cv.put(i, j, c)

    for z in stage['zones']:
        y0, y1, kind = z['y0'], z['y1'], z['kind']
        h = y1 - y0
        if kind in ('street', 'home'):
            noise_fill(0, y0, W, h, ASPHALT, 0.12)
            # gardens and pavements both sides
            for gx in (14, 158):
                noise_fill(gx, y0, 20, h, GRASS, 0.3)
            for px_ in (34, 144):
                cv.rect(px_, y0, 14, h, SLAB[1])
                for j in range(y0, y1):
                    if (j - y0) % 12 == 0:
                        cv.rect(px_, j, 14, 1, SLAB[0])
                for j in range(y0, y1):
                    cv.put(px_ + 7, j, SLAB[0] if (j // 12) % 2 else SLAB[1])
            cv.rect(47, y0, 1, h, KERB)
            cv.rect(144, y0, 1, h, KERB)
            # low garden walls along the pavement, drawn flat with gates
            for wx in (33, 158):
                for j in range(y0, y1):
                    if (j // 40) % 2 == 0 or (j % 40) > 10:
                        cv.put(wx, j, WALL[1])
            # faint centre line
            for j in range(y0, y1):
                if (j // 16) % 2 == 0:
                    cv.put(95, j, shade(DASH, 0.75))
            # flowers and drains
            for _ in range(h // 30):
                fx = rnd.choice([rnd.randint(16, 31), rnd.randint(160, 175)])
                fy = rnd.randint(y0, y1 - 1)
                cv.put(fx, fy, rnd.choice([rgb('#d8c060'), rgb('#c87890'), rgb('#e0e0d0')]))
            for j in range(y0 + 20, y1, 140):
                cv.rect(49, j, 4, 2, ASPHALT[0])
                cv.rect(139, j + 70, 4, 2, ASPHALT[0])
        elif kind == 'green':
            noise_fill(0, y0, W, h, GRASS, 0.25)
            for j in range(y0, y1):
                if (j // 20) % 2 == 0:
                    for i in range(8, 184):
                        c = cv.get(i, j)
                        cv.put(i, j, shade(c, 1.07))
            # the path through the middle and the playground mat
            for j in range(y0, y1):
                wob = int(6 * __import__('math').sin(j / 40))
                cv.rect(84 + wob, j, 24, 1, PATH[(j // 3) % 2])
            noise_fill(18, 1470, 60, 90, RUBBER, 0.3)
            noise_fill(120, 1450, 50, 70, RUBBER, 0.3)
        elif kind == 'forecourt':
            for j in range(y0, y1):
                for i in range(W):
                    brick = ((i + (j // 4) % 2 * 4) // 8 + j // 4) % 3
                    c = [BRICK[1], shade(BRICK[1], 0.9), shade(BRICK[2], 0.92)][brick]
                    if j % 4 == 0 or (i + (j // 4) % 2 * 4) % 8 == 0:
                        c = shade(BRICK[0], 1.1)
                    cv.put(i, j, shade(c, 0.85))
        elif kind == 'carpark':
            noise_fill(0, y0, W, h, ASPHALT, 0.14)
            # bay lines across, a painted walkway up the middle
            for j in range(y0 + 10, y1, 34):
                for i in list(range(10, 70)) + list(range(122, 182)):
                    cv.put(i, j, shade(DASH, 0.9))
                for i in range(10, 70, 15):
                    cv.rect(i, j, 1, 26, shade(DASH, 0.85))
                for i in range(122, 182, 15):
                    cv.rect(i, j, 1, 26, shade(DASH, 0.85))
            for j in range(y0, y1):
                if (j // 6) % 2 == 0:
                    cv.rect(88, j, 16, 2, shade(YELLOW, 0.55))
            for _ in range(h // 40):
                cv.rect(rnd.randint(10, 180), rnd.randint(y0, y1 - 3), 3, 2, ASPHALT[0])
        elif kind == 'plaza':
            for j in range(y0, y1):
                for i in range(W):
                    c = SLAB[1] if ((i // 12) + (j // 12)) % 2 else shade(SLAB[1], 0.94)
                    if i % 12 == 0 or j % 12 == 0:
                        c = SLAB[0]
                    cv.put(i, j, c)
            cv.rect(0, y1 - 4, W, 4, KERB)
        elif kind == 'yard':
            noise_fill(0, y0, W, h, [shade(c, 0.9) for c in ASPHALT], 0.14)
            # painted lines: a court, hopscotch, a circle
            for i in range(20, 172):
                cv.put(i, 520, shade(DASH, 0.95))
                cv.put(i, 620, shade(DASH, 0.95))
            for j in range(520, 621):
                cv.put(20, j, shade(DASH, 0.95))
                cv.put(171, j, shade(DASH, 0.95))
            for k in range(6):
                for i in range(84, 108):
                    cv.put(i, 760 + k * 12, rgb('#c8a838'))
                for j in range(760 + k * 12, 772 + k * 12):
                    cv.put(84, j, rgb('#c8a838'))
                    cv.put(107, j, rgb('#c8a838'))
            for a in range(120):
                import math
                cv.put(96 + round(26 * math.cos(a / 19.1)), 570 + round(26 * math.sin(a / 19.1)), shade(DASH, 0.95))
        elif kind == 'platform':
            cv.rect(0, y0, W, h, SLAB[1])
            for j in range(y0, y1):
                if j % 16 == 0:
                    cv.rect(0, j, W, 1, SLAB[0])
            for i in range(0, W, 16):
                cv.rect(i, y0, 1, h, SLAB[0])
            # one track above the platform edge; above it, the far fence
            noise_fill(0, 0, W, 290, BALLAST, 0.4)
            ty = stage["boss"]["trackY"]
            for i in range(0, W, 6):
                cv.rect(i, ty - 10, 2, 20, SLEEPER)
            cv.rect(0, ty - 7, W, 2, RAIL)
            cv.rect(0, ty + 6, W, 2, RAIL)
            cv.rect(0, 0, W, ty - 26, HEDGE[0])
            for i in range(0, W, 4):
                cv.rect(i, ty - 30, 1, 6, METAL[1])
            cv.rect(0, ty - 30, W, 1, METAL[2])
            cv.rect(0, 290, W, 4, KERB)
            cv.rect(0, 296, W, 2, YELLOW)

    for s in stage['solids']:
        if s['kind'] == 'home':
            # the front path from the door to the road
            down = s.get('faces') == 'down'
            cv.rect(84, s['y'] + s['h'] if down else s['y'] - 90, 24, 90, PATH[1])

    for s in stage['solids']:
        draw_solid(cv, s, rnd)
    tint = stage.get('tint')
    if tint:
        px = cv.img.load()
        for j in range(cv.h):
            for i in range(cv.w):
                r, g, b, a = px[i, j]
                px[i, j] = (min(255, int(r * tint[0])), min(255, int(g * tint[1])), min(255, int(b * tint[2])), a)
    return cv


def draw_solid(cv, s, rnd):
    x, y, w, h, kind = s['x'], s['y'], s['w'], s['h'], s['kind']

    def shadow():
        for j in range(y + h, y + h + 3):
            for i in range(x + 2, x + w + 2):
                c = cv.get(i, j)
                if c[3]:
                    cv.put(i, j, shade(c, 0.7))

    def box(ramp):
        cv.rect(x, y, w, h, ramp[1])
        cv.rect(x, y, w, 1, ramp[2])
        cv.rect(x, y + h - 1, w, 1, ramp[0])
        for j in range(y, y + h):
            cv.put(x, j, INK)
            cv.put(x + w - 1, j, INK)
        cv.rect(x, y, w, 1, INK)
        cv.rect(x, y + h - 1, w, 1, INK)

    if kind == 'house':
        cv.rect(x, y, w, h, WALL[1])
        for j in range(y, y + h):
            for i in range(x, x + w):
                if rnd.random() < 0.15:
                    cv.put(i, j, WALL[2] if rnd.random() < 0.5 else WALL[0])
        roof_x = x if x == 0 else x + w - 5
        cv.rect(roof_x, y, 5, h, ROOF[1])
        for j in range(y, y + h, 3):
            cv.rect(roof_x, j, 5, 1, ROOF[0])
        win_x = x + 6 if x == 0 else x + 2
        for j in range(y + 8, y + h - 10, 40):
            cv.rect(win_x, j, 5, 8, GLASS[1])
            cv.put(win_x + 1, j + 1, GLASS[2])
            cv.rect(win_x, j + 18, 5, 10, rnd.choice([rgb('#6a2a2a'), rgb('#2a4a6a'), rgb('#2e5a3a'), rgb('#e0d8c0')]))
        edge = x + w if x == 0 else x - 1
        for j in range(y, y + h):
            cv.put(edge if x == 0 else x, j, INK)
    elif kind == 'home':
        shadow()
        cv.rect(x, y, w, h, ROOF[1])
        for j in range(y, y + h, 3):
            cv.rect(x, j, w, 1, ROOF[0])
        cv.rect(x, y, w, 2, ROOF[2])
        cv.rect(x + w - 30, y - 6, 10, 10, BRICK[1])
        cv.rect(x + w - 30, y - 6, 10, 2, BRICK[2])
        dy = y + h - 8 if s.get('faces') == 'down' else y
        cv.rect(x + 54, dy, 24, 8, WALL[1])
        cv.rect(x + 60, dy + 1, 12, 7, rgb('#2a4a6a'))
        cv.put(x + 70, dy + 4, YELLOW)
        outline_rect(cv, x, y - 6, w, h + 6)
    elif kind in ('car', 'carh'):
        shadow()
        col = rgb(rnd.choice(CAR_COLOURS))
        ramp = [shade(col, 0.7), col, shade(col, 1.3)]
        box(ramp)
        if kind == 'car':
            cv.rect(x + 2, y + 5, w - 4, 4, GLASS[1])
            cv.rect(x + 2, y + h - 7, w - 4, 3, GLASS[0])
            cv.rect(x + 3, y + 10, w - 6, h - 18, ramp[2])
        else:
            cv.rect(x + 5, y + 2, 4, h - 4, GLASS[1])
            cv.rect(x + w - 7, y + 2, 3, h - 4, GLASS[0])
            cv.rect(x + 10, y + 3, w - 18, h - 6, ramp[2])
    elif kind == 'cars':
        shadow()
        # a tangle of cars the aliens dropped
        for k in range(3):
            cx = x + k * (w // 3) - 2 + rnd.randint(0, 3)
            cy = y + rnd.randint(0, 6)
            col = rgb(rnd.choice(CAR_COLOURS))
            sub = {'x': cx, 'y': cy, 'w': w // 3 + 2, 'h': h - 6}
            ramp = [shade(col, 0.7), col, shade(col, 1.3)]
            cv.rect(sub['x'], sub['y'], sub['w'], sub['h'], ramp[1])
            cv.rect(sub['x'] + 2, sub['y'] + 3, sub['w'] - 4, 4, GLASS[1])
            cv.rect(sub['x'] + 3, sub['y'] + 9, sub['w'] - 6, sub['h'] - 12, ramp[2])
            outline_rect(cv, sub['x'], sub['y'], sub['w'], sub['h'])
        for _ in range(14):
            cv.put(x + rnd.randint(0, w - 1), y + rnd.randint(0, h - 1), GOO[1])
    elif kind == 'bin':
        shadow()
        col = rnd.choice([rgb('#2e4a3a'), rgb('#3a3a44'), rgb('#5a4430')])
        box([shade(col, 0.7), col, shade(col, 1.4)])
        cv.rect(x + 1, y + 1, w - 2, 3, shade(col, 1.25))
    elif kind == 'hedge':
        shadow()
        cv.rect(x, y, w, h, HEDGE[1])
        for i in range(x, x + w, 5):
            cv.ellipse(i + 3, y + 2, 3.5, 3, HEDGE[2])
            cv.put(i + 2, y, HEDGE[3])
        for j in range(y, y + h):
            for i in range(x, x + w):
                if rnd.random() < 0.15:
                    cv.put(i, j, HEDGE[0])
        outline_rect(cv, x, y - 2, w, h + 2)
    elif kind in ('railing', 'fence'):
        for j in range(y, y + h):
            cv.rect(x, j, w, 1, GRASS[0] if kind == 'railing' else BALLAST[0])
            if j % 4 == 0:
                cv.rect(x + (2 if x == 0 else 1), j, 2, 1, METAL[2] if kind == 'fence' else rgb('#2e4a36'))
        cv.rect(x + (w - 2 if x == 0 else 1), y, 1, h, METAL[1] if kind == 'fence' else rgb('#1e3a26'))
    elif kind == 'swings':
        shadow()
        cv.rect(x, y, w, 2, METAL[2])
        cv.rect(x, y, 2, h, METAL[1])
        cv.rect(x + w - 2, y, 2, h, METAL[1])
        for sx in (x + 10, x + 26):
            cv.rect(sx, y + 2, 1, 10, METAL[2])
            cv.rect(sx + 4, y + 2, 1, 10, METAL[2])
            cv.rect(sx, y + 12, 5, 2, rgb('#c83a2a'))
        outline_rect(cv, x, y, w, h)
    elif kind == 'slide':
        shadow()
        cv.rect(x, y, w, h, rgb('#c8a038'))
        cv.rect(x + 2, y, w - 4, h, rgb('#e8c858'))
        cv.rect(x, y + h - 6, w, 6, METAL[1])
        outline_rect(cv, x, y, w, h)
    elif kind == 'bench':
        shadow()
        box(WOOD)
        for i in range(x + 3, x + w - 2, 4):
            cv.rect(i, y + 2, 1, h - 4, WOOD[0])
    elif kind == 'station':
        cv.rect(x, y, w, h, BRICK[1])
        for j in range(y, y + h):
            for i in range(x, x + w):
                if (j % 4 == 0) or ((i + (j // 4) % 2 * 3) % 6 == 0):
                    cv.put(i, j, BRICK[0])
        wx = x + 4 if x == 0 else x + 4
        for j in range(y + 20, y + h - 20, 50):
            cv.rect(wx, j, 12, 18, GLASS[1])
            cv.rect(wx + 1, j + 1, 3, 3, GLASS[2])
        edge = x + w - 1 if x == 0 else x
        cv.rect(edge, y, 1, h, INK)
    elif kind == 'machine':
        shadow()
        box(METAL)
        cv.rect(x + 2, y + 2, w - 4, 3, rgb('#4a8a5a'))
    elif kind == 'planter':
        shadow()
        box([rgb('#4a4a50'), rgb('#6a6a72'), rgb('#8a8a92')])
        for i in range(x + 2, x + w - 2, 3):
            cv.ellipse(i + 1, y + 2, 2, 2, HEDGE[2])
            cv.put(i, y + 1, rgb('#d86a8a') if i % 2 else rgb('#e8d070'))
    elif kind == 'shelter':
        shadow()
        cv.rect(x, y, w, h, GLASS[0])
        cv.rect(x + 1, y + 1, w - 2, h - 2, GLASS[1])
        cv.rect(x + 2, y + 2, w // 2, 2, GLASS[2])
        outline_rect(cv, x, y, w, h)
    elif kind == 'wall':
        cv.rect(x, y, w, h, BRICK[1])
        for j in range(y, y + h, 4):
            cv.rect(x, j, w, 1, BRICK[0])
        cv.rect(x + (w - 1 if x == 0 else 0), y, 1, h, INK)
        cv.rect(x + (0 if x == 0 else 1), y, w - 1, 1, BRICK[2])
    elif kind == 'lamp':
        cv.rect(x, y, w, h, METAL[1])
        cv.rect(x + 1, y + 1, w - 2, h - 2, rgb('#f8d878'))
        outline_rect(cv, x, y, w, h)
    elif kind == 'bay':
        # a trolley bay: a low roof of rails, solid
        shadow()
        box(METAL)
        for i in range(x + 3, x + w - 2, 4):
            cv.rect(i, y + 1, 2, h - 2, rgb('#c83a2a') if (i // 4) % 2 else SILVER[2])
    elif kind == 'church':
        shadow()
        # stone walls, a long roof, a spire at the street end
        cv.rect(x, y, w, h, rgb('#8a8a82'))
        for j in range(y, y + h):
            for i in range(x, x + w):
                if (j % 6 == 0) or ((i + (j // 6) % 2 * 4) % 8 == 0):
                    cv.put(i, j, rgb('#6e6e68'))
        cv.rect(x + 8, y + 6, w - 16, h - 12, ROOF[1])
        for j in range(y + 6, y + h - 6, 3):
            cv.rect(x + 8, j, w - 16, 1, ROOF[0])
        cv.rect(x + w // 2 - 1, y + 6, 2, h - 12, ROOF[2])
        sx, sy = x + w // 2 - 7, y + h - 22
        cv.rect(sx, sy, 14, 14, rgb('#9a9a92'))
        for k in range(7):
            cv.rect(sx + k, sy + k, 14 - 2 * k, 1, ROOF[2] if k % 2 else ROOF[1])
        cv.rect(sx + 6, sy + 6, 2, 2, YELLOW)
        for j in range(y + 14, y + h - 30, 16):
            cv.rect(x + 2, j, 4, 8, rgb('#5a3a7a'))
            cv.put(x + 3, j + 1, rgb('#c8a838'))
            cv.rect(x + w - 6, j, 4, 8, rgb('#3a5a7a'))
            cv.put(x + w - 5, j + 1, rgb('#c85a3a'))
        outline_rect(cv, x, y, w, h)
    elif kind == 'shops':
        # the row of shops seen from above: flat roof, plant, then fronts and awnings
        roof = [rgb('#5a5a62'), rgb('#66666e'), rgb('#72727a')]
        for j in range(y, y + h - 30):
            for i in range(x, x + w):
                r = rnd.random()
                cv.put(i, j, roof[1] if r > 0.2 else (roof[0] if r < 0.1 else roof[2]))
        for i in range(x + 10, x + w - 10, 48):
            cv.rect(i, y + 20, 14, 10, METAL[1])
            cv.rect(i + 2, y + 22, 10, 2, METAL[2])
        cv.rect(x, y + h - 30, w, 2, ROOF[0])
        awnings = [rgb('#a83a3a'), rgb('#3a6a5a'), rgb('#c8a038'), rgb('#3a4a8a')]
        for k, i in enumerate(range(x, x + w, 48)):
            col = awnings[k % 4]
            cv.rect(i, y + h - 28, 48, 18, WALL[1])
            cv.rect(i + 4, y + h - 26, 40, 14, GLASS[1])
            cv.rect(i + 6, y + h - 25, 8, 3, GLASS[2])
            cv.rect(i, y + h - 10, 48, 10, col)
            for s2 in range(i, i + 48, 6):
                cv.rect(s2, y + h - 10, 3, 10, shade(col, 1.25))
            cv.rect(i, y + h - 28, 1, 28, INK)
        cv.rect(x, y + h - 1, w, 1, INK)
    elif kind == 'school':
        # brick front with tall windows and a door in the middle
        cv.rect(x, y, w, h, BRICK[1])
        for j in range(y, y + h):
            for i in range(x, x + w):
                if (j % 4 == 0) or ((i + (j // 4) % 2 * 3) % 6 == 0):
                    cv.put(i, j, BRICK[0])
        cv.rect(x, y, w, 40, ROOF[1])
        for j in range(y, y + 40, 3):
            cv.rect(x, j, w, 1, ROOF[0])
        for wx in range(x + 8, x + w - 16, 24):
            if abs(wx + 6 - (x + w // 2)) < 14:
                continue
            for wy in (y + 56, y + 112):
                cv.rect(wx, wy, 14, 30, WHITE)
                cv.rect(wx + 1, wy + 1, 12, 28, rgb('#d8c070'))
                cv.rect(wx + 1, wy + 14, 12, 1, WHITE)
                cv.rect(wx + 6, wy + 1, 1, 28, WHITE)
        dx = x + w // 2 - 10
        cv.rect(dx, y + h - 34, 20, 34, WOOD[1])
        cv.rect(dx + 9, y + h - 34, 2, 34, WOOD[0])
        cv.rect(dx - 4, y + h - 38, 28, 4, ROOF[2])
        cv.rect(x, y + h - 1, w, 1, INK)
    elif kind == 'hoop':
        shadow()
        cv.rect(x, y, w, h, METAL[1])
        cv.rect(x - 4, y - 2, w + 8, 3, WHITE)
        cv.rect(x - 1, y + 1, w + 2, 1, rgb('#e8553a'))
        outline_rect(cv, x, y, w, h)
    elif kind == 'edge':
        pass


def outline_rect(cv, x, y, w, h):
    for i in range(x, x + w):
        cv.put(i, y, INK)
        cv.put(i, y + h - 1, INK)
    for j in range(y, y + h):
        cv.put(x, j, INK)
        cv.put(x + w - 1, j, INK)


def icons(hero, aliens):
    """Home-screen icons: a drone over him, with a few pink bullets, on the night sky."""
    base = Canvas(32, 32, rgb("#141220"))
    base.img.alpha_composite(aliens.img.crop((0, 0, 24, 24)), (4, -6))
    base.img.alpha_composite(hero.img.crop((32, 0, 48, 24)), (8, 13))
    base.px = base.img.load()
    for bx, by in ((5, 20), (25, 17), (22, 26)):
        base.rect(bx - 1, by - 1, 3, 3, rgb("#ff3d8b"))
        base.put(bx, by, WHITE)
    dest = ROOT / "public" / "icons"
    for size, name in ((512, "icon-512.png"), (192, "icon-192.png"), (180, "apple-touch-icon.png")):
        k = size // 32
        big = base.img.resize((32 * k, 32 * k), Image.NEAREST)
        out = Image.new("RGBA", (size, size), rgb("#141220"))
        out.alpha_composite(big, ((size - 32 * k) // 2, (size - 32 * k) // 2))
        out.save(dest / name)


# ---------------------------------------------------------------- main
def main():
    OUT.mkdir(parents=True, exist_ok=True)
    hero = hero_sheet()
    aliens = aliens_sheet()
    for n in (1, 2, 3, 4):
        stage = json.loads((ROOT / 'content' / f'stage{n}.json').read_text())
        street(stage).img.save(OUT / f'street{n}.png', optimize=True)
    hero.img.save(OUT / 'hero.png')
    aliens.img.save(OUT / 'aliens.png')
    boss_sheet().img.save(OUT / 'boss.png')
    school_sheet().img.save(OUT / 'school.png')
    import ending
    ending.write(OUT)

    icons(hero, aliens)

    pw = max(hero.w, aliens.w) * 4
    prev = Image.new('RGBA', (pw, (hero.h + aliens.h) * 4 + 8), rgb('#4a4e58'))
    prev.alpha_composite(hero.img.resize((hero.w * 4, hero.h * 4), Image.NEAREST), (0, 0))
    prev.alpha_composite(aliens.img.resize((aliens.w * 4, aliens.h * 4), Image.NEAREST), (0, hero.h * 4 + 8))
    prev.save(ROOT / 'art' / 'gen' / 'preview.png')
    print('wrote the sprite sheets and preview.png')


if __name__ == '__main__':
    main()
