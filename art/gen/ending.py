"""The ending's art: our parents' house at night, the room with the cake, and a sheet
of the family, the mothership and props. Called from sprites.py.

    public/sprites/home.png     192 x 400: the house front, garden, wall and road.
    public/sprites/room.png     192 x 400: the room with the party in it.
    public/sprites/ending.png   row 0, 16 x 24 cells: dad, dad cheering, mum, mum
                                cheering, C, C cheering, A, A cheering.
                                row 1 (y 24), 32 x 24 cells: cake lit (two frames),
                                cake blown out, the open door (16 x 28 at x 96).
                                y 48: the mothership, 96 x 40, two frames;
                                y 128: the mothership in white.
                                y 88: the table front, 120 x 40.

No house numbers, names or number plates anywhere.
"""

import random

from PIL import Image

from sprites import (
    BRICK, CLEAR, GLASS, GRASS, HAIR_BLONDE, HAIR_DARK, HEDGE, INK, KERB, METAL, PATH,
    ROOF, SILVER, SKIN, SLAB, ASPHALT, VIOLET, WALL, WHITE, WOOD, YELLOW, EYE_WARN,
    Canvas, outline, person, rgb, shade,
)

GREY = [rgb('#8a8a94'), rgb('#b8b8c2'), rgb('#e0e0e8')]
SKY = [rgb('#0e0c1e'), rgb('#161432'), rgb('#201c48'), rgb('#2c2458')]
LIT = [rgb('#c89838'), rgb('#f8d878'), rgb('#fff4c0')]
CURTAIN = [rgb('#7a2e3a'), rgb('#a8444e')]
DASH_WALL = [rgb('#a89c86'), rgb('#bcb098'), rgb('#cec2aa')]
DOOR = [rgb('#1e3a5a'), rgb('#2e5482'), rgb('#4a74a8')]
PAPER = [rgb('#6a4a5a'), rgb('#7a5868'), rgb('#8a6878')]
BOARD = [rgb('#5a3c28'), rgb('#6e4a32'), rgb('#82583c')]
CLOTH = [rgb('#c8c4d0'), rgb('#e8e6ee'), rgb('#ffffff')]
ICING = [rgb('#d86a9a'), rgb('#f0a0c4')]
SPONGE = [rgb('#a8703a'), rgb('#d09a58')]
FLAME = [rgb('#f87818'), rgb('#ffd23c'), rgb('#fff8d0')]
TOPS = {
    'dad': [rgb('#2e4a3a'), rgb('#3e6a50'), rgb('#5a8a6c')],
    'mum': [rgb('#6a3a78'), rgb('#8e54a0'), rgb('#b47ac4')],
    'C': [rgb('#a86a1e'), rgb('#d89a3a'), rgb('#f0c070')],
    'A': [rgb('#a82e5e'), rgb('#d04a80'), rgb('#f07aa6')],
}


def noise(cv, rnd, x, y, w, h, ramp, p=0.18):
    for j in range(y, y + h):
        for i in range(x, x + w):
            r = rnd.random()
            cv.put(i, j, ramp[1] if r > p else (ramp[0] if r < p / 2 else ramp[2]))


# ---------------------------------------------------------------- the family
def adult(cv, ox, oy, who, cheer):
    c = Canvas(16, 24)
    hair = {'dad': GREY, 'mum': GREY, 'C': HAIR_BLONDE}[who]
    person(c, 0, 0, 'down', 0, hair=hair, top=TOPS[who], arms_up=cheer)
    if who == 'dad':
        # bald on top, a grey fringe round the sides
        c.rect(4, 0, 8, 2, CLEAR)
        c.rect(5, 0, 6, 2, SKIN[1])
        c.rect(5, 2, 6, 1, SKIN[1])
        c.put(6, 0, SKIN[2])
        c.rect(4, 2, 1, 3, GREY[1])
        c.rect(11, 2, 1, 3, GREY[0])
    elif who == 'mum':
        # a short grey bob
        c.rect(3, 1, 1, 6, GREY[1])
        c.rect(12, 1, 1, 6, GREY[0])
        c.rect(4, 5, 1, 2, GREY[1])
        c.rect(11, 5, 1, 2, GREY[0])
        c.rect(4, 0, 8, 1, GREY[2])
    else:
        # long blonde hair over the shoulders
        c.rect(3, 1, 1, 10, HAIR_BLONDE[1])
        c.rect(12, 1, 1, 10, HAIR_BLONDE[0])
        c.rect(4, 5, 1, 6, HAIR_BLONDE[1])
        c.rect(11, 5, 1, 6, HAIR_BLONDE[0])
    outline(c, 0, 0, 16, 24)
    cv.img.alpha_composite(c.img, (ox, oy))
    cv.px = cv.img.load()


def daughter(cv, ox, oy, cheer):
    """A: dark hair in bunches, three quarters of an adult's height."""
    c = Canvas(16, 24)
    person(c, 0, 0, 'down', 0, hair=HAIR_DARK, top=TOPS['A'], arms_up=cheer)
    c.rect(2, 2, 2, 4, HAIR_DARK[1])
    c.rect(12, 2, 2, 4, HAIR_DARK[0])
    small = Canvas(12, 18)
    small.img = c.img.resize((12, 18), Image.NEAREST)
    small.px = small.img.load()
    outline(small, 0, 0, 12, 18)
    cv.img.alpha_composite(small.img, (ox + 2, oy + 6))
    cv.px = cv.img.load()


# ---------------------------------------------------------------- props
def cake(cv, ox, oy, frame):
    """32 x 24, sitting on the bottom row. frame 0 and 1 lit, 2 blown out."""
    cv.ellipse(ox + 16, oy + 21, 13, 2.5, CLOTH[0])
    cv.rect(ox + 5, oy + 12, 22, 9, SPONGE[1])
    cv.rect(ox + 5, oy + 18, 22, 3, SPONGE[0])
    cv.rect(ox + 5, oy + 15, 22, 1, ICING[1])
    cv.ellipse(ox + 16, oy + 12, 11, 2.5, ICING[1])
    for i in range(6, 27, 3):
        cv.put(ox + i, oy + 13, ICING[0])
        cv.put(ox + i, oy + 14 + (i % 2), ICING[0])
    for k, x in enumerate((9, 13, 17, 21)):
        cv.rect(ox + x, oy + 6, 2, 5, WHITE if k % 2 else LIT[1])
        cv.put(ox + x + 1, oy + 6, SILVER[1])
        if frame < 2:
            sway = (k + frame) % 2
            cv.put(ox + x + sway, oy + 2, FLAME[0])
            cv.rect(ox + x, oy + 3, 2, 2, FLAME[1])
            cv.put(ox + x + sway, oy + 4, FLAME[2])
        else:
            cv.put(ox + x, oy + 5, INK)
            cv.put(ox + x + 1 - k % 2, oy + 3, SILVER[2])
            cv.put(ox + x + k % 2, oy + 1, SILVER[1])
    outline(cv, ox, oy, 32, 24)


def open_door(cv, ox, oy):
    cv.rect(ox, oy, 16, 28, LIT[0])
    cv.rect(ox + 2, oy + 2, 12, 26, LIT[1])
    cv.rect(ox + 5, oy + 4, 6, 24, LIT[2])
    cv.rect(ox, oy, 2, 28, DOOR[2])


def mothership(cv, ox, oy, frame):
    """96 x 40."""
    cx = ox + 48
    cv.ellipse(cx, oy + 13, 18, 11, VIOLET[1])
    cv.ellipse(cx - 4, oy + 9, 9, 5, VIOLET[2])
    cv.ellipse(cx - 6, oy + 7, 3, 2, VIOLET[3])
    cv.ellipse(cx, oy + 23, 46, 9, SILVER[1])
    cv.ellipse(cx, oy + 21, 44, 6, SILVER[2])
    cv.ellipse(cx - 10, oy + 19, 26, 2, SILVER[3])
    cv.ellipse(cx, oy + 28, 38, 4, SILVER[0])
    cv.ellipse(cx, oy + 31, 16, 3, VIOLET[0])
    cv.ellipse(cx, oy + 31, 10, 2, VIOLET[2] if frame else VIOLET[1])
    for k in range(9):
        x = cx - 36 + k * 9
        on = (k + frame) % 2 == 0
        cv.rect(x, oy + 24, 3, 2, EYE_WARN if on else WHITE)
    outline(cv, ox, oy, 96, 40)


def table_front(cv, ox, oy):
    """120 x 40: the cloth hangs to y 28, then legs."""
    cv.rect(ox + 2, oy, 116, 4, CLOTH[2])
    cv.rect(ox, oy + 4, 120, 24, CLOTH[1])
    for i in range(0, 120, 8):
        cv.rect(ox + i, oy + 4, 1, 24, CLOTH[0])
    for i in range(0, 120, 4):
        cv.put(ox + i + 2, oy + 28, CLOTH[0])
    for x in (8, 108):
        cv.rect(ox + x, oy + 28, 4, 12, WOOD[1])
        cv.rect(ox + x + 3, oy + 28, 1, 12, WOOD[0])
    outline(cv, ox, oy, 120, 40)


def ending_sheet():
    cv = Canvas(192, 168)
    for k, who in enumerate(('dad', 'mum', 'C')):
        adult(cv, k * 32, 0, who, False)
        adult(cv, k * 32 + 16, 0, who, True)
    daughter(cv, 96, 0, False)
    daughter(cv, 112, 0, True)
    for f in range(3):
        cake(cv, f * 32, 24, f)
    open_door(cv, 96, 24)
    mothership(cv, 0, 48, 0)
    mothership(cv, 96, 48, 1)
    table_front(cv, 0, 88)
    # the mothership flashing white when hit
    mothership(cv, 0, 128, 0)
    for j in range(128, 168):
        for i in range(96):
            if cv.get(i, j)[3]:
                cv.put(i, j, WHITE)
    return cv


# ---------------------------------------------------------------- the house
def window(cv, x, y, w, h, rnd, curtains=True):
    cv.rect(x - 1, y - 1, w + 2, h + 2, WHITE)
    cv.rect(x, y, w, h, LIT[1])
    for j in range(y, y + h):
        for i in range(x, x + w):
            if rnd.random() < 0.08:
                cv.put(i, j, LIT[2])
    cv.rect(x + w // 2, y, 1, h, WHITE)
    cv.rect(x, y + h // 3, w, 1, WHITE)
    if curtains:
        cv.rect(x, y, 3, h, CURTAIN[1])
        cv.rect(x + w - 3, y, 3, h, CURTAIN[0])
    cv.rect(x - 2, y + h + 1, w + 4, 2, SLAB[2])


def home():
    W, H = 192, 400
    cv = Canvas(W, H, SKY[1])
    rnd = random.Random(23)
    for y in range(0, 150):
        band = min(3, y // 40)
        for x in range(W):
            cv.put(x, y, SKY[band] if rnd.random() > 0.06 else SKY[max(0, band - 1)])
    for _ in range(40):
        x, y = rnd.randrange(W), rnd.randrange(110)
        cv.put(x, y, WHITE if rnd.random() < 0.3 else GREY[1])
    # the neighbours either side, darker
    for x0 in (-60, 172):
        noise(cv, rnd, x0, 150, 80, 100, [shade(c, 0.55) for c in DASH_WALL])
        for i in range(80):
            for j in range(20):
                if j > abs(i - 40) * 0.45:
                    cv.put(x0 + i, 130 + j, shade(ROOF[1], 0.7))
        cv.rect(x0 + 24, 200, 14, 16, shade(LIT[0], 0.8))
    # roof
    for j in range(100, 146):
        inset = (146 - j) * 0.9
        for i in range(int(18 + inset), int(174 - inset)):
            row = (j - 100) // 4
            c = ROOF[1] if (i + row * 3) % 10 else ROOF[0]
            if (j - 100) % 4 == 0:
                c = ROOF[0]
            cv.put(i, j, c)
    cv.rect(128, 82, 12, 26, BRICK[1])
    cv.rect(128, 82, 12, 2, BRICK[2])
    cv.rect(130, 78, 3, 4, METAL[1])
    cv.rect(135, 78, 3, 4, METAL[1])
    cv.rect(16, 144, 160, 3, ROOF[0])
    # pebbledash walls, brick below the sills
    noise(cv, rnd, 22, 147, 148, 103, DASH_WALL, 0.35)
    noise(cv, rnd, 22, 232, 148, 18, BRICK, 0.25)
    for j in range(232, 250, 3):
        for i in range(22 + (j // 3 % 2) * 3, 170, 6):
            cv.put(i, j, BRICK[0])
    window(cv, 40, 158, 34, 24, rnd)
    window(cv, 118, 158, 34, 24, rnd)
    # bay window, left
    cv.rect(30, 190, 54, 4, SLAB[2])
    window(cv, 34, 196, 46, 30, rnd)
    window(cv, 118, 200, 30, 24, rnd, curtains=False)
    # porch and door
    cv.rect(80, 214, 32, 4, ROOF[2])
    cv.rect(80, 218, 32, 1, ROOF[0])
    cv.rect(86, 219, 20, 31, WHITE)
    cv.rect(88, 222, 16, 28, DOOR[1])
    cv.rect(88, 222, 2, 28, DOOR[2])
    cv.rect(91, 226, 10, 8, DOOR[2])
    cv.rect(92, 227, 8, 6, LIT[1])
    cv.rect(100, 238, 2, 2, YELLOW)
    cv.rect(98, 244, 6, 1, METAL[2])
    cv.rect(82, 250, 28, 4, SLAB[2])
    cv.rect(82, 253, 28, 1, SLAB[0])
    # garden
    noise(cv, rnd, 0, 254, W, 82, GRASS, 0.3)
    for x in range(0, W, 3):
        if rnd.random() < 0.5:
            cv.put(x, 254 + rnd.randrange(82), GRASS[3])
    noise(cv, rnd, 88, 254, 16, 82, [PATH[0], PATH[1], shade(PATH[1], 1.1)], 0.4)
    for j in range(260, 336, 8):
        cv.rect(88, j, 16, 1, PATH[0])
    for x0 in (24, 128):
        cv.rect(x0, 256, 40, 8, BOARD[0])
        for i in range(x0 + 2, x0 + 40, 5):
            c = [rgb('#e85a6a'), rgb('#f8d878'), rgb('#ffffff'), rgb('#b07ae0')][rnd.randrange(4)]
            cv.put(i, 257 + rnd.randrange(2), HEDGE[3])
            cv.put(i, 256, c)
    for x0, w in ((0, 14), (178, 14)):
        noise(cv, rnd, x0, 254, w, 82, HEDGE, 0.3)
    # low wall with pillars and a gap for the gate
    for x0, x1 in ((0, 84), (108, W)):
        noise(cv, rnd, x0, 336, x1 - x0, 10, BRICK, 0.25)
        cv.rect(x0, 336, x1 - x0, 2, SLAB[2])
        cv.rect(x0, 346, x1 - x0, 1, INK)
    for x in (78, 108):
        cv.rect(x, 330, 6, 16, BRICK[2])
        cv.rect(x - 1, 329, 8, 2, SLAB[2])
    noise(cv, rnd, 84, 336, 24, 11, [PATH[0], PATH[1], shade(PATH[1], 1.1)], 0.4)
    # footpath and road
    noise(cv, rnd, 0, 347, W, 24, SLAB, 0.2)
    for x in range(0, W, 24):
        cv.rect(x, 347, 1, 24, SLAB[0])
    cv.rect(0, 371, W, 2, KERB)
    noise(cv, rnd, 0, 373, W, 27, ASPHALT, 0.12)
    return cv


def room():
    W, H = 192, 400
    cv = Canvas(W, H)
    rnd = random.Random(31)
    for j in range(0, 262):
        for i in range(W):
            c = PAPER[1] if (i // 6) % 2 else PAPER[0]
            if rnd.random() < 0.04:
                c = PAPER[2]
            cv.put(i, j, c)
    cv.rect(0, 0, W, 10, shade(PAPER[0], 0.7))
    cv.rect(0, 254, W, 8, WOOD[1])
    cv.rect(0, 254, W, 1, WOOD[2])
    # the window: night sky and a speck flying off
    cv.rect(118, 60, 58, 70, WHITE)
    cv.rect(121, 63, 52, 64, SKY[2])
    for _ in range(12):
        cv.put(121 + rnd.randrange(52), 63 + rnd.randrange(64), GREY[1])
    cv.rect(146, 63, 2, 64, WHITE)
    cv.rect(121, 94, 52, 2, WHITE)
    cv.rect(160, 72, 5, 2, SILVER[2])
    cv.put(162, 71, VIOLET[2])
    cv.rect(112, 58, 6, 80, CURTAIN[1])
    cv.rect(176, 58, 6, 80, CURTAIN[0])
    cv.rect(110, 54, 74, 4, WOOD[0])
    # pictures on the wall
    for x, y, w, h in ((18, 70, 26, 20), (54, 64, 20, 28), (18, 100, 18, 14)):
        cv.rect(x, y, w, h, WOOD[2])
        noise(cv, rnd, x + 2, y + 2, w - 4, h - 4, [GLASS[0], GLASS[1], GRASS[2]], 0.5)
    # bunting
    for i in range(0, W, 2):
        y = 26 + int(6 * ((i - 96) / 96) ** 2 * -1 + 6)
        cv.put(i, y, INK)
        if i % 12 == 0:
            c = [rgb('#e85a6a'), rgb('#f8d878'), rgb('#5aa8e8'), rgb('#b07ae0')][(i // 12) % 4]
            for k in range(5):
                cv.rect(i + k // 2, y + 1 + k, 5 - k, 1, c)
    # floor
    for j in range(262, H):
        for i in range(W):
            row = (j - 262) // 10
            c = BOARD[1]
            if (j - 262) % 10 == 0 or (i + row * 37) % 48 == 0:
                c = BOARD[0]
            elif rnd.random() < 0.05:
                c = BOARD[2]
            cv.put(i, j, c)
    # a rug in front of the table
    cv.ellipse(96, 330, 70, 26, CURTAIN[0])
    cv.ellipse(96, 330, 64, 22, CURTAIN[1])
    cv.ellipse(96, 330, 50, 14, shade(CURTAIN[1], 1.25))
    return cv


def write(out):
    ending_sheet().img.save(out / 'ending.png')
    home().img.save(out / 'home.png', optimize=True)
    room().img.save(out / 'room.png', optimize=True)
