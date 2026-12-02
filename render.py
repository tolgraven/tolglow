import json
from functools import lru_cache
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

ROOT = Path(__file__).resolve().parent
BACKGROUND = '#13191a'
ROW_A = '#1c2526'
ROW_B = '#182021'
TEXT = '#f1f3eb'
MUTED = '#abb8b4'
GREEN = '#8ed3b2'
AMBER = '#e8bb7c'
RULE = '#354747'
COLUMNS = [32, 132, 326, 390, 467, 553, 632, 788]
HEADERS = ['Executor', 'Observed checkpoint', 'Close', 'Detach', 'Retiring', 'Closing', 'Old wait', 'Revised wait']


@lru_cache(maxsize=None)
def font(size, bold=False):
    family = 'DejaVuSans-Bold.ttf' if bold else 'DejaVuSans.ttf'
    return ImageFont.truetype(family, size)


def load_trace():
    capture = json.loads((ROOT / 'retirement-trace.json').read_text())
    rows = capture['rows']
    assert [(row['pool'], row['phase']) for row in rows] == [
        ('closed', 'close-held'), ('closed', 'task-returned'),
        ('full', 'close-held'), ('full', 'task-returned'),
    ]
    for row in rows:
        assert row['rejected-starts'] == 1 and row['samples-run'] == 0
        assert row['close-calls'] == row['detach-calls'] == 1
    return capture['java'].split('.', 1)[0], rows


def draw_frame(java, rows):
    image = Image.new('RGB', (950, 374), BACKGROUND)
    draw = ImageDraw.Draw(image)

    def write(x, y, label, size, color=TEXT, bold=False):
        draw.text((x, y), str(label), font=font(size, bold), fill=color)

    write(29, 21, 'Query retirement test waits for cleanup', 27, bold=True)
    write(30, 65, f'Controlled Java {java} trace · one refused start and zero samples run per executor', 16, MUTED)
    for x, header in zip(COLUMNS, HEADERS):
        write(x, 111, header, 15, MUTED, bold=True)
    draw.line((28, 137, 922, 137), fill=RULE, width=1)

    for ordinal, row in enumerate(rows):
        y = 145 + ordinal * 39 + (9 if ordinal >= 2 else 0)
        draw.rounded_rectangle((24, y, 926, y + 34), radius=4, fill=ROW_A if ordinal % 2 == 0 else ROW_B)
        waiting = not row['fixed-wait-ready']
        checkpoint = 'Close callback held' if row['phase'] == 'close-held' else 'Retirement returned'
        if row['old-wait-ready']:
            early = not row['old-empty-assertion']
            previous = 'Ready too soon' if early else 'Ready'
            old_color = AMBER if early else GREEN
        else:
            previous, old_color = 'Waiting', MUTED
        cells = [row['pool'].capitalize(), checkpoint,
                 row['close-calls'], row['detach-calls'], row['retiring'], row['closing'], previous,
                 'Waiting' if waiting else 'Ready']
        colors = [TEXT, TEXT, TEXT, TEXT, AMBER if row['retiring'] else GREEN,
                  MUTED, old_color, MUTED if waiting else GREEN]
        for col, (x, label, color) in enumerate(zip(COLUMNS, cells, colors)):
            write(x, y + 7, label, 15, color, bold=col in (4, 6, 7))

    draw.line((28, 317, 922, 317), fill=RULE, width=1)
    write(30, 333, 'The close count rises inside the callback. The retirement task returns after clearing the entry.',
          15, MUTED)
    return image


def main():
    java, rows = load_trace()
    frames = [draw_frame(java, rows[:n]) for n in range(1, len(rows) + 1)]
    frames[-1].save(ROOT / 'query-retirement.png', optimize=True)
    frames[0].save(ROOT / 'query-retirement.gif', save_all=True, append_images=frames[1:],
                   duration=[1400, 1300, 1400, 2700], loop=0, disposal=2, optimize=True)


if __name__ == '__main__':
    main()
