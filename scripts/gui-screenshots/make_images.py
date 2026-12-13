"""Write the pictures the GUI check shows: big.png (1600x1000, fine stripes
that alias if scaled down without mipmaps) and small.png (a gradient with a
transparent hole), into the directory given as the only argument."""
import sys
from pathlib import Path
from PIL import Image, ImageDraw

out = Path(sys.argv[1])

W, H = 1600, 1000
big = Image.new("RGB", (W, H), (20, 20, 40))
d = ImageDraw.Draw(big)
for i in range(0, W, 6):
    d.line((i, 0, i, H), fill=(60, 60, 110), width=2)
for r in range(480, 0, -40):
    t = r / 480
    d.ellipse((W / 2 - r * 1.4, H / 2 - r, W / 2 + r * 1.4, H / 2 + r),
              fill=(int(255 * t), int(120 + 100 * (1 - t)), int(255 * (1 - t))))
d.rectangle((60, 60, 420, 200), fill=(255, 255, 255))
big.save(out / "big.png")

W, H = 240, 96
small = Image.new("RGBA", (W, H))
px = small.load()
for y in range(H):
    for x in range(W):
        hole = (x - W / 2) ** 2 + (y - H / 2) ** 2 < 30 ** 2
        px[x, y] = (0, 0, 0, 0) if hole else (int(255 * x / W), 80, int(255 * y / H), 255)
small.save(out / "small.png")
