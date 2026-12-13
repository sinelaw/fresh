"""Draw with the kitty graphics protocol, as a program in a terminal pane
does: a large image scaled into 36 columns, and an image under text (z=-1).
Then wait, so the pane stays open for the screenshot."""
import base64
import io
import sys
import time
from pathlib import Path
from PIL import Image

def send(img, ctrl):
    buf = io.BytesIO()
    img.save(buf, "PNG")
    data = base64.standard_b64encode(buf.getvalue()).decode()
    first = True
    while data:
        chunk, data = data[:4096], data[4096:]
        more = 1 if data else 0
        c = f"{ctrl},m={more}" if first else f"m={more}"
        sys.stdout.write(f"\x1b_G{c};{chunk}\x1b\\")
        first = False

big = Image.open(Path(__file__).with_name("big.png"))
sys.stdout.write("big image, 36 columns:\r\n")
send(big, "a=T,f=100,q=2,c=36")
sys.stdout.write("\r\n\r\n")

W, H = 600, 150
bg = Image.new("RGBA", (W, H))
px = bg.load()
for y in range(H):
    for x in range(W):
        px[x, y] = (int(80 + 100 * x / W), 40, int(160 - 100 * y / H), 255)
sys.stdout.write("under text:\r\n")
send(bg, "a=T,f=100,q=2,C=1,z=-1")
for line in ["  This text is drawn OVER an image placed with z=-1.",
             "  The image shows through the blank cells around it,",
             "  and the glyphs stay on top."]:
    sys.stdout.write(line + "\r\n")
sys.stdout.flush()
time.sleep(600)
