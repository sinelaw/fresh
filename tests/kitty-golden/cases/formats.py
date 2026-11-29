"""RGB, RGBA (with transparency over text) and zlib-compressed data."""
import zlib
from kgp import *

start()
write("RGB:\r\n")
rgb = b"".join(bytes(gradient(x, y)) for y in range(36) for x in range(60))
gr("a=T,f=24,s=60,v=36,q=2", rgb)
write("\r\nRGBA over text:\r\n")
write("XXXXXXXXXXXXXXXXXXXX\r\n" * 2)
write("\x1b[2A")
half = rgba(90, 36, lambda x, y: (40, 200, 90, 255 if x < 45 else 0))
gr("a=T,f=32,s=90,v=36,C=1,q=2", half)
write("\x1b[3B\r\nzlib PNG and zlib RGBA:\r\n")
gr("a=T,f=24,s=60,v=36,o=z,q=2", zlib.compress(rgb))
write(" ")
gr("a=T,f=32,s=45,v=36,o=z,q=2", zlib.compress(half[: 45 * 36 * 4]))
write("\r\nend\r\n")
done()
