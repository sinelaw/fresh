"""A frame drawn inside a synchronized update, as mdd does: clear, place,
end the update. The image lands after the clear."""
from kgp import *

start()
write("old text that the frame clears\r\n" * 5)
write("\x1b[?2026h\x1b[H\x1b[J\x1b[2;3H")
gr("a=T,f=100,C=1,q=2", png(90, 54, gradient))
write("\x1b[6;1Hframe text\x1b[?2026l")
done()
