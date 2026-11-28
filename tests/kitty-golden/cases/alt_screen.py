"""An image on the alternate screen, and one left behind on the main screen
that the alternate screen covers."""
from kgp import *

start()
gr("a=T,f=100,q=2", png(90, 54, lambda x, y: (200, 60, 60)))
write("\x1b[?1049h\x1b[2J\x1b[3;5H")
gr("a=T,f=100,C=1,q=2", png(54, 54, lambda x, y: (60, 200, 200)))
write("\x1b[8;1Halternate screen")
done()
