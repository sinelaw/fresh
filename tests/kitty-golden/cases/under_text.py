"""An image below the text (negative z) with text written over it."""
from kgp import *

start()
gr("a=T,f=100,z=-1,C=1,q=2", png(180, 72, gradient))
write("text over the image\r\n\r\nmore text over it")
write("\x1b[6;1Hbelow")
done()
