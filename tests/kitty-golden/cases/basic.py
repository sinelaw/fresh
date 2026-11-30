"""Text, a PNG placed at the cursor, and the text after it: the cursor
moves past the image as the protocol says."""
from kgp import *

start()
write("line one\r\nline two\r\n")
gr("a=T,f=100,q=2", png(90, 54, lambda x, y: (220, 40, 120)))
write("\r\nafter the image\r\n")
done()
