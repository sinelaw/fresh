"""A large image sent in many chunks, then shown twice."""
from kgp import *

start()
image = png(300, 150, lambda x, y: ((x * 3) % 256, (y * 5) % 256, (x * y) % 256))
gr("a=t,f=100,i=5,q=2", image)
gr("a=p,i=5,q=2")
write("\r\n")
gr("a=p,i=5,c=10,r=2,q=2")
write("\r\nend")
done()
