"""A placement relative to another: it follows its parent."""
from kgp import *

start()
gr("a=t,f=100,i=1,q=2", png(72, 36, lambda x, y: (200, 60, 60)))
gr("a=t,f=100,i=2,q=2", png(36, 36, lambda x, y: (60, 60, 200)))
write("\x1b[4;6H")
gr("a=p,i=1,p=1,C=1,q=2")
gr("a=p,i=2,p=1,P=1,Q=1,H=10,V=2,q=2")
write("\x1b[12;1Hrelative")
done()
