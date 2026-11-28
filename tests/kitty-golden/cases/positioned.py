"""Images put at explicit positions without moving the cursor (C=1), the
way file managers lay out previews, including overlapping ones."""
from kgp import *

start()
gr("a=t,f=100,i=1,q=2", png(54, 36, lambda x, y: (200, 60, 60)))
gr("a=t,f=100,i=2,q=2", png(54, 36, lambda x, y: (60, 60, 200)))
write("\x1b[3;10H")
gr("a=p,i=1,C=1,q=2")
write("\x1b[4;13H")
gr("a=p,i=2,C=1,z=1,q=2")
write("\x1b[10;40H")
gr("a=p,i=1,C=1,c=12,r=3,q=2")
write("\x1b[20;1Hthe cursor never moved")
done()
