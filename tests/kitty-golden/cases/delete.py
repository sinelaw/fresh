"""Placements deleted by id, by position, and by placement id; the rest
stay."""
from kgp import *

start()
gr("a=t,f=100,i=1,q=2", png(36, 36, lambda x, y: (200, 60, 60)))
gr("a=t,f=100,i=2,q=2", png(36, 36, lambda x, y: (60, 200, 60)))
for row, col in ((1, 1), (1, 10), (6, 1), (6, 10)):
    write(f"\x1b[{row};{col}H")
    gr(f"a=p,i={1 if col == 1 else 2},p={row},C=1,q=2")
write("\x1b[1;20H")
gr("a=p,i=1,p=99,C=1,q=2")
gr("a=d,d=p,x=11,y=7,q=2")  # the image at row 6, column 10
gr("a=d,d=i,i=1,p=99,q=2")  # one placement of image 1
write("\x1b[12;1Hthree left")
done()
