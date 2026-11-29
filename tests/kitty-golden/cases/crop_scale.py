"""Source rectangles, sizes in cells, and one size following the image's
aspect ratio."""
from kgp import *

start()
gr("a=t,f=100,i=7,q=2", png(80, 40, gradient))
write("whole, then cropped:\r\n")
gr("a=p,i=7,q=2")
write("  ")
gr("a=p,i=7,x=20,y=10,w=40,h=20,q=2")
write("\r\nscaled to 20x4 cells:\r\n")
gr("a=p,i=7,c=20,r=4,q=2")
write("\r\n10 columns, rows by aspect:\r\n")
gr("a=p,i=7,c=10,q=2")
write("\r\nend\r\n")
done()
