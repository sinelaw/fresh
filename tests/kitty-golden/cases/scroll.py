"""Images scroll with the text, the first one partly off the top."""
from kgp import *

start()
gr("a=T,f=100,q=2", png(120, 72, gradient))
write("\r\n")
for n in range(1, 12):
    write(f"line {n}\r\n")
gr("a=T,f=100,q=2", png(60, 60, lambda x, y: (240, 200, 40)))
write("\r\n")
for n in range(12, 20):
    write(f"line {n}\r\n")
done()
