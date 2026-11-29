"""Unicode placeholders: the program writes the cells itself (the way
programs inside tmux show images)."""
from kgp import *

DIACRITICS = "̅̍̎̐̒"
start()
gr("a=t,f=100,i=42,q=2", png(90, 54, gradient))
gr("a=p,U=1,i=42,c=5,r=3,q=2")
write("placeholders:\r\n")
for row in range(3):
    write("\x1b[38;5;42m")
    for col in range(5):
        write("\U0010eeee" + DIACRITICS[row] + DIACRITICS[col])
    write("\x1b[39m\r\n")
write("end")
done()
