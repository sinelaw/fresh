#!/bin/sh
# kitten icat, kitty's own image tool: it detects support by querying the
# terminal and sends the image the way it chooses.
printf '\033[?25l\033[2J\033[H'
kitten icat --align left --transfer-mode=stream "$(dirname "$0")/../fixtures/picture.png"
printf 'after icat'
echo done > "$1"
sleep 3600
