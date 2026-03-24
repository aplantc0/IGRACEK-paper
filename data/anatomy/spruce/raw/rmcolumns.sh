#!/bin/sh
# for spruce: cols 1,3 -- n and length
for x in *.csv; do
    cut -d , -f 1,3 "$x" > ../clean/"$x"
done
