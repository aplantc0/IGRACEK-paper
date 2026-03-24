#!/bin/sh
# for oak: cols 1,2 -- n and area
for x in *.csv; do
    cut -d , -f 1,2 "$x" > ../clean/"$x"
done
