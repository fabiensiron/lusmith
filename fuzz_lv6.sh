#!/usr/bin/env bash

set -e

count=0

min_decls=3
max_decls=10
min_locals=2
max_locals=10
max_depth=1

while [ 1 ]; do
    echo "iteration $count"
    # Generate a lustre file
    out="experiments/test_$count.lus"
    echo "Run ./bin/lusmith $out -max-depth $max_depth -min-decls $min_decls -max-decls $max_decls\
        -min-locals $min_locals -max-locals $max_locals -profile profiles/lv6.ini"
    ./bin/lusmith -profile profiles/lv6.ini -min-decls $min_decls -max-decls $max_decls \
                  -min-locals $min_locals -max-locals $max_locals -max-depth $max_depth > $out
    echo "Run cd experiments && heptc test_$count.lus"
    (cd experiments && lv6 test_$count.lus
     if [ $? != 0 ]; then
	       echo "detected bug"
	       exit 1
     fi)
    count=$((count+1))
    echo "iteration done"
done
