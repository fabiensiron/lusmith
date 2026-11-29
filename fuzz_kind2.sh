#!/usr/bin/env bash

set -e

count=0

min_decls=10
max_decls=20
min_locals=10
max_locals=30
max_depth=1

bugs=0

max=100

while [ 1 ]; do
  echo "iteration $count"
  # Generate a lustre file
  out="experiments/test_$count.lus"
  echo "Run ./bin/lusmith $out -max-depth $max_depth -min-decls $min_decls -max-decls $max_decls\
        -min-locals $min_locals -max-locals $max_locals -profile profiles/kind2.ini"
  ./bin/lusmith -profile profiles/kind2.ini -min-decls $min_decls -max-decls $max_decls \
                -min-locals $min_locals -max-locals $max_locals -max-depth $max_depth > $out
  echo "Run cd experiments && kind2 profiles/kind2.ini test_$count.lus"

  exit_code=0
  cd experiments && kind2 test_$count.lus || exit_code=$?
  echo "$exit_code"
  cd ..
  if [ $exit_code != "0" ]; then
	  echo "detected bug"
    bugs=$(($bugs+1))
  fi
  if [ $count -eq $max ]; then
    echo "done"
    echo "bugs found: $bugs/$max"
    exit 0
  fi
  count=$((count+1))
  echo "iteration done"
done

