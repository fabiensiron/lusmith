#!/usr/bin/env bash

set -e

count=0

min_decls=10
max_decls=20
min_locals=10
max_locals=30
max_depth=1

bugs=0
velus_bugs=0
gcc_bugs=0
clang_bugs=0
clight_bugs=0

max=100

mkdir -p experiments

while [ "$count" -lt "$max" ]; do
  echo "iteration $count"

  name="test_$count"
  # Generate a lustre file
  out="experiments/$name.lus"

  bug=0
  #echo "Run ./bin/lusmith $out -max-depth $max_depth -min-decls $min_decls -max-decls $max_decls\
  #      -min-locals $min_locals -max-locals $max_locals -profile profiles/velus.ini"
  ./bin/lusmith \
      -profile profiles/velus.ini \
      -min-decls "$min_decls" -max-decls "$max_decls" \
      -min-locals "$min_locals" -max-locals "$max_locals" \
      -max-depth "$max_depth" > "$out"
  echo "Run velus -dclight $name.lus"
  rm -f "experiments/$name.light.c"

  if (cd experiments && velus -dclight "$name.lus") \
     > "experiments/$name.velus.log" 2>&1; then

      cp "experiments/$name.light.c" "experiments/$name.c"
      # if ! python3 scripts/clight2c.py \
      #             "experiments/$name.light.c" \
      #             > "experiments/$name.c" 2>&1; then
      #     echo "detected clight2c bug"
      #     clight_bugs=$((clight_bugs+1))
      #     bug=1
      # fi

      # Compile the generated code with GCC
      echo "Run gcc $name.c"

      if ! gcc -std=c99 -O2 -c \
           "experiments/$name.c" \
           -o "experiments/$name.gcc.o" \
           > "experiments/$name.gcc.log" 2>&1; then

          echo "detected GCC compilation failure"
          gcc_bugs=$((gcc_bugs+1))
          bug=1
      fi
      # Compile the generated C code with Clang
      echo "Run clang $name.c"

      if ! clang -std=c99 -O2 -c \
           "experiments/$name.c" \
           -o "experiments/$name.clang.o" \
           > "experiments/$name.clang.log" 2>&1; then

          echo "detected Clang compilation failure"
          clang_bugs=$((clang_bugs+1))
          bug=1
      fi
  else
      echo "detected Vélus compilation failure"
      velus_bugs=$((velus_bugs+1))
      bug=1
  fi
  bugs=$((bugs+bug))
  count=$((count+1))

  echo "iteration done"
done

# Final summary
{
    echo
    echo "============================================================"
    echo "                     FUZZING SUMMARY"
    echo "============================================================"

    printf "%-25s %d\n" "Generated programs:" "$count"
    printf "%-25s %d\n" "Successful programs:" "$((count-bugs))"
    printf "%-25s %d\n" "Failing programs:" "$bugs"

    echo "------------------------------------------------------------"

    printf "%-25s %d\n" "Velus failures:" "$velus_bugs"
    printf "%-25s %d\n" "Clight2C failures:" "$clight_bugs"
    printf "%-25s %d\n" "GCC failures:" "$gcc_bugs"
    printf "%-25s %d\n" "Clang failures:" "$clang_bugs"

    echo "------------------------------------------------------------"
    echo "Detailed bug reports:"
    echo

    if [ "$bugs" -eq 0 ]; then
        echo "No bugs found."
    else
        printf '%s\n' "${bug_reports[@]}"
    fi

    echo "============================================================"

} | tee experiments/summary.log
