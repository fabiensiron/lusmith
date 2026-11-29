#!/usr/bin/env bash

set -e
shopt -s nullglob

count=0

min_decls=10
max_decls=20
min_locals=10
max_locals=30
max_depth=3

bugs=0
heptagon_bugs=0
gcc_bugs=0
clang_bugs=0

declare -a bug_reports=()

max=100

experiments="experiments/heptagon"

mkdir -p "$experiments"

# Locate the Heptagon C standard library
hept_lib="$(heptc -where)"

# Check dependencies before starting the campaign
for cmd in heptc gcc clang; do
  command -v "$cmd" > /dev/null || {
    echo "Missing dependency: $cmd"
    exit 1
  }
done

report_bug() {
  local stage="$1"
  local log="$2"

  echo "detected failure: $stage"

  bug_reports+=("$name.lus | $stage | $log")
  bug=1
}

compile_c() {
  local cc="$1"
  local src

  for src in "${c_files[@]}"; do
    echo "Run $cc $src"

    "$cc" -std=gnu99 -O2 -c \
      -I "$c_dir" \
      -I "$hept_lib" \
      "$src" \
      -o "${src%.c}.$cc.o" || return 1
  done
}

while [ "$count" -lt "$max" ]; do
  echo "iteration $count"

  name="test_$count"
  out="$experiments/$name.lus"
  c_dir="$experiments/${name}_c"

  bug=0

  # Generate a Lustre file
  ./bin/lusmith \
    -profile profiles/heptagon.ini \
    -min-decls "$min_decls" \
    -max-decls "$max_decls" \
    -min-locals "$min_locals" \
    -max-locals "$max_locals" \
    -max-depth "$max_depth" > "$out"

  # Remove previously generated C files
  rm -rf "$c_dir"

  # Compile with Heptagon
  echo "Run heptc -target c $name.lus"

  if ! (cd "$experiments" && heptc -target c "$name.lus") \
      > "$experiments/$name.heptagon.log" 2>&1; then

    heptagon_bugs=$((heptagon_bugs+1))
    report_bug "Heptagon" "$experiments/$name.heptagon.log"

  else

    c_files=("$c_dir"/*.c)

    # Check that C code has actually been generated
    if [ "${#c_files[@]}" -eq 0 ]; then

      echo "No generated C files found" \
        >> "$experiments/$name.heptagon.log"

      heptagon_bugs=$((heptagon_bugs+1))
      report_bug "Heptagon (missing C code)" \
        "$experiments/$name.heptagon.log"

    else

      # Compile with GCC
      echo "Run GCC on $name"

      if ! compile_c gcc \
          > "$experiments/$name.gcc.log" 2>&1; then

        gcc_bugs=$((gcc_bugs+1))
        report_bug "GCC" "$experiments/$name.gcc.log"
      fi

      # Compile with Clang
      echo "Run Clang on $name"

      if ! compile_c clang \
          > "$experiments/$name.clang.log" 2>&1; then

        clang_bugs=$((clang_bugs+1))
        report_bug "Clang" "$experiments/$name.clang.log"
      fi

    fi
  fi

  bugs=$((bugs+bug))
  count=$((count+1))

  echo "iteration done"
done

# Final summary
{
  echo
  echo "============================================================"
  echo "                 HEPTAGON FUZZING SUMMARY"
  echo "============================================================"

  printf "%-25s %d\n" "Generated programs:" "$count"
  printf "%-25s %d\n" "Successful programs:" "$((count-bugs))"
  printf "%-25s %d\n" "Failing programs:" "$bugs"

  echo "------------------------------------------------------------"

  printf "%-25s %d\n" "Heptagon failures:" "$heptagon_bugs"
  printf "%-25s %d\n" "GCC failures:" "$gcc_bugs"
  printf "%-25s %d\n" "Clang failures:" "$clang_bugs"

  echo "------------------------------------------------------------"
  echo "Detailed bug reports:"
  echo

  if [ "$bugs" -eq 0 ]; then
    echo "No failures found."
  else
    printf '%s\n' "${bug_reports[@]}"
  fi

  echo "============================================================"

} | tee "$experiments/summary.log"

# #!/usr/bin/env bash

# set -e

# count=0

# min_decls=10
# max_decls=20
# min_locals=10
# max_locals=30
# max_depth=5

# bugs=0

# max=100

# while [ 1 ]; do
#   echo "iteration $count"
#   # Generate a lustre file
#   out="experiments/test_$count.lus"
#   echo "Run ./bin/lusmith $out -max-depth $max_depth -min-decls $min_decls -max-decls $max_decls\
#         -min-locals $min_locals -max-locals $max_locals -profile profiles/heptagon.ini"
#   ./bin/lusmith -profile profiles/heptagon.ini -min-decls $min_decls -max-decls $max_decls \
#                 -min-locals $min_locals -max-locals $max_locals -max-depth $max_depth > $out
#   echo "Run cd experiments && heptc test_$count.lus"
#   exit_code=0
#   cd experiments && heptc test_$count.lus || exit_code=$?
#   cd ..
#   if [ $exit_code != "0" ]; then
# 	    echo "detected bug"
#       bugs=$(($bugs+1))
#   fi
#   if [ $count -eq $max ]; then
#       echo "done"
#       echo "bugs found: $bugs/$max"
#       exit 0
#   fi

#   count=$((count+1))
#   echo "iteration done"
# done
