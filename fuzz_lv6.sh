#!/usr/bin/env bash

max=100 #${1:-100}
count=0

min_decls=10
max_decls=20
min_locals=10
max_locals=30
max_depth=10

generated=0
success=0
failed=0

bugs_lusmith=0
bugs_lv6=0
bugs_gcc=0
bugs_clang=0

experiments="$PWD/experiments/lv6"
lusmith="$PWD/bin/lusmith"
profile="$PWD/profiles/lv6.ini"

mkdir -p "$experiments"

# Create a fresh directory for each campaign.
experiments="$experiments/lv6"

bug_report="$experiments/bugs.log"
summary="$experiments/summary.log"

: > "$bug_report"

# Retrieve the last declared Lustre node.

get_main_node() {
    sed -nE \
        's/^[[:space:]]*node[[:space:]]+([a-zA-Z_][a-zA-Z0-9_]*).*/\1/p' \
        "$1" | tail -n 1
}

# Compile all generated C files.

report_bug() {
    local stage="$1"
    local log="$2"

    echo "detected failure: $stage"

    bug_reports+=("$name.lus | $stage | $log")
    bug=1
}

compile_c() {
    local cc="$1"
    local directory="$2"
    local log="$3"
    local status=0

    : > "$log"

    while IFS= read -r -d '' src; do
        "$cc" \
            "-std=c99" \
            -c \
            -I "$directory" \
            "$src" \
            -o "${src%.c}.${cc}.o" \
            >> "$log" 2>&1 || status=1
    done < <(find "$directory" -name '*.c' -print0)

    return "$status"
}

while [ "$count" -lt "$max" ]; do

    name="test_$count"
    directory="$experiments/$name"

    mkdir -p "$directory"

    echo "[$((count + 1))/$max] $name"

    test_failed=0

    # Generate a Lustre program.

    if ! "$lusmith" \
        -profile "$profile" \
        -min-decls "$min_decls" \
        -max-decls "$max_decls" \
        -min-locals "$min_locals" \
        -max-locals "$max_locals" \
        -max-depth "$max_depth" \
        > "$directory/$name.lus" \
        2> "$directory/lusmith.log"
    then
        echo "  Lusmith: FAILED"
        echo "$name: Lusmith" >> "$bug_report"
        ((bugs_lusmith++))
        ((count++))
        continue
    fi

    # Retrieve the main node.

    main=$(get_main_node "$directory/$name.lus")

    if [ -z "$main" ]; then
        echo "  Lusmith: NO MAIN NODE"
        echo "$name: No main node" >> "$bug_report"
        ((bugs_lusmith++))
        ((count++))
        continue
    fi

    ((generated++))

    echo "  Main node: $main"

    echo "$main" > "$directory/main.txt"

    # Compile Lustre to C with Lustre V6.

    if ! (
        cd "$directory" &&
        lv6 "$name.lus" -n "$main" -2c
    ) > "$directory/lv6.log" 2>&1
    then
        echo "  Lustre V6: FAILED"
        echo "$name: Lustre V6 $directory/lv6.log" >> "$bug_report"

        ((bugs_lv6++))
        ((failed++))
        ((count++))
        continue
    fi

    echo "  Lustre V6: OK"

    # Check that C code was actually generated.

    if [ -z "$(find "$directory" -name '*.c' -print -quit)" ]; then
        echo "  Lustre V6: NO C FILE"
        echo "$name: No generated C file" >> "$bug_report"

        ((bugs_lv6++))
        ((failed++))
        ((count++))
        continue
    fi

    # Compile generated C code with GCC.

    if compile_c gcc "$directory" "$directory/gcc.log"; then
        echo "  GCC: OK"
    else
        echo "  GCC: FAILED"
        echo "$name: GCC $directory/gcc.log" >> "$bug_report"

        ((bugs_gcc++))
        test_failed=1
    fi

    # Compile generated C code with Clang.

    if compile_c clang "$directory" "$directory/clang.log"; then
        echo "  Clang: OK"
    else
        echo "  Clang: FAILED"
        echo "$name: CLANG $directory/clang.log" >> "$bug_report"

        ((bugs_clang++))
        test_failed=1
    fi

    # Update statistics.

    if [ "$test_failed" -eq 0 ]; then
        ((success++))
    else
        ((failed++))
    fi

    ((count++))

done

# Print the final summary.

{
    echo
    echo "========================================"
    echo "          LUSTRE V6 FUZZING SUMMARY"
    echo "========================================"
    echo
    echo "Generation attempts : $count"
    echo "Generated programs  : $generated"
    echo "Successful programs : $success"
    echo "Failing programs    : $failed"
    echo
    echo "Lusmith failures    : $bugs_lusmith"
    echo "Lustre V6 failures  : $bugs_lv6"
    echo "GCC failures        : $bugs_gcc"
    echo "Clang failures      : $bugs_clang"
    echo
    echo "========================================"
    echo "              BUG REPORT"
    echo "========================================"
    echo

    if [ -s "$bug_report" ]; then
        cat "$bug_report"
    else
        echo "No failures detected."
    fi

    echo
    echo "Results: $experiments"

} | tee "$summary"

# #!/usr/bin/env bash

# set -e

# count=0

# min_decls=10
# max_decls=20
# min_locals=10
# max_locals=30
# max_depth=1

# bugs=0

# max=100

# while [ 1 ]; do
#     echo "iteration $count"
#     # Generate a lustre file
#     out="experiments/test_$count.lus"
#     echo "Run ./bin/lusmith $out -max-depth $max_depth -min-decls $min_decls -max-decls $max_decls\
#         -min-locals $min_locals -max-locals $max_locals -profile profiles/lv6.ini"
#     ./bin/lusmith -profile profiles/lv6.ini -min-decls $min_decls -max-decls $max_decls \
#                   -min-locals $min_locals -max-locals $max_locals -max-depth $max_depth > $out
#     echo "Run cd experiments && heptc test_$count.lus"
#     exit_code=0
#     cd experiments && lv6 test_$count.lus  || exit_code=$?
#     cd ..
#     if [ $exit_code != "0" ]; then
# 	      echo "detected bug"
#         bugs=$(($bugs+1))
#     fi
#     if [ $count -eq $max ]; then
#         echo "done"
#         echo "bugs found: $bugs/$max"
#         exit 0
#     fi

#     count=$((count+1))
#     echo "iteration done"
# done
