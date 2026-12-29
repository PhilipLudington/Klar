#!/bin/bash
# LLVM IR checks for run-native-tests.sh, which sources this file (Debt 47).
# Each block compiles a test/native program to LLVM IR and checks what an exit code
# cannot show. Add a new IR check here.
#
# Uses the runner's KLAR, TEST_DIR and BUILD_DIR, and adds to its PASSED, FAILED and
# FAILURES. Not run on its own.

# Trap lowering (Bug 73): every runtime check's failure block must call
# llvm.trap before its `unreachable`. A bare `unreachable` is undefined
# behavior: aarch64 Linux emits no instruction for it, so a failed check falls
# through into whatever code follows (array_bounds hung there), and the
# optimizer may delete the check outright. test/native/runtime_traps.kl reaches
# each kind of check; this compiles it to LLVM IR (no link) and reads the IR.
trap_name="runtime_trap_lowering"
trap_dir="$BUILD_DIR/klar_trap_ir_$$"
mkdir -p "$trap_dir"
trap_ir="$trap_dir/runtime_traps.ll"
( cd "$trap_dir" && "$KLAR" build "$TEST_DIR/runtime_traps.kl" -c -o "$trap_dir/runtime_traps.o" --emit-llvm >/dev/null 2>&1 )
if [ -f "$trap_ir" ]; then
    # Pair each failure-block label with its first instruction.
    trap_blocks=$(awk '
        /^[A-Za-z_.0-9]*(fail|trap|failed)[0-9]*:/ { label = $1; next }
        label != "" && NF > 0 { print label " " $0; label = "" }
    ' "$trap_ir")
    trap_total=$(printf '%s\n' "$trap_blocks" | grep -c . || true)
    trap_bare=$(printf '%s\n' "$trap_blocks" | grep -v "call void @llvm.trap()" | grep -c . || true)
    # Every kind of check must still reach the IR, and the fixture's block count
    # must not drop: a failure block that disappears is a check that was lost
    # (Debt 6). Raise the floor when runtime_traps.kl gains a site.
    TRAP_BLOCK_FLOOR=33
    trap_missing=""
    for kind in bounds.fail list.bounds.fail set.fail overflow_trap div.fail unwrap.fail unwrap_err.fail match.failed; do
        if ! printf '%s\n' "$trap_blocks" | awk -v k="$kind" '{ l = $1; sub(/[0-9]*:$/, "", l); if (l == k) f = 1 } END { exit !f }'; then
            trap_missing="$trap_missing $kind"
        fi
    done
    if [ "$trap_bare" -eq 0 ] && [ "$trap_total" -ge "$TRAP_BLOCK_FLOOR" ] && [ -z "$trap_missing" ]; then
        echo "✓ $trap_name ($trap_total failure blocks trap)"
        PASSED=$((PASSED + 1))
    else
        if [ "$trap_bare" -ne 0 ]; then
            trap_why="$trap_bare of $trap_total failure blocks do not call llvm.trap"
        elif [ -n "$trap_missing" ]; then
            trap_why="no failure block for:$trap_missing"
        else
            trap_why="$trap_total failure blocks, fewer than $TRAP_BLOCK_FLOOR"
        fi
        echo "✗ $trap_name ($trap_why)"
        printf '%s\n' "$trap_blocks" | grep -v "call void @llvm.trap()" | head -5 | sed 's/^/  /'
        FAILED=$((FAILED + 1))
        if [ -n "$FAILURES" ]; then
            FAILURES="$FAILURES,"
        fi
        FAILURES="$FAILURES\"$trap_name: $trap_why\""
    fi
else
    echo "✗ $trap_name (runtime_traps.kl did not compile to LLVM IR)"
    FAILED=$((FAILED + 1))
    if [ -n "$FAILURES" ]; then
        FAILURES="$FAILURES,"
    fi
    FAILURES="$FAILURES\"$trap_name: runtime_traps.kl did not compile to LLVM IR\""
fi
rm -rf "$trap_dir"

# Cell drop (Bug 106): a Cell#[T] is stack storage, so no Cell variable may be
# dropped through klar_rc_drop, which reads a refcount header 16 bytes before the
# pointer and frees it. test/native/cell_shapes.kl binds five Cells and one Rc;
# its IR must call klar_rc_drop exactly once, for the Rc.
cell_name="cell_drop_lowering"
cell_dir="$BUILD_DIR/klar_cell_ir_$$"
mkdir -p "$cell_dir"
cell_ir="$cell_dir/cell_shapes.ll"
( cd "$cell_dir" && "$KLAR" build "$TEST_DIR/cell_shapes.kl" -c -o "$cell_dir/cell_shapes.o" --emit-llvm >/dev/null 2>&1 )
if [ -f "$cell_ir" ]; then
    cell_drops=$(grep -c "call void @klar_rc_drop(" "$cell_ir" || true)
    if [ "$cell_drops" -eq 1 ]; then
        echo "✓ $cell_name (only the Rc is dropped as an Rc)"
        PASSED=$((PASSED + 1))
    else
        cell_why="$cell_drops klar_rc_drop calls, expected 1 (the Rc only)"
        echo "✗ $cell_name ($cell_why)"
        FAILED=$((FAILED + 1))
        if [ -n "$FAILURES" ]; then
            FAILURES="$FAILURES,"
        fi
        FAILURES="$FAILURES\"$cell_name: $cell_why\""
    fi
else
    echo "✗ $cell_name (cell_shapes.kl did not compile to LLVM IR)"
    FAILED=$((FAILED + 1))
    if [ -n "$FAILURES" ]; then
        FAILURES="$FAILURES,"
    fi
    FAILURES="$FAILURES\"$cell_name: cell_shapes.kl did not compile to LLVM IR\""
fi
rm -rf "$cell_dir"

# Rc/Arc allocation size (Bug KL-5Z3F): Rc.new and Arc.new store the whole value in
# the block they allocate, so the size they ask for must be the value's own. macOS
# rounds small blocks up and hides an overrun, so this reads the IR of
# test/native/rc_arc_alloc_size.kl: every allocation in it, in source order, as
# "<kind> <size> <align>".
rcsize_name="rc_arc_alloc_lowering"
rcsize_dir="$BUILD_DIR/klar_rcsize_ir_$$"
mkdir -p "$rcsize_dir"
rcsize_ir="$rcsize_dir/rc_arc_alloc_size.ll"
( cd "$rcsize_dir" && "$KLAR" build "$TEST_DIR/rc_arc_alloc_size.kl" -c -o "$rcsize_dir/rc_arc_alloc_size.o" --emit-llvm >/dev/null 2>&1 )
rcsize_want="rc 17 1, rc 12 4, rc 12 4, rc 24 8, rc 1 1, rc 4 4, arc 24 8, arc 12 4, arc 32 8, arc 17 1, arc 1 1"
if [ -f "$rcsize_ir" ]; then
    rcsize_got=$(sed -nE 's/.*call ptr @klar_(a?rc)_alloc\(i64 ([0-9]+), i64 ([0-9]+)\).*/\1 \2 \3/p' "$rcsize_ir" \
        | awk 'NR > 1 { printf ", " } { printf "%s", $0 }')
    rcsize_why="allocations are [$rcsize_got], expected [$rcsize_want]"
else
    rcsize_got=""
    rcsize_why="rc_arc_alloc_size.kl did not compile to LLVM IR"
fi
if [ "$rcsize_got" = "$rcsize_want" ]; then
    echo "✓ $rcsize_name (every block is the size of its value)"
    PASSED=$((PASSED + 1))
else
    echo "✗ $rcsize_name ($rcsize_why)"
    FAILED=$((FAILED + 1))
    if [ -n "$FAILURES" ]; then
        FAILURES="$FAILURES,"
    fi
    FAILURES="$FAILURES\"$rcsize_name: $rcsize_why\""
fi
rm -rf "$rcsize_dir"

# Enum payload offsets (Bug 34): each element of a tuple payload is stored at its
# aligned offset in the payload bytes. A multi-element payload cannot be read back
# in a match yet, so this reads the IR of test/native/enum_payload_layout.kl:
# `Pair::V(7, 99)` must store its i64 at offset 8 and `Pair::C('x', 42)` its i32
# at offset 4, not at the 1 a running sum of 1-byte sizes gives.
layout_name="enum_payload_offsets"
layout_dir="$BUILD_DIR/klar_layout_ir_$$"
mkdir -p "$layout_dir"
layout_ir="$layout_dir/enum_payload_layout.ll"
( cd "$layout_dir" && "$KLAR" build "$TEST_DIR/enum_payload_layout.kl" -c -o "$layout_dir/enum_payload_layout.o" --emit-llvm >/dev/null 2>&1 )
if [ -f "$layout_ir" ]; then
    # Pair each payload store with the byte offset of the GEP that names its slot.
    layout_stores=$(awk '
        /%enum\.payload\.(elem|field)[0-9]* = getelementptr i8,/ { off[$1] = $NF; next }
        /^ *store / && /%enum\.payload\.(elem|field)[0-9]*,/ {
            p = $0; sub(/.*ptr /, "", p); sub(/,.*/, "", p)
            print $2, $3, off[p]
        }
    ' "$layout_ir" | tr -d ',')
    layout_missing=""
    for want in "i64 99 8" "i32 42 4"; do
        if ! printf '%s\n' "$layout_stores" | grep -qx "$want"; then
            layout_missing="$layout_missing [$want]"
        fi
    done
    if [ -z "$layout_missing" ]; then
        echo "✓ $layout_name (tuple payload elements sit at aligned offsets)"
        PASSED=$((PASSED + 1))
    else
        layout_why="no payload store at type/value/offset:$layout_missing"
        echo "✗ $layout_name ($layout_why)"
        printf '%s\n' "$layout_stores" | sed 's/^/  /'
        FAILED=$((FAILED + 1))
        if [ -n "$FAILURES" ]; then
            FAILURES="$FAILURES,"
        fi
        FAILURES="$FAILURES\"$layout_name: $layout_why\""
    fi
else
    echo "✗ $layout_name (enum_payload_layout.kl did not compile to LLVM IR)"
    FAILED=$((FAILED + 1))
    if [ -n "$FAILURES" ]; then
        FAILURES="$FAILURES,"
    fi
    FAILURES="$FAILURES\"$layout_name: enum_payload_layout.kl did not compile to LLVM IR\""
fi
rm -rf "$layout_dir"

# Entry-block allocas (Bug 5): an `alloca` outside a function's entry block takes
# fresh stack space each time it runs, freed only when the function returns, so one
# inside a loop body grows the stack every iteration. This reads the IR of
# test/native/loop_stack_temporaries.kl and loop_stack_methods.kl, whose loops call
# builtins, List, array and string methods, and requires every `alloca` to sit in
# its function's first block.
alloca_name="alloca_entry_block"
alloca_dir="$BUILD_DIR/klar_alloca_ir_$$"
mkdir -p "$alloca_dir"
for alloca_src in loop_stack_temporaries loop_stack_methods; do
    alloca_ir="$alloca_dir/$alloca_src.ll"
    ( cd "$alloca_dir" && "$KLAR" build "$TEST_DIR/$alloca_src.kl" -c -o "$alloca_dir/$alloca_src.o" --emit-llvm >/dev/null 2>&1 )
    if [ -f "$alloca_ir" ]; then
        # Block 0 is the function's first block; each later label starts another.
        alloca_counts=$(awk '
            /^define / { infn = 1; blk = 0; seen = 0; next }
            /^}/ { infn = 0; next }
            !infn { next }
            /^[A-Za-z_.0-9]+:/ { if (seen) blk++; seen = 1; next }
            NF > 0 { seen = 1 }
            /= alloca / { total++; if (blk > 0) outside++ }
            END { printf "%d %d\n", total, outside }
        ' "$alloca_ir")
        alloca_total=${alloca_counts% *}
        alloca_outside=${alloca_counts#* }
        if [ "$alloca_total" -gt 0 ] && [ "$alloca_outside" -eq 0 ]; then
            echo "✓ $alloca_name: $alloca_src ($alloca_total allocas, all in entry blocks)"
            PASSED=$((PASSED + 1))
            continue
        fi
        alloca_why="$alloca_src: $alloca_outside of $alloca_total allocas outside an entry block"
    else
        alloca_why="$alloca_src.kl did not compile to LLVM IR"
    fi
    echo "✗ $alloca_name ($alloca_why)"
    FAILED=$((FAILED + 1))
    if [ -n "$FAILURES" ]; then
        FAILURES="$FAILURES,"
    fi
    FAILURES="$FAILURES\"$alloca_name: $alloca_why\""
done
rm -rf "$alloca_dir"
