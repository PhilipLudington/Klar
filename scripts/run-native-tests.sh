#!/bin/bash
# AirTower test wrapper for Klar native compilation tests
# Compiles and runs test/native/*.kl files
#
# Test conventions:
#   - "// Expected: build-error" in first 5 lines = test should fail to compile
#   - "// Requires: c-helper" in first 5 lines = test needs external C library
#   - "// Skip: native-tests" in first 5 lines = skip (handled by different runner)
#   - "// Expected: trap" in first 5 lines = a runtime check must stop the program
#     through llvm.trap: SIGILL (exit 132, x86) or SIGTRAP (133, arm64) on POSIX, so
#     a segfault or a SIGFPE from a bare `sdiv` does not pass; any non-zero exit on
#     Windows, where Git Bash reports the exception code's low byte.

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
RESULTS_FILE="$SCRIPT_DIR/.native-test-results.json"
KLAR="$SCRIPT_DIR/zig-out/bin/klar"
TEST_DIR="$SCRIPT_DIR/test/native"
HELPER_C="$TEST_DIR/ffi/helper.c"

# Cross-platform temp directory for test artifacts
BUILD_DIR="$SCRIPT_DIR/build"
mkdir -p "$BUILD_DIR"

# The file tests write to /tmp. A native Windows program reads that as \tmp on the current
# drive, which Git Bash's own /tmp is not, so make it.
if [[ "$OS" == "Windows_NT" ]]; then
    mkdir -p "$(cygpath -u "$(cd "$SCRIPT_DIR" && pwd -W | cut -c1-2)/tmp")"
fi

# Ensure compiler is built
if [ ! -f "$KLAR" ]; then
    echo "Building Klar compiler first..."
    cd "$SCRIPT_DIR" && zig build || exit 1
fi

# Build C helper library if helper.c exists
if [ -f "$HELPER_C" ]; then
    if [[ "$OS" == "Windows_NT" ]]; then
        # MSVC toolchain: cl.exe + lib.exe
        # Use MSYS_NO_PATHCONV to prevent Git Bash from mangling /Fo and /OUT: paths
        HELPER_C_WIN="$(cygpath -w "$HELPER_C")"
        OBJ_WIN="$(cygpath -w "$BUILD_DIR/klarhelper.obj")"
        LIB_WIN="$(cygpath -w "$BUILD_DIR/klarhelper.lib")"
        MSYS_NO_PATHCONV=1 cl.exe /nologo /c "$HELPER_C_WIN" /Fo"$OBJ_WIN" || echo "Warning: cl.exe compile failed"
        MSYS_NO_PATHCONV=1 lib.exe /NOLOGO /OUT:"$LIB_WIN" "$OBJ_WIN" || echo "Warning: lib.exe failed"
        rm -f "$BUILD_DIR/klarhelper.obj"
        if [ -f "$BUILD_DIR/klarhelper.lib" ]; then
            echo "Built C helper library: $BUILD_DIR/klarhelper.lib"
        else
            echo "Warning: C helper library was not built"
        fi
    else
        cc -c "$HELPER_C" -o "$BUILD_DIR/klarhelper.o" 2>/dev/null
        ar rcs "$BUILD_DIR/libklarhelper.a" "$BUILD_DIR/klarhelper.o" 2>/dev/null
        rm -f "$BUILD_DIR/klarhelper.o"
    fi
fi

PASSED=0
FAILED=0
FAILURES=""

# Per-test run timeout, so one hanging binary is one failure instead of a hung
# job (the Linux ARM64 CI job sat 98 minutes on array_bounds). GNU timeout is
# `timeout` on Linux and Git Bash and `gtimeout` from Homebrew coreutils on
# macOS; `--version` tells it apart from Windows' own timeout.exe. Without
# either, tests run untimed as before.
NATIVE_TEST_TIMEOUT="${NATIVE_TEST_TIMEOUT:-60}"
RUN_TIMEOUT=""
if timeout --version >/dev/null 2>&1; then
    TIMEOUT_CMD="timeout"
elif gtimeout --version >/dev/null 2>&1; then
    TIMEOUT_CMD="gtimeout"
fi
# -k: a binary that ignores SIGTERM is killed 5s later instead of hanging the job.
if [ -n "${TIMEOUT_CMD:-}" ]; then
    RUN_TIMEOUT="$TIMEOUT_CMD -k 5 $NATIVE_TEST_TIMEOUT"
fi

# A run timed out: 124 when SIGTERM ended it, 137 when the -k SIGKILL did.
is_timeout_exit() {
    [ -n "$RUN_TIMEOUT" ] && { [ "$1" -eq 124 ] || [ "$1" -eq 137 ]; }
}

# Check if test expects a runtime trap (looks in first 5 lines)
expects_trap() {
    head -5 "$1" | grep -q "// Expected: trap"
}

# Did the exit code come from a trap? See "// Expected: trap" above.
is_trap_exit() {
    if [[ "$OS" == "Windows_NT" ]]; then
        [ "$1" -ne 0 ]
    else
        [ "$1" -eq 132 ] || [ "$1" -eq 133 ]
    fi
}

# Did the test exit with what get_expected names? "any" accepts every code. "abort" is
# SIGABRT (134) on POSIX and any non-zero exit on Windows, as for a trap.
is_expected_exit() {
    case "$1" in
        any) true ;;
        abort) if [[ "$OS" == "Windows_NT" ]]; then [ "$2" -ne 0 ]; else [ "$2" -eq 134 ]; fi ;;
        *) [ "$2" -eq "$1" ] ;;
    esac
}

# Check if test expects a build error (looks in first 5 lines)
expects_build_error() {
    head -5 "$1" | grep -q "// Expected: build-error"
}

# Check if test requires external C helper library
requires_c_helper() {
    head -5 "$1" | grep -q "// Requires: c-helper"
}

# Extract -l flags from "// Requires: -lXXX" comments in first 5 lines
get_link_flags() {
    head -5 "$1" | grep '// Requires:' | grep -o -- '-l[^ ]*' | tr '\n' ' '
}

# Check if test should be skipped (handled by different runner or platform-specific)
should_skip() {
    head -5 "$1" | grep -q "// Skip: native-tests" && return 0
    if [[ "$OS" == "Windows_NT" ]]; then
        head -5 "$1" | grep -q "// Skip: windows" && return 0
    else
        head -5 "$1" | grep -q "// Requires: windows" && return 0
    fi
    return 1
}

# Get expected result for a test: its exit code, "abort" or "any" (is_expected_exit)
get_expected() {
    case "$1" in
        arith) echo 50 ;;
        call) echo 42 ;;
        early_return) echo 162 ;;
        hello) echo 42 ;;
        local_vars) echo 19 ;;
        many_params) echo 36 ;;
        nested_calls) echo 15 ;;
        recursive_deep) echo 42 ;;
        return_types) echo 42 ;;
        tuple) echo 42 ;;  # 10 + 32 = 42
        async_await_basic) echo 0 ;;
        async_await_failed_error) echo 1 ;;
        async_await_pending_error) echo 1 ;;
        array) echo 42 ;;  # 10 + 20 + 12 = 42
        optional_some) echo 42 ;;  # Force unwrap Some(42)
        optional_unwrap) echo 42 ;;  # Force unwrap Some(42)
        optional_coalesce) echo 99 ;;  # None ?? 99 = 99
        optional_coalesce_some) echo 42 ;;  # Some(42) ?? 99 = 42
        optional_propagate) echo 52 ;;  # ? on Optional: 42 + 10 = 52
        result_propagate) echo 52 ;;  # ? on Result: 42 + 10 = 52
        result_propagate_simple) echo 42 ;;  # Simpler ? on Result test
        result_propagate_string) echo 43 ;;  # ? on Result#[i32, string] (sret)
        result_propagate_string_err) echo 0 ;;  # ? on Result#[String, String] (droppable sret)
        return_none) echo 0 ;;  # return None in fn -> ?T
        string_as_str_safe) echo 0 ;;  # as_str() returns safe copy
        string_enum_cross_module) echo 0 ;;  # string from enum payload (Bug 5)
        saturating_add) echo 0 ;;  # +| clamps at INT_MAX/INT_MIN
        saturating_sub) echo 0 ;;  # -| clamps at INT_MAX/INT_MIN
        saturating_mul) echo 0 ;;  # *| clamps at INT_MAX/INT_MIN
        wrapping_add) echo 0 ;;  # +% wraps on overflow
        wrapping_sub) echo 0 ;;  # -% wraps on overflow
        wrapping_mul) echo 0 ;;  # *% wraps on overflow
        test_blocks_ignore_type_errors) echo 77 ;;
        test_blocks_ignore_runtime_failures) echo 78 ;;
        list_last) echo 42 ;;
        list_pop) echo 42 ;;
        list_push_literal_width) echo 0 ;;  # push stores a literal at the element's width (Bug 79)
        channel_send_literal_width) echo 0 ;;  # send stores a literal at the element's width (Bug 79)
        hint_reach_literal_width) echo 0 ;;  # a hint never reaches a nested literal (Bug 79)
        channel_param_endpoints) echo 0 ;;  # send/recv/close through a Sender/Receiver parameter (Bug 83)
        channel_field_endpoints) echo 0 ;;  # send/recv through a struct or tuple field (Bug 86)
        channel_alias_endpoints) echo 0 ;;  # send/recv through an aliased endpoint type (Bug 87)
        channel_index_endpoints) echo 0 ;;  # send/recv through an index or a for binding (Bug 90)
        type_alias_lowering) echo 0 ;;  # an alias lowers as the type it names (Bug 89)
        type_alias_readers) echo 0 ;;  # struct and unsigned aliases read as their targets (Bug 89)
        type_alias_declarations) echo 0 ;;  # var, method, ref and string alias declarations (Bug 89)
        none_hint_width) echo 0 ;;  # a bare None under a tuple or push hint takes the optional's layout (Bug 84)
        unsigned_index_and_division) echo 0 ;;  # unsigned index and division keep their own semantics (Bugs 74, 75)
        unsigned_operand_sources) echo 0 ;;  # a field or element operand keeps its unsigned semantics (Bugs 74, 75 qa-fix)
        array_to_slice_coercion) echo 0 ;;  # any array stored into a slice becomes { ptr, len } (Bug 97)
        deref_compound_assign) echo 0 ;;  # every op= through an inout reference (Bug 99)
        ref_inout) echo 0 ;;  # i64 above 2^32 read and interpolated through a reference (Debt 24)
        float_compound_assign) echo 0 ;;  # every op= on an f64 computes the right value (Bug 117)
        cell_basic) echo 42 ;;  # get() after set() into a second let (Bug 106)
        cell_shapes) echo 0 ;;  # Cell in let, var, alias and block bindings (Bug 106)
        meta_pure_generic) echo 0 ;;  # apply#[T](f: fn(T) -> T, x) calls f (Bug 107)
        generic_byval_params) echo 0 ;;  # byval closure and struct params of a generic fn (Bug 107)
        generic_byval_sret) echo 0 ;;  # byval params of a generic fn that returns through sret (Bug 107)
        string_drop) echo 0 ;;  # a dropped String is empty and reusable (Bug 108)
        fn_typed_param_calls) echo 0 ;;  # calls through fn-typed params and lets use their signature (Bug 113)
        closure_struct_param) echo 0 ;;  # a closure's struct and fn-typed params keep their metadata (Bug 114)
        list_string_drop) echo 42 ;;
        list_index_assign) echo 42 ;;
        list_nested_basic) echo 42 ;;
        env_get_set) echo 42 ;;
        fs_stat) echo 42 ;;
        process_run) echo 42 ;;
        process_run_args) echo 0 ;;  # each arg reaches the command whole, no shell (Bug 44)
        timestamp_now) echo 42 ;;
        result_tuple_string_helper) echo 42 ;;
        int_literal_bases) echo 0 ;;
        string_escape_hex_unicode) echo 0 ;;
        process_spawn_windows) echo 0 ;;
        string_data_to_string) echo 0 ;;  # String.to_string() is an independent copy (Bug 118)
        enum_payload_layout) echo 0 ;;  # char and struct payloads read back whole (Bug 34)
        loop_stack_temporaries) echo 0 ;;  # 200,000 loop iterations in constant stack (Bug 5)
        loop_stack_methods) echo 0 ;;  # array and string methods in a loop (Bug 5)
        cell_loop_identity) echo 0 ;;  # each Cell made in a loop keeps its own value
        rc_arc_alloc_size) echo 0 ;;  # Rc.new and Arc.new of values over 8 bytes (Bug KL-5Z3F)
        control_flow_if) echo 0 ;;  # if/else chains take the right branch (KL-FU6U)
        control_flow_match) echo 0 ;;  # integer patterns and the _ wildcard (KL-FU6U)
        control_flow_while_loop) echo 0 ;;  # while, loop, break and continue (KL-FU6U)
        # return 42 when every check passed (Debt 34)
        arc_drop|assoc_type_generic|assoc_type_with_bounds|bufreader_basic|bufreader_readline|\
        bufwriter_basic|comptime_block|comptime_struct|extern_fn_basic|extern_fn_call|\
        extern_fn_out|extern_fn_variadic|file_error|file_read_buffer|file_write|for_array|\
        for_range|for_slice|generic_enum|generic_struct|generic_struct_method|io_generic|\
        iter_trait_basic|list_basic|list_clone|list_drop|list_recursive_pass|list_shared_push|\
        list_with_capacity|map_shared_insert|nested_struct_field|optional_expect|range_basic|\
        range_inclusive|rc_drop|read_trait_basic|ref_addr|ref_self_generic|ref_self_method|\
        result_expect|result_ok|result_unwrap_ok|self_type_impl|slice_in_struct|stdin_basic|\
        stdout_basic|string_interp|string_shared_push|struct|struct_method|struct_order|\
        struct_param|struct_static_method|\
        test_assert_pass|test_block_skipped_by_build_and_run|trait_basic|trait_bounds|\
        trait_default|trait_inheritance|trait_method_inout_bounds|trait_method_ref_bounds|\
        trait_method_through_bounds|trait_method_with_args|write_trait_basic) echo 42 ;;
        # return a value the source computes (Debt 34)
        array_of_structs) echo 51 ;;
        closure_arg) echo 30 ;;
        closure_arg_capture) echo 50 ;;
        closure_capture) echo 25 ;;
        closure_map) echo 45 ;;
        closure_multi_capture) echo 32 ;;
        closure_return) echo 15 ;;
        closure_return_simple) echo 15 ;;
        closure_simple) echo 15 ;;
        generic_enum_match) echo 100 ;;
        link_libm) echo 2 ;;
        result_err) echo 1 ;;
        result_is_ok) echo 1 ;;
        result_unwrap_err) echo 99 ;;
        trait_multi_inherit) echo 60 ;;
        # a failed assert or a panic ends the program through abort()
        test_assert_eq_fail|test_assert_fail|test_panic) echo abort ;;
        # `main` returns void, whose exit code is a leftover number until Bug KL-JD7Y is fixed
        comptime_fn|comptime_fn_simple|comptime_param|comptime_recursive|\
        comptime_recursive_simple|generics_basic|result_context) echo any ;;
        *) echo 0 ;;  # every other test returns 0 when it passes (Debt 34, Bug 7)
    esac
}

# Run each test (including subdirectories)
for f in $(find "$TEST_DIR" -name "*.kl" | sort); do
    [ -f "$f" ] || continue

    name=$(basename "$f" .kl)
    temp_bin="$BUILD_DIR/klar_test_$name"

    # Check if test should be skipped
    if should_skip "$f"; then
        continue
    fi

    # Check if test expects a build error
    if expects_build_error "$f"; then
        # This test SHOULD fail to compile
        if $KLAR build "$f" -o "$temp_bin" 2>/dev/null | grep -q "^Built"; then
            # Compiled successfully - that's a failure for this test
            echo "✗ $name (expected build error, but compiled)"
            FAILED=$((FAILED + 1))
            if [ -n "$FAILURES" ]; then
                FAILURES="$FAILURES,"
            fi
            FAILURES="$FAILURES\"$name: expected build error, but compiled\""
            rm -f "$temp_bin"
        else
            # Build failed as expected
            echo "✓ $name (correctly rejected)"
            PASSED=$((PASSED + 1))
        fi
        continue
    fi

    # Normal test - compile and run
    # Add linker flags for tests requiring C helper or external libraries
    LINK_FLAGS=$(get_link_flags "$f")
    if requires_c_helper "$f"; then
        BUILD_CMD="$KLAR build $f -o $temp_bin -L$BUILD_DIR -lklarhelper $LINK_FLAGS"
    elif [ -n "$LINK_FLAGS" ]; then
        BUILD_CMD="$KLAR build $f -o $temp_bin $LINK_FLAGS"
    else
        BUILD_CMD="$KLAR build $f -o $temp_bin"
    fi

    build_stdout=$($BUILD_CMD 2>"$BUILD_DIR/klar_build_stderr_$$" || true)
    build_stderr=$(cat "$BUILD_DIR/klar_build_stderr_$$" 2>/dev/null || true)
    rm -f "$BUILD_DIR/klar_build_stderr_$$"

    if echo "$build_stdout" | grep -q "^Built"; then
        # On Windows, MSVC link.exe adds .exe; use that path if it exists
        run_bin="$temp_bin"
        if [[ "$OS" == "Windows_NT" ]] && [ -f "$temp_bin.exe" ]; then
            run_bin="$temp_bin.exe"
        fi

        # Run and get exit code (capture stderr for diagnostics on failure)
        run_stderr_file="$BUILD_DIR/klar_run_stderr_$$"
        $RUN_TIMEOUT "$run_bin" 2>"$run_stderr_file"
        result=$?
        run_stderr=$(cat "$run_stderr_file" 2>/dev/null | head -3 || true)
        rm -f "$run_stderr_file"

        # Check against expected (if defined)
        expected=$(get_expected "$name")

        if is_timeout_exit $result; then
            echo "✗ $name (timed out after ${NATIVE_TEST_TIMEOUT}s)"
            FAILED=$((FAILED + 1))
            if [ -n "$FAILURES" ]; then
                FAILURES="$FAILURES,"
            fi
            FAILURES="$FAILURES\"$name: timed out after ${NATIVE_TEST_TIMEOUT}s\""
        elif expects_trap "$f"; then
            if is_trap_exit $result; then
                echo "✓ $name (trapped, exit: $result)"
                PASSED=$((PASSED + 1))
            else
                echo "✗ $name (expected a trap, got exit: $result)"
                FAILED=$((FAILED + 1))
                if [ -n "$FAILURES" ]; then
                    FAILURES="$FAILURES,"
                fi
                FAILURES="$FAILURES\"$name: expected a trap, got exit $result\""
            fi
        elif is_expected_exit "$expected" $result; then
            echo "✓ $name (exit: $result)"
            PASSED=$((PASSED + 1))
        else
            echo "✗ $name (expected: $expected, got: $result)"
            if [ -n "$run_stderr" ]; then
                echo "  stderr: $run_stderr"
            fi
            FAILED=$((FAILED + 1))
            if [ -n "$FAILURES" ]; then
                FAILURES="$FAILURES,"
            fi
            FAILURES="$FAILURES\"$name: expected $expected, got $result\""
        fi

        rm -f "$temp_bin" "$temp_bin.exe"
    else
        # Show build error for diagnosis (first 3 lines)
        # Strip leading/trailing whitespace to avoid false positives from empty stderr
        build_err_line=$(echo "$build_stderr" | head -3 | tr '\n' ' ' | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
        if [ -n "$build_err_line" ]; then
            echo "✗ $name (build failed: $build_err_line)"
        else
            # Check stdout for linker/error messages (MSVC link.exe outputs some errors to stdout)
            build_out_err=$(echo "$build_stdout" | head -3 | tr '\n' ' ' | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
            if [ -n "$build_out_err" ]; then
                echo "✗ $name (build failed: $build_out_err)"
            else
                echo "✗ $name (build failed, no output)"
            fi
        fi
        FAILED=$((FAILED + 1))
        if [ -n "$FAILURES" ]; then
            FAILURES="$FAILURES,"
        fi
        FAILURES="$FAILURES\"$name: build failed\""
    fi
done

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

# Timeout branch (Debt 7): a binary that never returns must be reported as timed
# out, not hang the job or pass. test/native/timeout_hang.kl loops forever; run it
# under a 1-second limit through the same timeout command and exit test as above.
if [ -n "$RUN_TIMEOUT" ]; then
    hang_name="native_timeout_branch"
    hang_bin="$BUILD_DIR/klar_test_timeout_hang"
    if $KLAR build "$TEST_DIR/timeout_hang.kl" -o "$hang_bin" 2>/dev/null | grep -q "^Built"; then
        hang_run="$hang_bin"
        if [[ "$OS" == "Windows_NT" ]] && [ -f "$hang_bin.exe" ]; then
            hang_run="$hang_bin.exe"
        fi
        $TIMEOUT_CMD -k 5 1 "$hang_run" >/dev/null 2>&1
        hang_result=$?
        if is_timeout_exit $hang_result; then
            echo "✓ $hang_name (hanging binary timed out, exit: $hang_result)"
            PASSED=$((PASSED + 1))
        else
            echo "✗ $hang_name (hanging binary was not reported as timed out, exit: $hang_result)"
            FAILED=$((FAILED + 1))
            if [ -n "$FAILURES" ]; then
                FAILURES="$FAILURES,"
            fi
            FAILURES="$FAILURES\"$hang_name: exit $hang_result, not a timeout\""
        fi
        rm -f "$hang_bin" "$hang_bin.exe"
    else
        echo "✗ $hang_name (timeout_hang.kl did not build)"
        FAILED=$((FAILED + 1))
        if [ -n "$FAILURES" ]; then
            FAILURES="$FAILURES,"
        fi
        FAILURES="$FAILURES\"$hang_name: timeout_hang.kl did not build\""
    fi
fi

TOTAL=$((PASSED + FAILED))

# Write results JSON
cat > "$RESULTS_FILE" << EOF
{
  "passed": $PASSED,
  "failed": $FAILED,
  "total": $TOTAL,
  "failures": [$FAILURES]
}
EOF

# Print summary
echo ""
if [ $FAILED -eq 0 ]; then
    echo "All $PASSED native tests passed"
else
    echo "$FAILED/$TOTAL native tests failed"
    exit 1
fi
