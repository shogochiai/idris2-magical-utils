#!/bin/bash
# Shared Idris2IcWasm canister build pipeline.
# Caller scripts set variables/functions below, then source this file.

# `_c_source_complete` / `_fetch_c_source`: a cached file that EXISTS is not a
# cached file that is USABLE. Sourced rather than repeated here because
# build-wasm.sh guards the same /tmp cache and `1e8631ec` already paid for the
# two copies drifting apart. The measured failure and the reasoning are in
# lib/fetch-sources.sh.
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/fetch-sources.sh"

ensure_mini_gmp() {
    # mini-gmp.h was never checked here, so a run that fetched the .c and lost
    # the .h was also accepted. Check every file this function is responsible for.
    if [ -f "$MINI_GMP/mini-gmp.c" ] && [ -f "$MINI_GMP/mini-gmp.h" ] && [ -f "$MINI_GMP/gmp.h" ] \
       && _c_source_complete "$MINI_GMP/mini-gmp.c" \
       && _c_source_complete "$MINI_GMP/mini-gmp.h"; then
        return
    fi
    echo "Preparing mini-gmp headers..."
    mkdir -p "$MINI_GMP"
    _fetch_c_source https://raw.githubusercontent.com/gmp-mirror/gmp/4b3b66d3328e390af894b97e0438aed90c3305be/mini-gmp/mini-gmp.c "$MINI_GMP/mini-gmp.c" || return 1
    _fetch_c_source https://raw.githubusercontent.com/gmp-mirror/gmp/4b3b66d3328e390af894b97e0438aed90c3305be/mini-gmp/mini-gmp.h "$MINI_GMP/mini-gmp.h" || return 1
    cat > "$MINI_GMP/gmp.h" << 'GMPEOF'
#ifndef GMP_WRAPPER_H
#define GMP_WRAPPER_H
#include "mini-gmp.h"
#include <stdarg.h>
static inline void mpz_inits(mpz_t x, ...) {
    va_list ap; va_start(ap, x); mpz_init(x);
    while ((x = va_arg(ap, mpz_ptr)) != NULL) mpz_init(x);
    va_end(ap);
}
static inline void mpz_clears(mpz_t x, ...) {
    va_list ap; va_start(ap, x); mpz_clear(x);
    while ((x = va_arg(ap, mpz_ptr)) != NULL) mpz_clear(x);
    va_end(ap);
}
#endif
GMPEOF
}

# Same defect class as ensure_mini_gmp, and wider: this fetched THIRTY files and
# then let the presence of ONE of them (`runtime.c`) stand for all of them. Any
# other file arriving truncated — or not arriving at all — was permanent, because
# the next run saw runtime.c and returned. Fixing only the mini-gmp half would
# have left the silent failures and kept the loud one, so both use the same
# checked fetch.
ensure_refc_runtime() {
    local refc_files=(memoryManagement.c runtime.c stringOps.c mathFunctions.c casts.c clock.c buffer.c prim.c refc_util.c
                      runtime.h cBackend.h _datatypes.h refc_util.h mathFunctions.h memoryManagement.h stringOps.h casts.h clock.h buffer.h prim.h threads.h)
    local c_files=(idris_support.c idris_file.c idris_directory.c idris_util.c idris_support.h idris_file.h idris_directory.h idris_util.h)
    local f complete=1
    for f in "${refc_files[@]}" "${c_files[@]}"; do
        _c_source_complete "$REFC_SRC/$f" || { complete=0; break; }
    done
    # Written as an explicit `if`, not `[ ... ] && return`: callers run under
    # `set -e`, where a trailing AND-list whose left side is false makes the
    # whole list the function's failing status.
    if [ "$complete" = "1" ]; then
        return 0
    fi

    # The local fork's own copy first (the runtime of the compiler that
    # generated the C), then only the still-missing files from the pinned fork
    # commit (lib/fetch-sources.sh: refc_raw_url). Never master: see there.
    mkdir -p "$REFC_SRC"
    copy_local_fork_refc "$REFC_SRC" || echo "No local fork support/refc found"
    for f in "${refc_files[@]}"; do
        _c_source_complete "$REFC_SRC/$f" && continue
        echo "Fetching $f from $ICWASM_REFC_REPO@$ICWASM_REFC_REF"
        _fetch_c_source "$(refc_raw_url refc "$f")" "$REFC_SRC/$f" || return 1
    done
    for f in "${c_files[@]}"; do
        _c_source_complete "$REFC_SRC/$f" && continue
        echo "Fetching $f from $ICWASM_REFC_REPO@$ICWASM_REFC_REF"
        _fetch_c_source "$(refc_raw_url c "$f")" "$REFC_SRC/$f" || return 1
    done
}

detect_host_gmp_ldflags() {
    local candidates=()
    local prefix=""

    if command -v brew >/dev/null 2>&1; then
        prefix="$(brew --prefix gmp 2>/dev/null || true)"
        if [ -n "$prefix" ]; then
            candidates+=("$prefix/lib")
        fi
    fi

    candidates+=(
        "/opt/homebrew/opt/gmp/lib"
        "/opt/homebrew/lib"
        "/usr/local/opt/gmp/lib"
        "/usr/local/lib"
    )

    local dir
    for dir in "${candidates[@]}"; do
        if [ -f "$dir/libgmp.dylib" ] || [ -f "$dir/libgmp.a" ] || [ -f "$dir/libgmp.so" ] || [ -f "$dir/libgmp.so.10" ]; then
            HOST_GMP_LDFLAGS="-L$dir"
            return 0
        fi
    done

    HOST_GMP_LDFLAGS=""
    return 0
}

run_named_hook() {
    local fn="$1"
    if [ -n "$fn" ] && declare -f "$fn" >/dev/null 2>&1; then
        "$fn"
    fi
}

find_generated_c_file_quiet() {
    if [ -n "$C_FILE_EXPECTED" ] && [ -f "$C_FILE_EXPECTED" ]; then
        C_FILE="$C_FILE_EXPECTED"
        return 0
    fi

    local dir candidate
    for dir in "${C_FILE_FIND_DIRS[@]}"; do
        [ -d "$dir" ] || continue
        candidate=$(find "$dir" -name "$C_FILE_PATTERN" 2>/dev/null | head -1)
        if [ -n "$candidate" ] && [ -f "$candidate" ]; then
            C_FILE="$candidate"
            return 0
        fi
    done
    return 1
}

generate_canister_entry() {
    if [ "${SKIP_GEN_ENTRY:-}" = "1" ]; then
        echo "Skipping gen-entry (SKIP_GEN_ENTRY=1)"
        CANISTER_ENTRY="${CANISTER_ENTRY:-$DEFAULT_CANISTER_ENTRY}"
        return
    fi
    if [ "${GEN_ENTRY_ARGS+set}" != "set" ] || [ ${#GEN_ENTRY_ARGS[@]} -eq 0 ]; then
        CANISTER_ENTRY="${CANISTER_ENTRY:-$DEFAULT_CANISTER_ENTRY}"
        return
    fi

    local gen_exec=""
    if [ -x "$LOCAL_IDRIS2_ICWASM" ]; then
        gen_exec="$LOCAL_IDRIS2_ICWASM"
        echo "Generating canister_entry.c via local idris2-icwasm"
    elif command -v idris2-icwasm >/dev/null 2>&1; then
        gen_exec="$(command -v idris2-icwasm)"
        echo "Generating canister_entry.c via gen-entry"
    else
        echo "idris2-icwasm not found, using existing canister_entry.c"
        CANISTER_ENTRY="${CANISTER_ENTRY:-$DEFAULT_CANISTER_ENTRY}"
        return
    fi

    "$gen_exec" gen-entry "${GEN_ENTRY_ARGS[@]+"${GEN_ENTRY_ARGS[@]}"}"
    CANISTER_ENTRY="${CANISTER_ENTRY:-$DEFAULT_CANISTER_ENTRY}"
}

run_idris_build() {
    local log_file="$BUILD_DIR/idris-refc.log"
    local status=0

    mkdir -p "$BUILD_DIR"
    : >"$log_file" || {
        echo "Failed to create RefC build log: $log_file" >&2
        return 1
    }

    set +e
    if [ -n "$BUILD_FN" ] && declare -f "$BUILD_FN" >/dev/null 2>&1; then
        "$BUILD_FN" 2>&1 | tee "$log_file"
        status=${PIPESTATUS[0]}
    else
        echo "Step 2: Generating C with RefC codegen..." | tee -a "$log_file"
        cd "$SOURCE_DIR"
        CPATH="$MINI_GMP${CPATH:+:$CPATH}" idris2 --codegen refc --build-dir "$BUILD_DIR" -o "$DEFAULT_OUTPUT_NAME" Main.idr 2>&1 | tee -a "$log_file"
        status=${PIPESTATUS[0]}
    fi
    set -e

    if [ $status -ne 0 ]; then
        if find_generated_c_file_quiet; then
            echo "RefC native link failed; continuing with generated C: $C_FILE"
            [ -s "$log_file" ] && tail -n 20 "$log_file"
            return 0
        fi
        if [ -s "$log_file" ]; then
            echo "RefC backend failed; see log above and $log_file"
        else
            echo "RefC backend failed and produced no log output" >&2
        fi
        return $status
    fi
}

find_generated_c_file() {
    if [ -n "$C_FILE_EXPECTED" ] && [ -f "$C_FILE_EXPECTED" ]; then
        C_FILE="$C_FILE_EXPECTED"
        return
    fi

    local dir candidate
    for dir in "${C_FILE_FIND_DIRS[@]}"; do
        [ -d "$dir" ] || continue
        candidate=$(find "$dir" -name "$C_FILE_PATTERN" 2>/dev/null | head -1)
        if [ -n "$candidate" ] && [ -f "$candidate" ]; then
            C_FILE="$candidate"
            return
        fi
    done

    echo "No C file generated"
    exit 1
}

inject_ffi_declarations() {
    if [ -z "$FFI_DECLARATIONS" ]; then
        return 0
    fi
    echo ">>> Step 1.5: Injecting FFI declarations"
    echo "$FFI_DECLARATIONS" > "$BUILD_DIR/ffi_header.h"
    cat "$BUILD_DIR/ffi_header.h" "$C_FILE" > "$BUILD_DIR/main_patched.c"
    mv "$BUILD_DIR/main_patched.c" "$C_FILE"
    echo "Injected FFI declarations into $C_FILE"
}

link_canister_wasm() {
    echo ">>> Step 3: C → WASM (Emscripten)"
    if [ "$ICWASM_SUPPORT" != "$IC0_SUPPORT" ]; then
        echo "Using Idris2IcWasm support: $ICWASM_SUPPORT"
    fi

    local emcc_inputs=(
        "$C_FILE"
        $REFC_C_FILES
        "$MINI_GMP/mini-gmp.c"
        "$IC0_SUPPORT/ic0_stubs.c"
    )
    if [ -n "$CANISTER_ENTRY" ] && [ -f "$CANISTER_ENTRY" ]; then
        emcc_inputs+=("$CANISTER_ENTRY")
    fi
    if [ -f "$IC0_SUPPORT/wasi_stubs.c" ]; then
        emcc_inputs+=("$IC0_SUPPORT/wasi_stubs.c")
    fi
    if [ -f "$IC0_SUPPORT/ic_ffi_bridge.c" ]; then
        emcc_inputs+=("$IC0_SUPPORT/ic_ffi_bridge.c")
    fi
    if [ -f "$ICWASM_SUPPORT/ic_tecdsa.c" ]; then
        emcc_inputs+=("$ICWASM_SUPPORT/ic_tecdsa.c")
    fi
    emcc_inputs+=(${EXTRA_C_FILES[@]+"${EXTRA_C_FILES[@]}"})

    local include_dirs=(
        "$MINI_GMP"
        "$REFC_INCLUDE"
        "$C_INCLUDE"
        "$IC0_SUPPORT"
    )
    if [ "$ICWASM_SUPPORT" != "$IC0_SUPPORT" ]; then
        include_dirs+=("$ICWASM_SUPPORT")
    fi
    include_dirs+=(${EXTRA_INCLUDE_DIRS[@]+"${EXTRA_INCLUDE_DIRS[@]}"})

    # datatypes.h is the OLD RefC name; the fork (and master) ship only
    # _datatypes.h, which cBackend.h includes itself. Force-include the old
    # header only when a real one is present (the copy once committed under
    # support/refc/ is the text "404: Not Found", a saved error page).
    local force_includes=()
    if _c_source_complete "$REFC_INCLUDE/datatypes.h" && ! grep -q "^404: Not Found" "$REFC_INCLUDE/datatypes.h"; then
        force_includes+=("$REFC_INCLUDE/datatypes.h")
    fi
    force_includes+=("$REFC_INCLUDE/cBackend.h" "$MINI_GMP/gmp.h")
    force_includes+=(${EXTRA_FORCE_INCLUDES[@]+"${EXTRA_FORCE_INCLUDES[@]}"})

    local emcc_flags=(
        -o "$OUTPUT_WASM"
        -s STANDALONE_WASM=1
        -s FILESYSTEM=0
        -s ERROR_ON_UNDEFINED_SYMBOLS=0
        --no-entry
        -O2
    )
    emcc_flags+=(${EXTRA_EMCC_FLAGS[@]+"${EXTRA_EMCC_FLAGS[@]}"})

    local include_args=()
    local force_include_args=()
    local path
    for path in "${include_dirs[@]}"; do
        include_args+=(-I"$path")
    done
    for path in "${force_includes[@]}"; do
        force_include_args+=(-include "$path")
    done

    CPATH= CPLUS_INCLUDE_PATH= emcc "${emcc_inputs[@]}" \
        "${force_include_args[@]}" \
        "${include_args[@]}" \
        "${emcc_flags[@]}" \
        2>&1 || {
        echo "Emscripten compilation failed"
        exit 1
    }
}

stub_wasi_imports() {
    if [ "$ENABLE_WASI_STUB" != "1" ]; then
        return
    fi

    echo ">>> Step 4: WASI stubbing"
    if [ -f "$STUB_WASI_SCRIPT" ]; then
        bash "$STUB_WASI_SCRIPT" "$OUTPUT_WASM" "$OUTPUT_STUBBED_WASM"
        return
    fi

    if command -v wasm2wat >/dev/null 2>&1 && command -v wat2wasm >/dev/null 2>&1; then
        echo "Stubbing WASI imports..."
        wasm2wat "$OUTPUT_WASM" -o "$BUILD_DIR/$(basename "$DEFAULT_OUTPUT_NAME").wat"
        sed -i.bak '
            s/(import "wasi_snapshot_preview1" "fd_close" (func \$__wasi_fd_close (type [0-9]*)))/(func $__wasi_fd_close (param i32) (result i32) i32.const 0)/
            s/(import "wasi_snapshot_preview1" "fd_write" (func \$__wasi_fd_write (type [0-9]*)))/(func $__wasi_fd_write (param i32 i32 i32 i32) (result i32) i32.const 0)/
            s/(import "wasi_snapshot_preview1" "fd_seek" (func \$__wasi_fd_seek (type [0-9]*)))/(func $__wasi_fd_seek (param i32 i64 i32 i32) (result i32) i32.const 0)/
            s/(import "wasi_snapshot_preview1" "fd_read" (func \$__wasi_fd_read (type [0-9]*)))/(func $__wasi_fd_read (param i32 i32 i32 i32) (result i32) i32.const 0)/
            s/(import "wasi_snapshot_preview1" "environ_sizes_get" (func \$__wasi_environ_sizes_get (type [0-9]*)))/(func $__wasi_environ_sizes_get (param i32 i32) (result i32) i32.const 0)/
            s/(import "wasi_snapshot_preview1" "environ_get" (func \$__wasi_environ_get (type [0-9]*)))/(func $__wasi_environ_get (param i32 i32) (result i32) i32.const 0)/
            s/(import "wasi_snapshot_preview1" "proc_exit" (func \$__wasi_proc_exit (type [0-9]*)))/(func $__wasi_proc_exit (param i32))/
        ' "$BUILD_DIR/$(basename "$DEFAULT_OUTPUT_NAME").wat"

        wat2wasm "$BUILD_DIR/$(basename "$DEFAULT_OUTPUT_NAME").wat" --debug-names -o "$OUTPUT_STUBBED_WASM" || {
            echo "WASI stubbing failed, using original WASM"
            cp "$OUTPUT_WASM" "$OUTPUT_STUBBED_WASM"
        }
    elif command -v python3 >/dev/null 2>&1 && pair="$(find_binaryen_pair)"; then
        # No wabt: binaryen (often bundled with emscripten, see find_binaryen_pair)
        # and the stub script the WasmBuilder path uses, which reads both WAT
        # dialects. -all: emcc output uses post-MVP features wasm-as rejects by default.
        local dis as wat
        dis="$(printf '%s\n' "$pair" | sed -n 1p)"; as="$(printf '%s\n' "$pair" | sed -n 2p)"
        wat="$BUILD_DIR/$(basename "$DEFAULT_OUTPUT_NAME").wat"
        echo "wabt not found - stubbing WASI imports with binaryen ($dis)"
        if "$dis" "$OUTPUT_WASM" -o "$wat" \
           && python3 "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/../../support/tools/stub_wasi.py" "$wat" "$wat.stubbed" \
           && "$as" -all "$wat.stubbed" -o "$OUTPUT_STUBBED_WASM"; then
            echo "WASI imports stubbed (remaining: $("$dis" "$OUTPUT_STUBBED_WASM" 2>/dev/null | grep -c wasi_snapshot_preview1 || true))"
        else
            echo "WARNING: binaryen WASI stubbing failed, using original WASM (the replica will reject wasi_snapshot_preview1 imports)"
            cp "$OUTPUT_WASM" "$OUTPUT_STUBBED_WASM"
        fi
    else
        echo "WARNING: neither wabt nor binaryen (with python3) found - skipping WASI stubbing; the replica will reject wasi_snapshot_preview1 imports"
        cp "$OUTPUT_WASM" "$OUTPUT_STUBBED_WASM"
    fi
}

show_build_summary() {
    local final_output="$OUTPUT_WASM"
    if [ "$ENABLE_WASI_STUB" = "1" ]; then
        final_output="$OUTPUT_STUBBED_WASM"
    fi

    echo ">>> Build complete!"
    echo ""
    echo "Output files:"
    if [ "$ENABLE_WASI_STUB" = "1" ]; then
        ls -la "$OUTPUT_WASM" "$OUTPUT_STUBBED_WASM" 2>/dev/null || ls -la "$OUTPUT_WASM"
    else
        ls -la "$OUTPUT_WASM"
    fi

    if command -v wasm-objdump >/dev/null 2>&1; then
        echo ""
        echo "=== WASM Exports ==="
        wasm-objdump -x "$final_output" 2>/dev/null | grep -E "Export\\[|^ - func" | head -30 || true
        echo ""
        echo "=== WASM Imports ==="
        wasm-objdump -x "$final_output" 2>/dev/null | grep -E "Import\\[|^ - func" | head -20 || true
    fi
}

run_build_pipeline() {
    : "${PROJECT_DIR:?PROJECT_DIR is required}"

    DEFAULT_OUTPUT_NAME="${DEFAULT_OUTPUT_NAME:-canister}"
    BUILD_LABEL="${BUILD_LABEL:-$DEFAULT_OUTPUT_NAME}"
    BUILD_DIR="${BUILD_DIR:-$PROJECT_DIR/build/$BUILD_LABEL}"
    WORKDIR="${WORKDIR:-$PROJECT_DIR}"
    IC0_SUPPORT="${IC0_SUPPORT:-$PROJECT_DIR/support/ic0}"
    ICWASM_SUPPORT="${ICWASM_SUPPORT:-$PROJECT_DIR/support/ic0}"
    MINI_GMP="${MINI_GMP:-/tmp/mini-gmp}"
    REFC_SRC="${REFC_SRC:-/tmp/refc-src}"
    LOCAL_IDRIS2_ICWASM="${LOCAL_IDRIS2_ICWASM:-$PROJECT_DIR/build/exec/idris2-icwasm}"
    DEFAULT_CANISTER_ENTRY="${DEFAULT_CANISTER_ENTRY:-$IC0_SUPPORT/canister_entry.c}"
    CANISTER_ENTRY="${CANISTER_ENTRY:-$DEFAULT_CANISTER_ENTRY}"
    OUTPUT_WASM="${OUTPUT_WASM:-$BUILD_DIR/$DEFAULT_OUTPUT_NAME.wasm}"
    OUTPUT_STUBBED_WASM="${OUTPUT_STUBBED_WASM:-$BUILD_DIR/${DEFAULT_OUTPUT_NAME}_stubbed.wasm}"
    ENABLE_WASI_STUB="${ENABLE_WASI_STUB:-0}"
    C_FILE_PATTERN="${C_FILE_PATTERN:-*.c}"
    STUB_WASI_SCRIPT="${STUB_WASI_SCRIPT:-$PROJECT_DIR/../idris2-wasm/tools/stub-wasi.sh}"

    if [ "${C_FILE_FIND_DIRS+set}" != "set" ] || [ ${#C_FILE_FIND_DIRS[@]} -eq 0 ]; then
        C_FILE_FIND_DIRS=("$BUILD_DIR")
    fi

    export PATH="${PATH:-$HOME/.local/bin}"

    if [ -f "$HOME/emsdk/emsdk_env.sh" ]; then
        source "$HOME/emsdk/emsdk_env.sh" > /dev/null 2>&1
        echo "Using emsdk: $(emcc --version | head -1)"
    fi

    echo "=== Building $BUILD_LABEL to ICP Canister WASM ==="
    command -v idris2 >/dev/null 2>&1 || { echo "idris2 not found"; exit 1; }
    command -v emcc >/dev/null 2>&1 || { echo "emcc not found. Install: https://emscripten.org/docs/getting_started/downloads.html"; exit 1; }

    mkdir -p "$BUILD_DIR"
    ensure_mini_gmp
    detect_host_gmp_ldflags
    if [ -n "$HOST_GMP_LDFLAGS" ]; then
        export IDRIS2_LDFLAGS="${HOST_GMP_LDFLAGS}${IDRIS2_LDFLAGS:+ $IDRIS2_LDFLAGS}"
        export LDFLAGS="${HOST_GMP_LDFLAGS}${LDFLAGS:+ $LDFLAGS}"
        export IDRIS2_LDLIBS="-lgmp${IDRIS2_LDLIBS:+ $IDRIS2_LDLIBS}"
        export LDLIBS="-lgmp${LDLIBS:+ $LDLIBS}"
    fi
    run_named_hook "$VALIDATE_FN"

    echo ">>> Step 0b: Generating canister_entry_gen.c from can.did"
    generate_canister_entry

    echo ">>> Step 1: Idris2 → C (RefC backend)"
    cd "$WORKDIR"
    run_idris_build

    echo ">>> Step 2: Find generated C file"
    find_generated_c_file
    echo "Generated: $C_FILE"
    inject_ffi_declarations

    echo ">>> Step 2: Prepare RefC runtime"
    ensure_refc_runtime
    REFC_INCLUDE="$REFC_SRC"
    C_INCLUDE="$REFC_SRC"
    REFC_C_FILES="$REFC_SRC/runtime.c $REFC_SRC/memoryManagement.c $REFC_SRC/stringOps.c $REFC_SRC/mathFunctions.c $REFC_SRC/casts.c $REFC_SRC/prim.c $REFC_SRC/refc_util.c"

    run_named_hook "$PRE_LINK_FN"
    link_canister_wasm
    stub_wasi_imports
    show_build_summary
}

run_build_pipeline
