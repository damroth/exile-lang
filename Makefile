# `verify-*` targets use process substitution (<(...)) to feed
# expected/actual into diff without temp files; that's a bashism, so
# pin the recipe shell to bash explicitly.
SHELL   := /bin/bash

# The reference's answers, captured beside each fixture (tools/capture/capture.py).
CAPTURE := python3 tools/capture/capture.py
# A gate that read the status and stderr of the reference's `--target c` reads
# them off the capture: its second line where stderr went, its status (`exit N`)
# the subshell's.
captured_run = ( sed -n 2p $(1) > $(2); exit `sed -n '1s/^exit //p' $(1)` )
# After the tag a capture whose question changed is dropped (`capture.py drop`):
# its key says `NAME dropped`, and a gate that walks the examples skips it.
capture_dropped = grep -q "^$(2) dropped " $(1)
# The commit that removes the reference adds it, naming the tag.
AFTER_TAG := tools/capture/AFTER-TAG
CC      := cc
CFLAGS  := -ansi -pedantic -Wall

# `?=` so a CI image (or anyone with the toolchain elsewhere) can
# point at /opt/amiga-gcc without editing the Makefile.
TOOLCHAIN_PREFIX ?= $(CURDIR)/_build/toolchain
AMIGA_GCC        ?= $(TOOLCHAIN_PREFIX)/bin/m68k-amigaos-gcc
AMIGA_NM         ?= $(TOOLCHAIN_PREFIX)/bin/m68k-amigaos-nm

# Out-of-tree build artefacts, under the gitignored `_build/`: generated C and
# per-target binaries.
OUT      := _build/out
C_OUT    := $(OUT)/c
HOST_OUT := $(OUT)/host
AMIGA_OUT:= $(OUT)/amiga

# The port compiler, built by the oracle (rule near EXILC_SAMPLE below).  It is
# defined HERE, not beside its rule, because `:=` expands where it is written:
# a gate naming it as a PREREQUISITE above the assignment gets an empty string
# and silently loses the dependency, while the same `$(EXILC_BIN)` inside the
# recipe expands at run time and points at a binary nobody built.
EXILC_BIN := $(HOST_OUT)/exilc

# How many tracked files match a pattern and are on disk - the floor a gate that
# walks a glob holds its count to (a file deleted and not yet staged is gone).
# The pattern is a shell glob: its `*` stays in one directory, as the gate's own
# `for f in dir/*.exl` does, so a library's `dir/lib/mod.exl` is no fixture.
tracked_present = `git ls-files ':(glob)$(1)' | while read f; do [ -e "$$f" ] && echo "$$f"; done | wc -l`

EXAMPLES_SRC := $(filter-out examples/error_%.exl, $(wildcard examples/*.exl))
EXAMPLE_NAMES:= $(notdir $(EXAMPLES_SRC:.exl=))

# `amiga_*.exl` examples link against AmigaOS-only libraries
# (dos.library, intuition.library etc.) — they have no meaningful host
# build because the C declarations reference functions that don't
# exist outside of m68k-amigaos.  Filter them out of the host
# pipelines; the amiga pipelines still pick them up.
AMIGA_ONLY    := $(filter amiga_%, $(EXAMPLE_NAMES))
# `host_only_*.exl` examples lean on POSIX-style sys-seam fns whose
# Amiga backends are still stubs (e.g. sys_open returns -1 until
# BPTR<->fd bookkeeping lands).  They build cleanly on Amiga but
# diverge in output, so the verify-amiga compare would fail on
# every CI run — filter them from the amiga pipelines.  Host
# pipelines still pick them up.
HOST_ONLY     := $(filter host_only_%, $(EXAMPLE_NAMES))
# `multi_file` lives in a subdirectory, so the flat examples/*.exl glob
# above misses it; append it so host/verify aggregates pick it up.  It is
# host-only (no amiga build) — see the dedicated host-multi_file /
# host-selfhost rules for the two directory examples.
HOST_EXAMPLES := $(filter-out $(AMIGA_ONLY), $(EXAMPLE_NAMES)) multi_file selfhost
AMIGA_EXAMPLES:= $(filter-out $(HOST_ONLY), $(EXAMPLE_NAMES))

GHCR_OWNER ?= damroth
CI_IMAGE   ?= ghcr.io/$(GHCR_OWNER)/exile-lang-ci:latest

HOST_BINS  := $(addprefix $(HOST_OUT)/,$(EXAMPLE_NAMES))
AMIGA_BINS := $(addprefix $(AMIGA_OUT)/,$(AMIGA_EXAMPLES))

.PHONY: all test clean toolchain toolchain-clean
.PHONY: host amiga examples
.PHONY: host-% amiga-% run-% run-host-% c-% host-multi_file host-selfhost host-selfhost-lexer host-selfhost-parser host-selfhost-tc host-selfhost-drop
.PHONY: verify verify-host verify-amiga verify-host-% verify-amiga-%
.PHONY: verify-freestanding verify-freestanding-%
.PHONY: build-image

all: compiler

# The compiler's own test suite: the cases the OCaml reference's suite held,
# moved to tests/suite and answered by the compiler (selfhost-suite below).
test: selfhost-suite

# Build the bundled m68k-amigaos cross-compiler (Bebbo's amiga-gcc).
# First run takes 30-60 minutes. Output lives in _build/toolchain/.
toolchain:
	@if [ ! -f tools/amiga-gcc/Makefile ]; then \
		echo "tools/amiga-gcc submodule missing — run: git submodule update --init"; \
		exit 1; \
	fi
	+MAKE="$(MAKE)" sh tools/toolchain.sh tools/amiga-gcc $(TOOLCHAIN_PREFIX)
	@echo "toolchain ready: $(AMIGA_GCC)"

toolchain-clean:
	rm -rf $(TOOLCHAIN_PREFIX)
	$(MAKE) -C tools/amiga-gcc clean

# If `examples/NAME_stub.c` exists alongside `examples/NAME.exl`, link
# it in too — convention for FFI examples (extern fn declarations on
# the exile side, definitions in the C stub).
stub_for = $(wildcard examples/$(1)_stub.c)
link_args = $(if $(call stub_for,$(1)),--link $(call stub_for,$(1)))

# Per-target backends for the `sys::*` seam.  Linked into
# every build for the matching target; the linker discards them when
# no `sys_*` symbol is reached (cc only complains about unresolved
# references, not unused defs).
SYS_HOST := runtime/sys_host.c
SYS_AMIGA := runtime/sys_amiga.c

# Defined here, ahead of the gates, because five of them take the seed as a
# prerequisite and a prerequisite is expanded where the rule is READ.  What the
# snapshot is and when it is refreshed: see the seed bootstrap section below.
SEED_C := seed/exilc.c
# The same warning mask exilc itself passes to cc (exilc's own Lint already
# covers these), so a seed build is as quiet as a normal one.
CC_QUIET := -Wno-unused-variable -Wno-unused-but-set-variable -Wno-unused-function

# ===== The seed-built gates =====
#
# No gate needs OCaml: the reference's answers are captured beside the fixtures.
# Five gates are built straight from the seed's ladder: `-port-tokens` and
# `-port-ast` diff against the committed goldens under tests/golden,
# `-port-module-roots` and `-no-fabrication` assert a property of the port alone,
# and `bootstrap-fixpoint` compares the port against itself
# (`make selfhost-seed-gates`).
#
# The builder is stage B of the ladder — the compiler built from the CURRENT
# source by the seed-built compiler — never the seed binary itself.  The seed is
# a snapshot and is allowed to lag; a driver built from it would carry the lag,
# stage B never does.
#
# These binaries are deliberately SEPARATE from the `selfhost_*` ones, even where
# the source root is identical.
SEEDC_SRCS   := $(wildcard src/*.exl)
SEEDC_A      := $(HOST_OUT)/seedc_a
SEEDC_EXILC  := $(HOST_OUT)/seedc_b
SEEDC_LEXER  := $(HOST_OUT)/seedc_lexer
SEEDC_PARSER := $(HOST_OUT)/seedc_parser
SEEDC_TC     := $(HOST_OUT)/seedc_tc
SEEDC_CG     := $(HOST_OUT)/seedc_cg

# Stage A (the seed's own codegen) then stage B (current source).  Both floors
# are hard: an empty seed, and a seed that can no longer build the source, are
# the two ways this rots — each names itself here rather than surfacing later as
# a gate failing for an unrelated-looking reason.
$(SEEDC_EXILC): $(SEED_C) $(SEEDC_SRCS) $(SYS_HOST)
	@if [ ! -s $(SEED_C) ]; then echo "seedc: MISSING or EMPTY $(SEED_C)"; exit 1; fi
	@mkdir -p $(HOST_OUT) $(C_OUT)
	@rm -f $(SEEDC_A) $@ $(C_OUT)/seedc_b.c
	@$(CC) $(CFLAGS) $(CC_QUIET) -o $(SEEDC_A) $(SEED_C) $(SYS_HOST) 2>/dev/null \
	  || { echo "seedc: cc could not build $(SEED_C)"; exit 1; }
	@$(SEEDC_A) --target host --c-out $(C_OUT)/seedc_b.c --link $(SYS_HOST) \
	   -o $@ src/exilc.exl >/dev/null 2>&1 \
	  || { echo "seedc: the seed cannot build the current source — refresh it (make seed)"; exit 1; }
	@if [ ! -s $@ ]; then echo "seedc: stage B produced no binary"; exit 1; fi

seedc_build = rm -f $(1); \
	$(SEEDC_EXILC) --target host --c-out $(C_OUT)/$(notdir $(1)).c --link $(SYS_HOST) \
	   -o $(1) $(2) >/dev/null \
	  || { echo "seedc: stage B could not build $(2)"; exit 1; }; \
	if [ ! -s $(1) ]; then echo "seedc: no binary for $(2)"; exit 1; fi

# The four corpus drivers, same roots as the `host-selfhost-*` rules above, this
# time compiled by stage B.  Every driver depends on the whole of src/: the port
# modules are interconnected enough that a curated list is a maintenance trap,
# and over-rebuilding is the cheap direction to be wrong in.
$(SEEDC_LEXER):  src/lex_corpus.exl     $(SEEDC_EXILC) $(SEEDC_SRCS) $(SYS_HOST)
	@$(call seedc_build,$@,$<)
$(SEEDC_PARSER): src/parse_corpus.exl   $(SEEDC_EXILC) $(SEEDC_SRCS) $(SYS_HOST)
	@$(call seedc_build,$@,$<)
$(SEEDC_TC):     src/tc_corpus.exl      $(SEEDC_EXILC) $(SEEDC_SRCS) $(SYS_HOST)
	@$(call seedc_build,$@,$<)
$(SEEDC_CG):     src/codegen_corpus.exl $(SEEDC_EXILC) $(SEEDC_SRCS) $(SYS_HOST)
	@$(call seedc_build,$@,$<)

# `make host-NAME`  → build host binary for examples/NAME.exl
host-%: examples/%.exl $(call stub_for,%) $(SYS_HOST) $(EXILC_BIN)
	$(EXILC_BIN) --target host --c-out $(C_OUT)/$*.c --link $(SYS_HOST) $(call link_args,$*) -o $(HOST_OUT)/$* $<

# `multi_file` is a directory example: its entry point is main.exl, which
# `use`s sibling file-modules.  The flat host-% rule can't express that,
# so it gets a dedicated rule; verify/rebaseline reuse the % patterns
# (expected output lives in examples/multi_file.expected).
host-multi_file: examples/multi_file/main.exl examples/multi_file/lib.exl $(SYS_HOST) $(EXILC_BIN)
	$(EXILC_BIN) --target host --c-out $(C_OUT)/multi_file.c --link $(SYS_HOST) -o $(HOST_OUT)/multi_file $<

# `selfhost` is the dump harness of the compiler's front end.  Its entry
# point main.exl `use`s the dump/ir/ast/pos module chain and emits a
# canonical AST dump + typed-IR dump for the bundled fixtures; verify diffs
# that against examples/selfhost.expected.
host-selfhost: src/main.exl src/dump_ast.exl src/dump_type.exl src/dump_ir.exl src/dump_token.exl src/dump_util.exl src/ir.exl src/token.exl src/lexer.exl src/error.exl src/ast.exl src/pos.exl src/fixture.exl src/ir_fixture.exl src/token_fixture.exl $(SYS_HOST) $(EXILC_BIN)
	$(EXILC_BIN) --target host --c-out $(C_OUT)/selfhost.c --link $(SYS_HOST) -o $(HOST_OUT)/selfhost $<

# The lexer corpus harness: read a source path on stdin, lex it with the
# ported `lexer::tokenize`, emit the token dump.  Token-only, so it pulls
# in just the lexer + token dumper (dump_token / dump_util) — not the
# AST/IR dumpers.  Driven by `selfhost-port-tokens`.
host-selfhost-lexer: src/lex_corpus.exl src/lexer.exl src/token.exl src/pos.exl src/error.exl src/dump_token.exl src/dump_util.exl $(SYS_HOST) $(EXILC_BIN)
	$(EXILC_BIN) --target host --c-out $(C_OUT)/selfhost_lexer.c --link $(SYS_HOST) -o $(HOST_OUT)/selfhost_lexer $<

# The parser corpus harness: read a source path on stdin, lex + parse it
# with the ported `parser::parse_program`, emit the AST dump.  Pulls in
# the lexer + parser + AST dumper (dump_ast / dump_util) — not the IR
# dumper.  Driven by `selfhost-port-ast`.
host-selfhost-parser: src/parse_corpus.exl src/parser.exl src/lexer.exl src/token.exl src/pos.exl src/ast.exl src/error.exl src/dump_ast.exl src/dump_type.exl src/dump_util.exl $(SYS_HOST) $(EXILC_BIN)
	$(EXILC_BIN) --target host --c-out $(C_OUT)/selfhost_parser.c --link $(SYS_HOST) -o $(HOST_OUT)/selfhost_parser $<

host-selfhost-tc: src/tc_corpus.exl src/typecheck.exl src/parser.exl src/loader.exl src/lexer.exl src/token.exl src/pos.exl src/ast.exl src/ir.exl src/error.exl src/dump_ir.exl src/dump_ast.exl src/dump_type.exl src/dump_util.exl $(SYS_HOST) $(EXILC_BIN)
	$(EXILC_BIN) --target host --c-out $(C_OUT)/selfhost_tc.c --link $(SYS_HOST) -o $(HOST_OUT)/selfhost_tc $<

# Post-drop dumper — the tc pipeline plus the ported Drop pass.  Driven by
# `selfhost-port-drop-ir` against the oracle `--after-drop` dump.
host-selfhost-drop: src/drop_corpus.exl src/drop.exl src/move.exl src/typecheck.exl src/parser.exl src/loader.exl src/lexer.exl src/token.exl src/pos.exl src/ast.exl src/ir.exl src/error.exl src/dump_ir.exl src/dump_ast.exl src/dump_type.exl src/dump_util.exl $(SYS_HOST) $(EXILC_BIN)
	$(EXILC_BIN) --target host --c-out $(C_OUT)/selfhost_drop.c --link $(SYS_HOST) -o $(HOST_OUT)/selfhost_drop $<

# `make amiga-NAME` → build m68k Amiga binary
amiga-%: examples/%.exl $(call stub_for,%) $(SYS_AMIGA) $(EXILC_BIN)
	@if [ ! -x $(AMIGA_GCC) ]; then \
		echo "amiga-gcc missing — run 'make toolchain' first"; \
		exit 1; \
	fi
	$(EXILC_BIN) --target amiga --c-out $(C_OUT)/$*.c --link $(SYS_AMIGA) $(call link_args,$*) -o $(AMIGA_OUT)/$* $<

# `make c-NAME` → just emit C, no native binary
c-%: examples/%.exl $(EXILC_BIN)
	$(EXILC_BIN) --c-out $(C_OUT)/$*.c $<

# `make run-NAME` → build for Amiga and run under vamos.
# `make run-host-NAME` → build host and run natively.
run-%: amiga-%
	vamos $(AMIGA_OUT)/$*

run-host-%: host-%
	$(HOST_OUT)/$*

# Build everything for one target.  `host` only builds examples that
# can plausibly link against libnix (skips amiga-only ones).
host:  $(HOST_EXAMPLES:%=host-%)
amiga: $(AMIGA_EXAMPLES:%=amiga-%)
examples: host

# Compare a binary's stdout against examples/NAME.expected.  Two
# variants — host runs the locally-built ELF, amiga runs the m68k
# binary under vamos — diff against the same expected file, so any
# divergence between the two targets shows up as a failure on the
# amiga side.  `verify-host` / `verify-amiga` aggregate over every
# example.  Missing .expected file is a failure: a new example's is
# written by hand, what the program prints (tests/README.md).
verify-host-%: host-%
	@if [ ! -f examples/$*.expected ]; then \
		echo "verify-host-$*: missing examples/$*.expected (write by hand what the program prints - tests/README.md)"; \
		exit 1; \
	fi
	@actual=$$($(HOST_OUT)/$*); \
	expected=$$(cat examples/$*.expected); \
	if [ "$$actual" = "$$expected" ]; then \
		echo "verify-host-$*: ok"; \
	else \
		echo "verify-host-$*: FAIL"; \
		diff <(echo "$$expected") <(echo "$$actual"); \
		exit 1; \
	fi

verify-amiga-%: amiga-%
	@if [ ! -f examples/$*.expected ]; then \
		echo "verify-amiga-$*: missing examples/$*.expected"; \
		exit 1; \
	fi
	@actual=$$(vamos $(AMIGA_OUT)/$* 2>/dev/null); \
	expected=$$(cat examples/$*.expected); \
	if [ "$$actual" = "$$expected" ]; then \
		echo "verify-amiga-$*: ok"; \
	else \
		echo "verify-amiga-$*: FAIL"; \
		diff <(echo "$$expected") <(echo "$$actual"); \
		exit 1; \
	fi

verify-host:  $(HOST_EXAMPLES:%=verify-host-%)
verify-amiga: $(AMIGA_EXAMPLES:%=verify-amiga-%)
verify: verify-host verify-amiga

# ===== selfhost-amiga — the port's --target amiga vs the reference's, captured =====
#
# The port gained `--target amiga` (the driver seam — m68k-
# amigaos-gcc, -noixemul, -lm, runtime/sys_amiga.c for the seam).  The emitted C is target-
# INDEPENDENT (codegen branches on neither target nor profile), and its byte
# parity is already gated corpus-wide by `selfhost-verify`; this gate proves the
# DRIVER — that the port's status, C, message and stderr under `--target amiga`
# are the reference's (captured in tests/amiga by tools/amiga_answer.sh, which
# the gate runs with the port), and that the m68k binary it builds runs.
#
# The set is tier-CLEAN examples (nothing above the amiga default profile
# `standard`), so parity holds in EVERY channel the capture holds — emitted C,
# stdout, AND stderr.  Collection/closure examples (own_ptr, closures_a2)
# are deliberately excluded: under `--profile=standard` the oracle's linter emits
# tier warnings the full-only port does not, a stderr divergence that belongs to
# the DEFERRED profile-lint round, not the driver.  The chosen six cover the
# axes that DO reach the driver: amiga.lib linking (amiga_hello), soft-float -lm
# (floats), the freestanding source shape (freestanding_print), plain code
# (enums), monomorphisation (generics) and match lowering (pattern_guards).
#
# Requires the cross toolchain + vamos, so it is a STANDALONE target (like
# verify-amiga), NOT part of the toolchain-free `selfhost-verify`.
AMIGA_GATE := amiga_hello enums floats freestanding_print generics pattern_guards

.PHONY: selfhost-amiga
selfhost-amiga: $(EXILC_BIN) selfhost-runtime-amiga selfhost-amiga-opt
	@if [ ! -x $(AMIGA_GCC) ]; then echo "selfhost-amiga: MISSING cross toolchain ($(AMIGA_GCC)) — run 'make toolchain'"; exit 1; fi
	@command -v vamos >/dev/null 2>&1 || { echo "selfhost-amiga: vamos not on PATH"; exit 1; }
	@mkdir -p $(C_OUT) $(AMIGA_OUT)
	@$(CAPTURE) check amiga || exit 1; \
	fail=0; n=0; \
	for name in $(AMIGA_GATE); do \
	  f=examples/$$name.exl; ref=tests/amiga/$$name.reference; \
	  [ -f $$f ] || { echo "selfhost-amiga: MISSING $$f"; fail=1; continue; }; \
	  [ -f examples/$$name.expected ] || { echo "selfhost-amiga: MISSING examples/$$name.expected"; fail=1; continue; }; \
	  grep -qx "$$f" tests/amiga/list.txt || { echo "selfhost-amiga: $$f is not in tests/amiga/list.txt - nothing captured the reference's answer"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-amiga: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  if [ "`sed -n 1p $$ref`" != "exit 0" ] || ! sed -n 2p $$ref | grep -qE '^c [0-9a-f]{32}$$'; then \
	    echo "selfhost-amiga: $$ref holds no C the reference built (mutual-failure floor)"; fail=1; continue; fi; \
	  rm -f $(AMIGA_OUT)/am_p $(C_OUT)/am_ans; \
	  n=$$((n+1)); \
	  sh tools/amiga_answer.sh $(EXILC_BIN) $$f $(AMIGA_OUT)/am_p > $(C_OUT)/am_ans; \
	  if ! cmp -s $(C_OUT)/am_ans $$ref; then \
	    echo "selfhost-amiga: $$name - the port's status, C, message or stderr is not the reference's:"; diff $$ref $(C_OUT)/am_ans | head -6; fail=1; continue; fi; \
	  case "`grep '^says ' $(C_OUT)/am_ans`" in *"[profile=standard, target=amiga]"*) ;; *) echo "selfhost-amiga: message lost the amiga profile tag $$name"; fail=1; continue;; esac; \
	  if [ ! -s $(AMIGA_OUT)/am_p ]; then echo "selfhost-amiga: EMPTY binary $$name"; fail=1; continue; fi; \
	  out=$$(vamos $(AMIGA_OUT)/am_p 2>/dev/null); exp=$$(cat examples/$$name.expected); \
	  if [ "$$out" != "$$exp" ]; then echo "selfhost-amiga: VAMOS $$name (the port's binary must RUN correctly)"; diff <(echo "$$exp") <(echo "$$out") | head; fail=1; continue; fi; \
	done; \
	rm -f $(C_OUT)/rune_am.c $(AMIGA_OUT)/rune_am; \
	if [ $$fail -eq 0 ]; then \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/rune_am.c tests/rune/ram_roundtrip.exl >/dev/null 2>&1 \
	    || { echo "selfhost-amiga: PORT rejected the rune-over-RAM witness"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  $(AMIGA_GCC) -noixemul -O2 $(CC_QUIET) -I src -o $(AMIGA_OUT)/rune_am $(C_OUT)/rune_am.c tests/rune/ram_roundtrip_stub.c $(SYS_AMIGA) -lm \
	    || { echo "selfhost-amiga: rune-over-RAM cross-compile failed"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  rout=$$(vamos $(AMIGA_OUT)/rune_am 2>/dev/null); rexp=$$(printf '11\n22\n0\n305419896'); \
	  if [ "$$rout" != "$$rexp" ]; then echo "selfhost-amiga: rune-over-RAM VAMOS round-trip WRONG (m68k volatile lowering):"; echo "$$rout"; fail=1; fi; \
	  \
	  rm -f $(C_OUT)/ward_am.c $(AMIGA_OUT)/ward_am; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/ward_am.c tests/ward/ward_roundtrip.exl >/dev/null 2>&1 \
	    || { echo "selfhost-amiga: PORT rejected the ward-over-RAM witness"; fail=1; }; \
	  test -s $(C_OUT)/ward_am.c || { echo "selfhost-amiga: EMPTY ward-over-RAM emission (floor)"; fail=1; }; \
	  $(AMIGA_GCC) -noixemul -O2 $(CC_QUIET) -I src -o $(AMIGA_OUT)/ward_am $(C_OUT)/ward_am.c tests/ward/ward_roundtrip_stub.c $(SYS_AMIGA) -lm \
	    || { echo "selfhost-amiga: ward-over-RAM cross-compile failed"; fail=1; }; \
	  test -x $(AMIGA_OUT)/ward_am || { echo "selfhost-amiga: ward-over-RAM produced no m68k binary (floor)"; fail=1; }; \
	  wout=$$(vamos $(AMIGA_OUT)/ward_am 2>/dev/null); wexp=$$(printf '43981\n4660\n255'); \
	  if [ "$$wout" != "$$wexp" ]; then \
	    echo "selfhost-amiga: ward-over-RAM VAMOS round-trip WRONG - the field offsets do not mean on m68k what they mean on the host:"; \
	    echo "  got: $$wout"; fail=1; fi; \
	fi; \
	rm -f $(C_OUT)/seal_am.c $(AMIGA_OUT)/seal_am $(AMIGA_OUT)/seal_am0 $(C_OUT)/seal_am.o \
	      $(C_OUT)/seal_none.c $(AMIGA_OUT)/seal_none0 $(C_OUT)/seal_none.o; \
	if [ $$fail -eq 0 ]; then \
	  test -s tests/seal/amiga_callpath.expected || { echo "selfhost-amiga: MISSING/EMPTY tests/seal/amiga_callpath.expected"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  $(EXILC_BIN) --target amiga --c-out $(C_OUT)/seal_am.c --link $(SYS_AMIGA) -o $(AMIGA_OUT)/seal_am0 tests/seal/amiga_callpath.exl >/dev/null 2>&1 \
	    || { echo "selfhost-amiga: PORT rejected the seal call-path witness"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  $(AMIGA_GCC) -noixemul -O2 $(CC_QUIET) -I src -o $(AMIGA_OUT)/seal_am $(C_OUT)/seal_am.c $(SYS_AMIGA) -lm \
	    || { echo "selfhost-amiga: seal call-path cross-compile failed (Disable/Enable seam)"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  sout=$$(vamos $(AMIGA_OUT)/seal_am 2>/dev/null); sexp=$$(cat tests/seal/amiga_callpath.expected); \
	  if [ "$$sout" != "$$sexp" ]; then \
	    echo "selfhost-amiga: seal call-path VAMOS run WRONG (exec Disable/Enable pairing):"; \
	    diff <(echo "$$sexp") <(echo "$$sout") | head -6; fail=1; fi; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  $(AMIGA_GCC) -noixemul -O2 $(CC_QUIET) -I src -c -o $(C_OUT)/seal_am.o $(C_OUT)/seal_am.c \
	    || { echo "selfhost-amiga: seal object compile failed"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  $(EXILC_BIN) --target amiga --c-out $(C_OUT)/seal_none.c --link $(SYS_AMIGA) -o $(AMIGA_OUT)/seal_none0 examples/amiga_hello.exl >/dev/null 2>&1 \
	    && $(AMIGA_GCC) -noixemul -O2 $(CC_QUIET) -I src -c -o $(C_OUT)/seal_none.o $(C_OUT)/seal_none.c \
	    || { echo "selfhost-amiga: pay-for-use CONTROL build failed (examples/amiga_hello.exl)"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  used=`$(AMIGA_NM) $(C_OUT)/seal_am.o 2>/dev/null | grep -c '_sys_seal_'`; \
	  none=`$(AMIGA_NM) $(C_OUT)/seal_none.o 2>/dev/null | grep -c '_sys_seal_'`; \
	  if [ "$$used" != "2" ]; then \
	    echo "selfhost-amiga: the seal program's OBJECT names $$used seam symbols, expected 2"; fail=1; \
	  elif [ "$$none" != "0" ]; then \
	    echo "selfhost-amiga: PAY-FOR-USE broken — a seal-free program's object names $$none seam symbols"; fail=1; fi; \
	fi; \
	rm -f $(C_OUT)/seal_cram.c $(AMIGA_OUT)/seal_cram; \
	if [ $$fail -eq 0 ]; then \
	  test -s tests/seal/consumer_ram.amiga.expected \
	    || { echo "selfhost-amiga: MISSING/EMPTY tests/seal/consumer_ram.amiga.expected"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/seal_cram.c tests/seal/consumer_ram.exl >/dev/null 2>&1 \
	    || { echo "selfhost-amiga: PORT rejected the sealed-sequence witness"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  $(AMIGA_GCC) -noixemul -O2 -fno-strict-aliasing $(CC_QUIET) -I src -o $(AMIGA_OUT)/seal_cram \
	    $(C_OUT)/seal_cram.c tests/seal/consumer_ram_stub.c $(SYS_AMIGA) -lm \
	    || { echo "selfhost-amiga: sealed-sequence cross-compile failed"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  cout=$$(vamos $(AMIGA_OUT)/seal_cram 2>/dev/null); cexp=$$(cat tests/seal/consumer_ram.amiga.expected); \
	  if [ "$$cout" != "$$cexp" ]; then \
	    echo "selfhost-amiga: sealed SEQUENCE ran wrong on m68k (order, offset, or DMACON restore):"; \
	    diff <(echo "$$cexp") <(echo "$$cout") | head -8; fail=1; fi; \
	fi; \
	tcd=$(C_OUT)/tcprefix; rm -rf $$tcd; mkdir -p $$tcd/bin; \
	printf '#!/bin/sh\ntouch %s/called\nexit 0\n' "$$tcd" > $$tcd/bin/m68k-amigaos-gcc; \
	chmod +x $$tcd/bin/m68k-amigaos-gcc; \
	EXILE_TOOLCHAIN=$$tcd $(EXILC_BIN) --target amiga --c-out $(C_OUT)/tcenv.c \
	   -o $(AMIGA_OUT)/tcenv examples/amiga_hello.exl >/dev/null 2>&1; \
	if [ ! -f $$tcd/called ]; then \
	  echo "selfhost-amiga: \$$EXILE_TOOLCHAIN was NOT honoured — the override named a prefix and the driver went elsewhere (register #3 regressed)"; fail=1; fi; \
	rm -f $$tcd/called; \
	$(EXILC_BIN) --target amiga --c-out $(C_OUT)/tcenv.c \
	   -o $(AMIGA_OUT)/tcenv examples/amiga_hello.exl >/dev/null 2>&1; \
	if [ -f $$tcd/called ]; then \
	  echo "selfhost-amiga: the stub was invoked with NO override set — the fallback is not the fallback"; fail=1; fi; \
	rm -rf $$tcd; \
	: > $(AMIGA_OUT)/libroot_am; \
	if [ $$fail -eq 0 ]; then \
	  $(EXILC_BIN) --target amiga --lib std=tests/libroot/roots/a --c-out $(C_OUT)/libroot_am.c --link $(SYS_AMIGA) \
	     -o $(AMIGA_OUT)/libroot_am tests/libroot/run_a_module_with_its_c_file_beside_it.exl >/dev/null 2>&1 \
	    || { echo "selfhost-amiga: PORT did not build a program whose library-root module brings its C file (tests/libroot/roots/a/seam.c)"; fail=1; }; \
	  test -s $(AMIGA_OUT)/libroot_am || { echo "selfhost-amiga: EMPTY library-root binary (floor)"; fail=1; }; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  lout=$$(vamos $(AMIGA_OUT)/libroot_am 2>/dev/null); \
	  if [ "$$lout" != "7" ]; then echo "selfhost-amiga: library-root VAMOS run WRONG - the root module's C file is not the one linked: $$lout"; fail=1; fi; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-amiga: clean ($$n examples: the port's status, C, message and stderr the reference's, captured, and its m68k binary runs to .expected under vamos; \$$EXILE_TOOLCHAIN honoured (a stub prefix RECORDS the call) and ignored when unset; rune-over-RAM runs 11/22/0/305419896 and ward-over-RAM runs 43981/4660/255 on m68k under vamos; seal call-path runs nested on m68k through exec Disable/Enable — the SEAM, not the masking: vamos has nothing to race, interleaving stays registered for FS-UAE; pay-for-use measured on the OBJECT, 2 vs 0; the sealed blitter sequence RUNS on m68k 3/2544/64/32832 over RAM — the chipset itself is above vamos, so this proves the SEQUENCE and the seam, not the registers; a library root's module with its C file beside it builds under --lib and runs 7 on m68k)"; \
	else exit 1; fi

# ===== Freestanding codegen mode (--freestanding) =====
#
# `freestanding_*.exl` examples are gated two ways:
#   (1) nm-clean — the emitted C, compiled `-ffreestanding` with the
#       stack-protector/PIC build artifacts off, may reference ONLY the
#       __ex_* helpers + the sys_* seam.  Any libc symbol (printf/strlen/
#       memset/malloc/...) is a hard failure — that nm-clean object IS the
#       definition of done for the freestanding floor.
#   (2) functional — link the emitted C against runtime/freestanding.c +
#       sys_host.c (the host crt bootstraps `main`; sys_host is the host
#       backend), run, diff examples/NAME.expected.  The same .exl also
#       rides verify-host / verify-amiga via the libc-printf path with a
#       byte-identical .expected.
FS_OUT       := $(OUT)/freestanding
FS_RUNTIME   := runtime/freestanding.c
FREESTANDING_EXAMPLES := $(filter freestanding_%, $(EXAMPLE_NAMES))

verify-freestanding-%: $(EXILC_BIN)
	@mkdir -p $(C_OUT) $(FS_OUT)
	@$(EXILC_BIN) --target c --freestanding --c-out $(C_OUT)/$*.fs.c examples/$*.exl >/dev/null
	@$(CC) $(CFLAGS) -ffreestanding -fno-stack-protector -fno-pic -I runtime \
		-c $(C_OUT)/$*.fs.c -o $(FS_OUT)/$*.o
	@leak=$$(nm -u $(FS_OUT)/$*.o | awk '{print $$NF}' | grep -vE '^(__ex_|sys_)' || true); \
	if [ -n "$$leak" ]; then \
		echo "verify-freestanding-$*: LIBC LEAK -> $$leak"; exit 1; fi
	@$(CC) -I runtime $(C_OUT)/$*.fs.c $(FS_RUNTIME) $(SYS_HOST) -o $(FS_OUT)/$*
	@if [ ! -f examples/$*.expected ]; then \
		echo "verify-freestanding-$*: missing examples/$*.expected"; exit 1; fi
	@actual=$$($(FS_OUT)/$*); expected=$$(cat examples/$*.expected); \
	if [ "$$actual" = "$$expected" ]; then \
		echo "verify-freestanding-$*: ok (nm-clean + output)"; \
	else \
		echo "verify-freestanding-$*: FAIL"; \
		diff <(echo "$$expected") <(echo "$$actual"); exit 1; \
	fi

verify-freestanding: $(FREESTANDING_EXAMPLES:%=verify-freestanding-%)

# ===== The golden corpus =====
#
# Canonical dumps of every example, committed under tests/golden/: tokens, AST,
# typed IR and the IR after drop. The reference wrote them while it was in the
# tree; the port is held to them by `selfhost-port-tokens`, `-ast`, `-ir`,
# `-drop-ir` and `-golden-ir` below. A new example's dumps are the port's,
# written by `make expect SET=golden-tokens NAME=<example>` (and golden-ast,
# golden-ir, golden-ir-drop) and read by the review (tests/README.md).
# `multi_file` lives in a subdir and uses a bespoke entry path - out of the flat
# corpus.

SELFHOST_GOLDEN := tests/golden
SELFHOST_TOKENS := $(SELFHOST_GOLDEN)/tokens
SELFHOST_AST    := $(SELFHOST_GOLDEN)/ast
SELFHOST_IR     := $(SELFHOST_GOLDEN)/ir
SELFHOST_IR_DROP := $(SELFHOST_GOLDEN)/ir-drop

.PHONY: selfhost-port-tokens selfhost-port-errors selfhost-port-ast selfhost-port-parse-errors selfhost-port-ir

# ===== K4 (register #310) - the reference's answers, captured =====
#
# A gate reads the reference's half of each fixture from a capture beside it -
# `.reference`, `.oracle`, the dumps of tests/golden/ir and ir-drop - and its
# first step, `$(CAPTURE) check SET`, refuses one that is missing, empty or made
# from a fixture that has changed since, by name; the gate runs no reference. A
# capture's key is the md5 of every file it was made from - the fixture, what its
# `use` items reach, the C linked into a run it reports - in the set's
# capture.keys. Where a gate compares the port's C with the reference's, a
# capture reporting C holds the class, then the md5 of the reference's C
# (`c <md5>`), then the run's output or cc's line.
#
# The reference left the tree after the commit tools/capture/AFTER-TAG names:
# nothing writes or verifies a capture against it again. A new fixture's answer
# is written by hand in the fixture and its C taken from the port, and a capture
# whose question a round changes is answered that way again (tests/README.md):
#   make expect SET=<set> NAME=<fixture>   the port's answer, written where the
#                     set's gate reads it once it is the hand-written one, its C
#                     left in _build/expect for the review
#   capture-selftest  `check` and `expect` name each defect planted in a set made
#                     for them, and pass the set as made
.PHONY: capture-selftest expect
capture-selftest:
	@$(CAPTURE) selftest
expect: $(EXILC_BIN)
	@test -n "$(SET)" && test -n "$(NAME)" || { echo "expect: SET=<set> NAME=<fixture> are required"; exit 1; }; \
	EXILC_BIN=$(EXILC_BIN) $(CAPTURE) expect $(SET) $(NAME)

# ===== Self-host PORT verification — exile lexer vs golden corpus =====
#
# This runs the *exile port* (the compiled `lexer::tokenize`) over every
# example and diffs its token dump against the committed golden.
#
# Two renderings are deliberately deferred (no prelude primitive yet):
# the float literal VALUE (`(Float ?? w)`
# vs OCaml's `%h` hex form) and string-escape DECODING (raw vs decoded
# `(String …)` content).  Both are masked before the compare, so a
# divergence on anything else — token type, position, count, ordering,
# or the f32/f64 width tag — still fails.  The deferring examples are
# printed every run so the debt stays visible, never silently passed.
selfhost-port-tokens: $(SEEDC_LEXER)
	@mask='s/\(Float [^ ]+ /(Float /; s/\(String .*\) @/(String) @/'; \
	fail=0; clean=0; defer=""; \
	for name in $(EXAMPLE_NAMES); do \
		if [ ! -f $(SELFHOST_TOKENS)/$$name.tokens ]; then \
			echo "selfhost-port-tokens: MISSING $(SELFHOST_TOKENS)/$$name.tokens"; \
			echo "  This used to skip, and a skipped example still counted as a checked"; \
			echo "  one. A new example's dumps: make expect SET=golden-tokens NAME=$$name (tests/README.md)."; \
			fail=1; continue; \
		fi; \
		actual=$$(mktemp); \
		echo "examples/$$name.exl" | $(SEEDC_LEXER) > $$actual 2>/dev/null; \
		if diff -q $(SELFHOST_TOKENS)/$$name.tokens $$actual >/dev/null; then \
			clean=$$((clean+1)); \
		elif diff <(sed -E "$$mask" $(SELFHOST_TOKENS)/$$name.tokens) <(sed -E "$$mask" $$actual) >/dev/null; then \
			defer="$$defer $$name"; \
		else \
			echo "selfhost-port-tokens: REGRESSION $$name"; \
			diff $(SELFHOST_TOKENS)/$$name.tokens $$actual | head -12; \
			fail=1; \
		fi; \
		rm $$actual; \
	done; \
	echo "selfhost-port-tokens: $$clean/$(words $(EXAMPLE_NAMES)) byte-identical; deferred (float-value/string-escape):$$defer"; \
	if [ $$fail -eq 0 ]; then echo "selfhost-port-tokens: clean (no structural regressions)"; else exit 1; fi

# Verify the PORT reports lexical errors with the same diagnostic the
# OCaml oracle does.  Each fixture in lex_errors/ holds one lexical error;
# compare the port's stderr (the CompileError Display) against the FIRST
# line of the OCaml `show_error` output — lines 2-3 (the source echo +
# caret) are a driver-level presentation layer the lexer port doesn't
# emit.  Exercises the `try`/Result error threading that the valid-only
# token corpus can't reach.
# ===== The no-fabrication policy =====
#
# A fallback that emits something LOOKING like a result is worse than a crash: it
# turns a compiler bug into a confusing error from `cc`, or into code that runs.
# `<ctype?>` / `<mangle?>` / `/*stmt?*/` / `?concat?` / `<cvoid?>` were all dead on
# the whole valid corpus (measured), so they never helped a real program — they only
# ever hid a bug.  They are `ice()` now, and this gate keeps them from coming back.
#
# The signature is `?` in an emitted literal, and it is chosen because it is
# EXHAUSTIVE rather than conventional: `?` appears ZERO times in the C the reference
# emits for all 90 examples, so any `?` a codegen literal can put into the output is
# a marker by construction.  A first cut grepped for the marker SHAPE (`"<...?>"`)
# and let the historical `"<ctype?> "` back in on a trailing space — the shape is not
# the invariant, the character is.
#
# Three are legitimate, each excluded by name, not by pattern, so a new exception has
# to be argued for rather than slipped in: the ternary in `println(<bool>)`, spelled
# with an escaped quote (`) ? \"`); the one in the step of a `for` that asks before it
# whether there is another turn (`" ? ("`); and the `"\\?"` a text's `?` after a `?` is
# written as, for C89 reads two of them as the start of a trigraph.
.PHONY: selfhost-no-fabrication

# Two halves, because the first one alone was scoped to the file where the
# family happened to be found.  A `?` shipped into the emitted C from
# typecheck.exl's mangler (`ex_apply2_?`), which the source scan never looked
# at: the PROPERTY was right, its SCOPE was one file.
#
# Half 1 scans every source that produces a NAME (codegen / typecheck / drop),
# with full-line comments stripped so prose about the rule cannot trip it.  The
# one legitimate marker is whitelisted by an intent TAG, not by its file: a
# latch-and-continue compiler must be able to name an unnameable type after a
# diagnostic is latched (proven by `vec_unbound_tparam`, where aborting instead
# replaced the user's error with a crash).
# Half 2 is the half with real teeth: it scans the ARTIFACT.  No emitted C may
# contain a `?` glued to an identifier, whatever file the literal lived in. What
# stands between quotes there is a text of the program's own and names nothing.
NAME_SOURCES := src/codegen.exl src/typecheck.exl src/drop.exl

selfhost-no-fabrication: $(SEEDC_EXILC)
	@hits=""; \
	for src in $(NAME_SOURCES); do \
	  h=$$(sed 's,^[[:space:]]*//.*,,' $$src \
	       | grep -nE '"[^"]*\?[^"]*"' \
	       | grep -vF ') ? \"' \
	       | grep -vF '" ? ("' \
	       | grep -vF '"\\?"' \
	       | grep -vF 'internal:' \
	       | grep -vF 'no-fabrication: sole marker' || true); \
	  if [ -n "$$h" ]; then hits="$$hits$$src:$$h\n"; fi; \
	done; \
	if [ -n "$$hits" ]; then \
	  echo "selfhost-no-fabrication: a name-producing literal would put '?' into the output —"; \
	  echo "  a fallback that fabricates a plausible token instead of calling ice():"; \
	  printf "  $$hits"; \
	  exit 1; \
	fi; \
	scanned=0; bad=0; \
	for f in $(patsubst %,examples/%.exl,$(EXAMPLE_NAMES)) tests/mono/*.exl tests/lint/*.exl tests/xprod/*.exl; do \
	  [ -f $$f ] || continue; \
	  scanned=$$((scanned+1)); \
	  rm -f $(C_OUT)/fabscan.c; \
	  $(SEEDC_EXILC) --target c --c-out $(C_OUT)/fabscan.c $$f >/dev/null 2>&1; \
	  if [ ! -s $(C_OUT)/fabscan.c ]; then \
	    echo "selfhost-no-fabrication: EMPTY C for $$f (scan floor)"; bad=$$((bad+1)); continue; \
	  fi; \
	  sed -E 's/"([^"\\]|\\.)*"//g' $(C_OUT)/fabscan.c > $(C_OUT)/fabscan.names; \
	  if grep -qE '[A-Za-z0-9_]\?' $(C_OUT)/fabscan.names; then \
	    echo "selfhost-no-fabrication: '?' glued to an identifier in the C for $$f"; \
	    grep -nE '[A-Za-z0-9_]\?' $(C_OUT)/fabscan.names | head -3 | sed 's/^/  /'; \
	    bad=$$((bad+1)); \
	  fi; \
	done; \
	if [ $$bad -ne 0 ]; then exit 1; fi; \
	echo "selfhost-no-fabrication: clean (no name literal, and no '?' in $$scanned emitted files)"

# ===== Typecheck diagnostics =====
#
# Same shape as selfhost-port-errors (lexer, 12) and -parse-errors (46): each
# fixture is a program the reference implementation REJECTS, and both compilers
# must produce the SAME first line — message and position.
#
# The corpus grows one error FAMILY at a time.  A family is done when its fixtures
# agree; a family not yet ported simply has no fixtures here yet, so the gate stays
# meaningful (green) instead of permanently red.
.PHONY: selfhost-port-tc-errors

selfhost-port-tc-errors: host-selfhost-tc $(EXILC_BIN)
	@$(CAPTURE) check port-tc-errors || exit 1; \
	fail=0; n=0; emit=0; \
	for f in src/tc_errors/*.exl; do \
	  n=$$((n+1)); \
	  oc=$$(cat $${f%.exl}.reference); \
	  pt=$$(echo $$f | $(HOST_OUT)/selfhost_tc 2>&1 >/dev/null | head -1); \
	  if [ "$$oc" = "$$pt" ] && [ -n "$$pt" ]; then \
	    : ; \
	  else \
	    echo "selfhost-port-tc-errors: MISMATCH $$(basename $$f)"; \
	    echo "  oracle: $$oc"; \
	    echo "  port:   $$pt"; \
	    fail=1; \
	  fi; \
	  rm -f $(C_OUT)/tce_emit.c; \
	  px=$$($(EXILC_BIN) --target c --c-out $(C_OUT)/tce_emit.c $$f 2>&1 >/dev/null | head -1); \
	  if [ "$$px" != "$$oc" ]; then \
	    echo "selfhost-port-tc-errors: MISMATCH through $(EXILC_BIN) $$(basename $$f)"; \
	    echo "  oracle: $$oc"; echo "  port:   $$px"; fail=1; \
	  fi; \
	  if [ -f $(C_OUT)/tce_emit.c ]; then \
	    echo "selfhost-port-tc-errors: EMITTED $$(basename $$f) - the port wrote C for a program the reference refuses"; \
	    echo "  the message is only half the verdict; a check the port skips reaches the reader as C their compiler rejects"; \
	    emit=$$((emit+1)); fail=1; \
	  fi; \
	done; \
	rm -f $(C_OUT)/tce_emit.c; \
	want=$(call tracked_present,src/tc_errors/*.exl); \
	if [ $$n -lt $$want ] || [ $$n -lt 1 ]; then \
	  echo "selfhost-port-tc-errors: walked $$n fixtures, $$want are tracked - the corpus is missing files."; \
	  echo "  A gate with nothing to check reads as clean.  Floor the count."; \
	  exit 1; \
	fi; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-port-tc-errors: clean ($$n fixtures, the typecheck root and $(EXILC_BIN) == oracle line 1, and the port wrote C for none of them)"; \
	else \
	  if [ $$emit -gt 0 ]; then echo "  $$emit fixture(s) reached an EMISSION, which is the accept-side of the same defect"; fi; \
	  exit 1; fi

# ===== Fixtures the REFERENCE cannot compile =====
#
# Every other differential gate runs both compilers and compares them. These
# cannot: the reference ABORTS on them, so there is nothing to compare and the
# probe runner would classify the run as a crash rather than a measurement.
#
# A fixture here needs a register entry naming the reference's defect. The gate
# pins both halves: the reference still ABORTS (so the fixture keeps describing
# what it was written for, and goes red the day the reference is fixed), and the
# port builds it, runs it, and prints exactly its `.expected` - or, for a
# `refuse_` fixture, refuses it in the line its `.expected` holds and writes no
# C: a program the reference aborts on that has no C to be given, where the
# port's line replaces the abort (#333).
#
# The abort is recognised by its MARKER, not by its status. An assertion failure
# exits 1, and so does an ordinary refusal - so a reference fixed by REFUSING
# this input instead would have left the gate green and the register entry alive
# past its subject, which is the one thing this directory promises not to do.
#
# Addresses are normalised before comparing - `0x...` becomes `0xADDR` - because
# an address differs per run and pinning one would make the gate lie about what
# it checks.
#
# A `refuse_compiled_` fixture is the other kind: the reference COMPILES it, its
# capture the status 0 and its C's md5, and the user decided the port refuses it
# all the same (an unread extern holding a `c_void` in a tuple or an array, the
# return of B1). The gate pins that the reference still compiles it and that the
# port refuses it in its `.expected` line, writing no C.
.PHONY: selfhost-refdefect

# ===== emissions the reference produces and its own artefact cannot use =====
#
# Neither class here fits `tests/refdefect`, whose contract is that the reference
# ABORTS.  These two compile cleanly; what is wrong is what comes out.
#
#   class A (named_*)   the reference emits declarations - `#include <string.h>`
#                       and struct declarations for a named prelude type - that
#                       its own C never references.  The port materialises
#                       prelude methods on demand and emits neither.
#   class B (dropped_*) the reference keeps an uncalled method's body and drops
#                       the prelude method that body calls, so its own C fails to
#                       LINK.  The port's demand fixpoint sees the call.
#
# Both assertions are computed rather than spelled out: class A reads the DIFF and
# requires every line unique to the reference to be a declaration, and every such
# declaration to be mentioned exactly once in the reference's own output - the day
# one is used, the justification is gone and this goes red.
# ===== owners released on a loop jump =====
#
# A `break` or `continue` leaves an iteration before its body's closing drops run.
# The reference passes a jump through the drop pass with no drops at all, so both
# compilers lost one allocation per jump for every owner born in the loop; the
# port now releases exactly those owners before jumping.  A LANGUAGE-zone
# divergence, gated behaviourally: the emitted C cannot be compared with the
# reference's, so each fixture is RUN with the host seam's allocation witness on
# and its whole stdout - values and the final balance - is compared.
selfhost-loopdrop: $(EXILC_BIN)
	@fail=0; n=0; sig=""; \
	rm -rf $(C_OUT)/ld; mkdir -p $(C_OUT)/ld; \
	test -s tests/loopdrop/witness_control.c || { echo "selfhost-loopdrop: MISSING/EMPTY tests/loopdrop/witness_control.c"; exit 1; }; \
	cc -ansi -pedantic -Wall -Werror -o $(C_OUT)/ld/wc tests/loopdrop/witness_control.c $(SYS_HOST) \
	  || { echo "selfhost-loopdrop: the witness control does not build"; exit 1; }; \
	off=`$(C_OUT)/ld/wc`; \
	test -z "$$off" || { echo "selfhost-loopdrop: the allocation witness is ON by default - every program that allocates would gain a line of stdout ($$off)"; exit 1; }; \
	on=`EXILE_ALLOC_WITNESS=1 $(C_OUT)/ld/wc`; \
	test "$$on" = "alloc-balance 1" || { echo "selfhost-loopdrop: the witness cannot SEE a leak (got '$$on', want 'alloc-balance 1') - every fixture below would read zero regardless"; exit 1; }; \
	test -s tests/loopdrop/witness_poison.c || { echo "selfhost-loopdrop: MISSING/EMPTY tests/loopdrop/witness_poison.c"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -o $(C_OUT)/ld/wp tests/loopdrop/witness_poison.c $(SYS_HOST) \
	  || { echo "selfhost-loopdrop: the poison control does not build"; exit 1; }; \
	EXILE_ALLOC_WITNESS=1 $(C_OUT)/ld/wp >/dev/null \
	  || { echo "selfhost-loopdrop: a released block does not come back poisoned at -O2 - a use-after-free would read the old value and look correct"; exit 1; }; \
	sig="the witness is off by default, sees a planted leak, and poisons what it releases even at -O2;"; \
	for f in tests/loopdrop/*.exl; do \
	  b=`basename $$f .exl`; exp=`dirname $$f`/$$b.expected; \
	  test -s $$f || { echo "selfhost-loopdrop: MISSING/EMPTY $$f"; fail=1; continue; }; \
	  test -s $$exp || { echo "selfhost-loopdrop: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  grep -q '^alloc-balance 0$$' $$exp || { echo "selfhost-loopdrop: $$exp does not assert a zero balance - the fixture would pin a value and not the leak"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  rm -f $(C_OUT)/ld/$$b.c $(C_OUT)/ld/$$b $(C_OUT)/ld/$$b.out; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/ld/$$b.c $$f >/dev/null 2>&1 \
	    || { echo "selfhost-loopdrop: $$b was REJECTED"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(C_OUT)/ld/$$b $(C_OUT)/ld/$$b.c $(SYS_HOST) \
	    || { echo "selfhost-loopdrop: $$b emits C that is not clean at -O2"; fail=1; continue; }; \
	  EXILE_ALLOC_WITNESS=1 $(C_OUT)/ld/$$b > $(C_OUT)/ld/$$b.out 2>&1; \
	  if ! cmp -s $(C_OUT)/ld/$$b.out $$exp; then \
	    echo "selfhost-loopdrop: OUTPUT $$b"; diff $$exp $(C_OUT)/ld/$$b.out | head -6; fail=1; \
	  fi; \
	done; \
	rm -rf $(C_OUT)/ld; \
	want=$(call tracked_present,tests/loopdrop/*.exl); if [ $$n -lt $$want ]; then echo "selfhost-loopdrop: walked $$n fixtures, $$want are tracked"; exit 1; fi; \
	test $$n -ge 8 || { echo "selfhost-loopdrop: only $$n fixtures ran - the break and continue arms, the nesting, the declared-before and reassigned owners, the depth restore, the owner a defer consumes and the control each need one"; exit 1; }; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-loopdrop: clean ($$sig $$n fixtures RUN with the witness on, every one ending at alloc-balance 0 - break, continue, nesting, an owner declared before the loop, one reassigned inside it, an outer jump after an inner loop, an owner the iteration's defer consumes, and a loop with no jump)"; \
	else exit 1; fi

# The port's enum-release glue (#128: the reference never releases an enum
# whose payload owns), struck from its C where a gate holds the rest to the
# reference's - a `released_` fixture of tests/refemit, a fixture named in
# XPROD_RELEASED: each forward declaration, each body and each call statement,
# and the blank line that opens a declaration's or a body's block.
DROP_ENUM_GLUE :=function flush() { if (blank) { print ""; blank = 0 } }; \
  /^static void __drop_enum_[0-9]+\(struct ex_[A-Za-z0-9_]+ \*__e\);$$/ { blank = 0; next }; \
  /^static void __drop_enum_[0-9]+\(struct ex_[A-Za-z0-9_]+ \*__e\) \{$$/ { blank = 0; inb = 1; next }; \
  inb { if ($$0 == "}") inb = 0; next }; \
  /^ +__drop_enum_[0-9]+\(&[A-Za-z_][A-Za-z0-9_]*\);$$/ { next }; \
  /^$$/ { flush(); blank = 1; next }; \
  { flush(); print }; \
  END { flush() }

# How many bytes a `String`'s buffer was taken with (#531): the port's String
# carries it, and the reference's gives back a count of its own, one byte fewer
# than `build` took. Struck from the port's C where a gate holds the rest to the
# reference's: the field in the struct, the line that sets it where a text is
# copied in, and what `free` gives back.
STRING_CAP :=s/^(struct ex_String \{ unsigned char \*ptr; unsigned long len;) unsigned long cap;/\1/; \
  /^ +__exile_ret\.cap = n \+ 1;$$/d; \
  s/(\(\(void \*\)\(self\.ptr\)\), self\.)cap\);$$/\1len + ((unsigned long)1));/

selfhost-refemit: $(EXILC_BIN)
	@$(CAPTURE) check refemit || exit 1; \
	na=0; nb=0; nr=0; fail=0; \
	rm -rf $(C_OUT)/re; mkdir -p $(C_OUT)/re; \
	for f in tests/refemit/*.exl; do \
	  b=`basename $$f .exl`; exp=tests/refemit/$$b.expected; \
	  test -s $$f || { echo "selfhost-refemit: MISSING/EMPTY $$f"; fail=1; continue; }; \
	  test -s $$exp || { echo "selfhost-refemit: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  rm -f $(C_OUT)/re/o.c $(C_OUT)/re/p.c $(C_OUT)/re/ps.c $(C_OUT)/re/pn.c $(C_OUT)/re/d.txt \
	        $(HOST_OUT)/re_p $(C_OUT)/re/run.txt; \
	  cap=tests/refemit/$$b.reference; oe=`sed -n '1s/^exit //p' $$cap`; sed '1,/^the C:$$/d' $$cap > $(C_OUT)/re/o.c; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/re/p.c $$f >/dev/null 2>&1; pe=$$?; \
	  if [ $$oe -ne 0 ] || [ $$pe -ne 0 ]; then \
	    echo "selfhost-refemit: $$b is REFUSED (oracle=$$oe port=$$pe) - this directory is for programs both sides accept"; \
	    fail=1; continue; \
	  fi; \
	  test -s $(C_OUT)/re/o.c || { echo "selfhost-refemit: EMPTY reference C for $$b"; fail=1; continue; }; \
	  [ "c `md5sum < $(C_OUT)/re/o.c | cut -c1-32`" = "`sed -n 2p $$cap`" ] || { echo "selfhost-refemit: $$cap - its C is not the C its md5 line names"; fail=1; continue; }; \
	  test -s $(C_OUT)/re/p.c || { echo "selfhost-refemit: EMPTY port C for $$b"; fail=1; continue; }; \
	  case "$$b" in \
	    named_*|released_*) \
	      pc=$(C_OUT)/re/p.c; \
	      case "$$b" in \
	        released_*) \
	          nr=`expr $$nr + 1`; \
	          if grep -q '__drop_enum_' $(C_OUT)/re/o.c; then \
	            echo "selfhost-refemit: $$b - the reference releases the enum itself, so the port's release is no longer its own - move the file under named_"; \
	            fail=1; continue; \
	          fi; \
	          if ! grep -q '__drop_enum_' $(C_OUT)/re/p.c; then \
	            echo "selfhost-refemit: $$b - the port's C has no __drop_enum_ glue: it no longer releases the enum the reference leaks (#128), so the file is named_ again or a release went missing"; \
	            fail=1; continue; \
	          fi; \
	          awk '$(DROP_ENUM_GLUE)' $(C_OUT)/re/p.c > $(C_OUT)/re/ps.c; pc=$(C_OUT)/re/ps.c; \
	          if grep -q '__drop_enum_' $$pc; then \
	            echo "selfhost-refemit: $$b - the port names __drop_enum_ outside a declaration, a body or a call statement of the glue"; \
	            grep -n '__drop_enum_' $$pc | head -4; fail=1; continue; \
	          fi; \
	          ;; \
	        *) na=`expr $$na + 1`;; \
	      esac; \
	      sed -E '$(STRING_CAP)' $$pc > $(C_OUT)/re/pn.c; \
	      if grep -q '^struct ex_String {' $$pc && cmp -s $$pc $(C_OUT)/re/pn.c; then \
	        echo "selfhost-refemit: $$b - the port's String no longer carries the bytes its buffer was taken with (#531), so there is nothing to strike: retire STRING_CAP"; \
	        fail=1; continue; \
	      fi; \
	      diff $(C_OUT)/re/o.c $(C_OUT)/re/pn.c > $(C_OUT)/re/d.txt; \
	      if [ `grep -c '^>' $(C_OUT)/re/d.txt` -ne 0 ]; then \
	        echo "selfhost-refemit: $$b - the PORT emits lines the reference does not; the registered difference is one-way"; \
	        grep '^>' $(C_OUT)/re/d.txt | head -4; \
	        if [ "$$pc" = "$(C_OUT)/re/p.c" ] && grep -q '__drop_enum_' $(C_OUT)/re/p.c; then \
	          echo "  the port releases an enum here (__drop_enum_ glue) that the reference never releases (#128) - the file belongs under released_"; \
	        fi; \
	        if grep -q '^host-c [0-9a-f]' $$cap; then \
	          dropped=`sed -n 's/^dropped //p' $$cap`; defined=`sed -n 's/^defined//p' $$cap`; \
	          if [ -n "$$dropped" ] && [ -z "$$defined" ]; then \
	            echo "  the reference does not BUILD this one either: it calls $$dropped and never defines it, so those lines are a callee it dropped - the file belongs under dropped_"; \
	          fi; \
	        fi; \
	        fail=1; continue; \
	      fi; \
	      if [ `grep -c '^<' $(C_OUT)/re/d.txt` -eq 0 ]; then \
	        echo "selfhost-refemit: $$b no longer diverges - the reference stopped emitting the dead declarations, so retire its register entry"; \
	        fail=1; continue; \
	      fi; \
	      bad=`grep '^<' $(C_OUT)/re/d.txt | grep -vcE '^< (#include <string\.h>|struct ex_[A-Za-z0-9_]+ \{.*\};)$$'`; \
	      if [ "$$bad" -ne 0 ]; then \
	        echo "selfhost-refemit: $$b - the difference is no longer declarations alone, so it is no longer harmless"; \
	        grep '^<' $(C_OUT)/re/d.txt | grep -vE '^< (#include <string\.h>|struct ex_[A-Za-z0-9_]+ \{.*\};)$$' | head -4; \
	        fail=1; continue; \
	      fi; \
	      if [ `grep -cE 'strlen|memset|memcpy' $(C_OUT)/re/o.c` -ne 0 ]; then \
	        echo "selfhost-refemit: $$b - the reference's own C now USES a string function, so the include it emits is needed after all"; \
	        fail=1; continue; \
	      fi; \
	      for sname in `grep '^<' $(C_OUT)/re/d.txt | sed -nE 's/^< struct (ex_[A-Za-z0-9_]+) \{.*/\1/p'`; do \
	        uses=`grep -c "$$sname" $(C_OUT)/re/o.c`; \
	        if [ "$$uses" -ne 1 ]; then \
	          echo "selfhost-refemit: $$b - the reference REFERENCES $$sname ($$uses mentions), so declaring it is not dead weight"; \
	          fail=1; \
	        fi; \
	      done; \
	      ;; \
	    dropped_*) \
	      nb=`expr $$nb + 1`; \
	      if grep -qx 'host builds' $$cap; then \
	        echo "selfhost-refemit: $$b - the reference now BUILDS its own output, so retire its register entry"; \
	        fail=1; continue; \
	      fi; \
	      grep -q '^host-c [0-9a-f]' $$cap || { echo "selfhost-refemit: EMPTY reference host C for $$b - no callee can be shown undefined in nothing"; fail=1; continue; }; \
	      dropped=`sed -n 's/^dropped //p' $$cap`; defined=`sed -n 's/^defined//p' $$cap`; \
	      if [ -z "$$dropped" ]; then \
	        echo "selfhost-refemit: $$b - the reference's build fails for some OTHER reason than a dropped callee"; \
	        sed -n 's/^says //p' $$cap; fail=1; continue; \
	      fi; \
	      if [ -n "$$defined" ]; then \
	        echo "selfhost-refemit: $$b - the reference DEFINES$$defined, so its implicit declaration is not a dropped callee"; \
	        fail=1; \
	      fi; \
	      ;; \
	    *) echo "selfhost-refemit: $$b has no class prefix (named_, released_ or dropped_) - nothing would walk it"; fail=1; continue;; \
	  esac; \
	  $(EXILC_BIN) --target host --c-out $(C_OUT)/re/p_host.c --link $(SYS_HOST) -o $(HOST_OUT)/re_p $$f >/dev/null 2>&1; \
	  if [ ! -x $(HOST_OUT)/re_p ]; then \
	    echo "selfhost-refemit: the PORT did not build $$b - the divergence is only defensible while the port's output works"; \
	    fail=1; continue; \
	  fi; \
	  $(HOST_OUT)/re_p > $(C_OUT)/re/run.txt 2>&1; \
	  if ! cmp -s $(C_OUT)/re/run.txt $$exp; then \
	    echo "selfhost-refemit: OUTPUT $$b"; diff $$exp $(C_OUT)/re/run.txt | head -6; fail=1; \
	  fi; \
	done; \
	rm -rf $(C_OUT)/re; rm -f $(HOST_OUT)/re_p; \
	if [ $$na -lt 2 ]; then echo "selfhost-refemit: only $$na class-A fixture(s) - one shape is a lower bound, the trigger is a SET"; exit 1; fi; \
	if [ $$nb -lt 1 ]; then echo "selfhost-refemit: no class-B fixture - the dropped-callee failure would go unwatched"; exit 1; fi; \
	if [ $$nr -lt 2 ]; then echo "selfhost-refemit: only $$nr released_ fixture(s) - an enum's release reaches the C through a binding and through a nested payload, one each at least"; exit 1; fi; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-refemit: clean ($$na named + $$nr released + $$nb dropped; the reference's extra lines are declarations only, the port's only its enum-release glue where the reference leaks the enum, each mentioned once and none of its string functions used; its dropped-callee build still fails, each time on a callee it calls and never defines; the port builds, runs and prints its expected output for every one)"; \
	else exit 1; fi

selfhost-refdefect: $(EXILC_BIN)
	@$(CAPTURE) check refdefect || exit 1; \
	fail=0; n=0; nr=0; nx=0; nc=0; \
	for f in tests/refdefect/*.exl; do \
	  n=$$((n+1)); b=`basename $$f .exl`; exp=tests/refdefect/$$b.expected; \
	  if [ ! -f $$exp ]; then echo "selfhost-refdefect: MISSING $$exp"; fail=1; continue; fi; \
	  if [ ! -s $$exp ]; then echo "selfhost-refdefect: $$exp is empty - a gate comparing against nothing reads as clean"; fail=1; continue; fi; \
	  rm -f $(C_OUT)/rd.c $(HOST_OUT)/rd $(C_OUT)/rd.run; \
	  rm -f $(C_OUT)/rd.err $(C_OUT)/rd.perr; \
	  $(call captured_run,$${f%.exl}.reference,$(C_OUT)/rd.err); oe=$$?; \
	  case "$$b" in \
	    refuse_compiled_*) \
	      nc=$$((nc+1)); \
	      if [ $$oe -ne 0 ]; then \
	        echo "selfhost-refdefect: the reference no longer compiles $$b"; \
	        echo "  its first line: `cat $(C_OUT)/rd.err`"; \
	        echo "  a refuse_compiled_ fixture is one the reference COMPILES and the port refuses - re-measure its decision"; \
	        fail=1; continue; \
	      fi; \
	      if ! grep -qE '^c [0-9a-f]{32}$$' $(C_OUT)/rd.err; then echo "selfhost-refdefect: $$b - the reference's capture names no C"; fail=1; continue; fi; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/rd.c $$f >/dev/null 2>$(C_OUT)/rd.perr; \
	      test ! -f $(C_OUT)/rd.c || { echo "selfhost-refdefect: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/rd.perr`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-refdefect: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      continue;; \
	  esac; \
	  if [ $$oe -eq 0 ]; then \
	    echo "selfhost-refdefect: the REFERENCE now compiles $$b"; \
	    echo "  this directory is only for defects the reference HAS - re-measure its register entry"; \
	    fail=1; continue; \
	  fi; \
	  if ! grep -q 'internal compiler error' $(C_OUT)/rd.err; then \
	    echo "selfhost-refdefect: the reference REFUSES $$b rather than aborting on it"; \
	    echo "  its first line: `head -1 $(C_OUT)/rd.err`"; \
	    echo "  a non-zero status is not the assertion this gate makes - an ordinary refusal"; \
	    echo "  exits 1 too, so re-measure the register entry instead of reading green"; \
	    fail=1; continue; \
	  fi; \
	  case "$$b" in \
	    refuse_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/rd.c $$f >/dev/null 2>$(C_OUT)/rd.perr; \
	      test ! -f $(C_OUT)/rd.c || { echo "selfhost-refdefect: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/rd.perr`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-refdefect: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      continue;; \
	  esac; \
	  nx=$$((nx+1)); \
	  rm -f $(C_OUT)/rd.c; \
	  $(EXILC_BIN) --target host --link $(SYS_HOST) -o $(HOST_OUT)/rd $$f >/dev/null 2>&1; \
	  if [ ! -x $(HOST_OUT)/rd ]; then echo "selfhost-refdefect: the port did not BUILD $$b"; fail=1; continue; fi; \
	  $(HOST_OUT)/rd > $(C_OUT)/rd.run 2>&1; \
	  if [ ! -s $(C_OUT)/rd.run ]; then echo "selfhost-refdefect: $$b ran and printed nothing"; fail=1; continue; fi; \
	  sed -E 's/0x[0-9a-fA-F]+/0xADDR/g' $(C_OUT)/rd.run > $(C_OUT)/rd.norm; \
	  if ! cmp -s $(C_OUT)/rd.norm $$exp; then \
	    echo "selfhost-refdefect: OUTPUT $$b"; diff $$exp $(C_OUT)/rd.norm | head -6; fail=1; \
	  fi; \
	done; \
	rm -f $(C_OUT)/rd.c $(C_OUT)/rd.err $(C_OUT)/rd.perr $(HOST_OUT)/rd $(C_OUT)/rd.run $(C_OUT)/rd.norm; \
	want=$(call tracked_present,tests/refdefect/*.exl); if [ $$n -lt $$want ]; then echo "selfhost-refdefect: walked $$n fixtures, $$want are tracked"; exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-refdefect: no fixtures - the gate checks nothing"; exit 1; fi; \
	if [ $$nx -lt 1 ]; then echo "selfhost-refdefect: no fixture the port runs - the class would go unwatched"; exit 1; fi; \
	if [ $$nr -lt 1 ]; then echo "selfhost-refdefect: no refuse_ fixture - the port's refusal where the reference aborts would go unwatched"; exit 1; fi; \
	if [ $$nc -lt 1 ]; then echo "selfhost-refdefect: no refuse_compiled_ fixture - the port's refusal where the reference compiles would go unwatched"; exit 1; fi; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-refdefect: clean ($$n fixture(s): the reference still ABORTS on $$((n-nc)) - marker checked, not status - and COMPILES $$nc refuse_compiled_ ones, its C named; the port builds, runs and prints its expected output for $$nx, and refuses $$nr refuse_ and $$nc refuse_compiled_ fixtures in its pinned line writing no C)"; \
	else exit 1; fi

# ===== Output directories: a write that fails is not a write =====
#
# The reference creates a missing output directory before writing, so every
# `--c-out` / `-o` into a path whose directory does not exist yet SUCCEEDS and
# leaves a file.  The port used to print `wrote <path>` and exit 0 having
# written nothing: its writer returned a result its callers dropped.
#
# Driver zone, so this is a BEHAVIOURAL gate: same result, same file on disk,
# not a byte comparison of two command strings.  All three write paths are
# walked, because they reach the writer from different callers and only one of
# them was loud when it failed.
.PHONY: selfhost-outdir

selfhost-outdir: $(EXILC_BIN)
	@$(CAPTURE) check outdir || exit 1; \
	fail=0; n=0; d=$(C_OUT)/outdir; cap=tests/outdir/write_paths.reference; \
	test -s tests/outdir/write_paths.txt || { echo "selfhost-outdir: MISSING/EMPTY tests/outdir/write_paths.txt"; exit 1; }; \
	rm -rf $$d; mkdir -p $$d; \
	printf 'fn main() { println(1); }\n' > $$d/tiny.exl; \
	if [ ! -s $$d/tiny.exl ]; then echo "selfhost-outdir: the fixture is empty"; exit 1; fi; \
	if [ "program `md5sum < $$d/tiny.exl | cut -c1-32`" != "`sed -n 1p $$cap`" ]; then \
	  echo "selfhost-outdir: the program is not the one the capture asked the reference about"; exit 1; fi; \
	while IFS= read -r spec; do \
	  n=$$((n+1)); \
	  flags=$${spec%%:*}; want=$${spec##*:}; \
	  oe=`grep -F -e "$$spec|exit " $$cap | sed 's/.*|exit //'`; ow=`grep -F -e "$$spec|wrote " $$cap | sed 's/.*|wrote //'`; \
	  if [ -z "$$oe" ] || [ -z "$$ow" ]; then echo "selfhost-outdir: $$cap has no answer for $$spec"; fail=1; continue; fi; \
	  if [ $$oe -ne 0 ] || [ "$$ow" != 1 ]; then \
	    echo "selfhost-outdir: the REFERENCE did not write $$want (rc=$$oe) - the gate is asserting the wrong thing"; \
	    fail=1; continue; \
	  fi; \
	  rm -rf $$d/missing; \
	  $(EXILC_BIN) $$flags $$d/missing/$$want $$d/tiny.exl >/dev/null 2>&1; pe=$$?; \
	  if [ $$pe -ne $$oe ]; then \
	    echo "selfhost-outdir: STATUS $$flags oracle=$$oe port=$$pe"; fail=1; continue; \
	  fi; \
	  if [ ! -f $$d/missing/$$want ]; then \
	    echo "selfhost-outdir: the port reported success and wrote no $$want"; \
	    echo "  a compiler that says it wrote a file the reader cannot find is worse than one that refuses"; \
	    fail=1; \
	  fi; \
	done < tests/outdir/write_paths.txt; \
	rm -rf $$d; \
	if [ $$n -lt 3 ]; then echo "selfhost-outdir: only $$n path(s) walked - the writer has three callers"; exit 1; fi; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-outdir: clean ($$n write paths create a missing directory and leave the file, like the reference)"; \
	else exit 1; fi

# ===== The bootstrap fixpoint — the self-host proof, as a gate =====
#
# The port compiles the port, and the compiler THAT produces emits byte-identical
# C for the same source.  That is what "self-hosted" means here, and until now it
# was reproduced by hand in sessions — so the first regression would have gone
# unnoticed.  Chain:
#
#   gen-1 = the seed ladder's port built as the corpus driver (src/codegen_corpus.exl)
#   C1    = gen-1 emits C for src/codegen_corpus.exl          (port -> its own source)
#   gen-2 = cc C1 + runtime/sys_host.c                        (that C, built)
#   C2    = gen-2 emits C for src/codegen_corpus.exl          (the port built BY the port)
#   diff C1 C2 must be EMPTY.
#
# A non-empty diff means the port's output depends on which compiler built it —
# i.e. the port is not a fixpoint of itself.  Hard failure.
.PHONY: bootstrap-fixpoint selfhost-refemit selfhost-loopdrop selfhost-verify selfhost-seed-gates selfhost-rune selfhost-ward selfhost-sigil selfhost-defer selfhost-seal selfhost-atomic selfhost-warning-free selfhost-freestanding selfhost-bare selfhost-ndk selfhost-addr selfhost-chip selfhost-chipptr selfhost-enuminst selfhost-perf-capture selfhost-annotate-capture selfhost-annotate selfhost-annotate-self selfhost-cli selfhost-libroot selfhost-std selfhost-suite selfhost-tier selfhost-isr selfhost-copper selfhost-parens selfhost-fnptr-tags selfhost-armreturn selfhost-blockdefer selfhost-armexit selfhost-prelude-boundary

bootstrap-fixpoint: $(SEEDC_CG)
	@mkdir -p $(C_OUT)/fixpoint
	@echo src/codegen_corpus.exl | $(SEEDC_CG) > $(C_OUT)/fixpoint/C1.c
	@if [ ! -s $(C_OUT)/fixpoint/C1.c ]; then \
	  echo "bootstrap-fixpoint: FAIL — gen-1 emitted nothing (crash?)"; exit 1; \
	fi
	@cc -ansi -pedantic -w -I src -o $(C_OUT)/fixpoint/gen2 \
	   $(C_OUT)/fixpoint/C1.c $(SYS_HOST)
	@echo src/codegen_corpus.exl | $(C_OUT)/fixpoint/gen2 > $(C_OUT)/fixpoint/C2.c
	@if cmp -s $(C_OUT)/fixpoint/C1.c $(C_OUT)/fixpoint/C2.c; then \
	  echo "bootstrap-fixpoint: ok — gen-2 reproduces gen-1's C byte for byte ($$(wc -l < $(C_OUT)/fixpoint/C1.c) lines)"; \
	else \
	  echo "bootstrap-fixpoint: FAIL — the port is not a fixpoint of itself"; \
	  diff $(C_OUT)/fixpoint/C1.c $(C_OUT)/fixpoint/C2.c | head -40; \
	  exit 1; \
	fi

# Everything that guards the self-host proof, in one target.
# ===== exilc driver — the unified CLI vs the oracle =====
#
# The driver stitches the six corpus drivers into one argv-driven `exilc`.  Its
# emit modes are the differential-gate contract, so it must reproduce the
# reference byte-for-byte on every mode.  This gate holds exilc's output to the
# reference's, captured, over a representative slice of the corpus.  Byte-drift
# is a driver bug.
# The samples, one path a line: twelve of the catalogue and two outside it,
# integer literals wider than ten digits, which every dump and the C must carry
# whole (register #141).
EXILC_SAMPLE := tests/driver/sample.txt
# Every port module, not just the driver's own file: `src/exilc.exl` merely
# `use`s the rest, so a change to codegen / typecheck / drop left this binary
# stale. That made the plant in `fuzz-witness` land in the source and never reach
# the artifact under test - the witness was passing on a compiler built before
# the defect it was meant to rediscover.
#
# The port is built by the port (K3, the user's decision of 2026-10-22): stage B
# of the seed ladder compiles the current source with `--target host` in the
# reference's own form, so this is the binary the reference would build from the
# same C - stage C, the fixpoint's, however far the seed lags. It is the one
# road: the reference left the tree after the commit tools/capture/AFTER-TAG names.
$(EXILC_BIN): src/exilc.exl $(SEEDC_SRCS) $(SEEDC_EXILC)
	@$(call seedc_build,$(EXILC_BIN),src/exilc.exl)

selfhost-exilc-driver: $(EXILC_BIN)
	@$(CAPTURE) check exilc-driver exilc-driver-missing || exit 1; \
	fail=0; \
	test -s $(EXILC_SAMPLE) || { echo "selfhost-exilc-driver: MISSING/EMPTY $(EXILC_SAMPLE)"; exit 1; }; \
	for f in `cat $(EXILC_SAMPLE)`; do \
	  name=`basename $$f .exl`; \
	  if [ ! -f $$f ]; then echo "selfhost-exilc-driver: MISSING sample $$f"; fail=1; continue; fi; \
	  if $(call capture_dropped,tests/driver/capture.keys,$$name); then continue; fi; \
	  sed '/^runs$$/,$$d' tests/driver/$$name.reference > $(C_OUT)/exilc_o.head; \
	  for mode in "--emit-tokens" "--emit-ast" "--emit-typed-ir --user-only" "--emit-typed-ir --user-only --after-drop"; do \
	    $(EXILC_BIN) $$mode $$f > $(C_OUT)/exilc_e.out 2>/dev/null; \
	    od=`grep -F -e "dump $$mode|" $(C_OUT)/exilc_o.head | sed 's/.*|//'`; \
	    if [ -z "$$od" ]; then \
	      echo "selfhost-exilc-driver: the capture of $$name has no [$$mode]"; fail=1; \
	    elif [ "$$od" = none ]; then \
	      echo "selfhost-exilc-driver: EMPTY reference $$name [$$mode] (mutual-failure floor)"; fail=1; \
	    elif [ "$$od" != "`md5sum < $(C_OUT)/exilc_e.out | cut -c1-32`" ]; then \
	      echo "selfhost-exilc-driver: DRIFT $$name [$$mode]"; fail=1; \
	    fi; \
	  done; \
	  rm -f $(C_OUT)/exilc_e.c; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/exilc_e.c $$f 2>/dev/null; \
	  oc=`sed -n 's/^c //p' $(C_OUT)/exilc_o.head`; \
	  if [ -z "$$oc" ] || [ "$$oc" = none ]; then \
	    echo "selfhost-exilc-driver: EMPTY reference $$name [--target c] (mutual-failure floor)"; fail=1; \
	  elif [ ! -f $(C_OUT)/exilc_e.c ] || [ "$$oc" != "`md5sum < $(C_OUT)/exilc_e.c | cut -c1-32`" ]; then \
	    echo "selfhost-exilc-driver: DRIFT $$name [--target c]"; fail=1; \
	  fi; \
	  $(EXILC_BIN) --target host --c-out $(C_OUT)/exilc_he.c -o $(HOST_OUT)/exilc_he --link $(SYS_HOST) $$f > $(C_OUT)/exilc_he.line 2>/dev/null; rce=$$?; \
	  rco=`sed -n 's/^host-exit //p' $(C_OUT)/exilc_o.head`; \
	  sed -n 's/^host-line //p' $(C_OUT)/exilc_o.head > $(C_OUT)/exilc_ho.norm; \
	  sed 's#$(HOST_OUT)/#<out>/#g; s#$(C_OUT)/#<out>/#g; s#exilc_h[eo]#exilc_hX#g' $(C_OUT)/exilc_he.line > $(C_OUT)/exilc_he.norm; \
	  if [ "$$rco" != 0 ]; then \
	    echo "selfhost-exilc-driver: reference build failed $$name [--target host] (mutual-failure floor)"; fail=1; \
	  elif [ $$rce -ne $$rco ]; then \
	    echo "selfhost-exilc-driver: DRIFT $$name [--target host: build-result exilc=$$rce oracle=$$rco]"; fail=1; \
	  elif ! diff -q $(C_OUT)/exilc_ho.norm $(C_OUT)/exilc_he.norm >/dev/null; then \
	    echo "selfhost-exilc-driver: DRIFT $$name [--target host: success line]"; fail=1; \
	  else \
	    sed '1,/^runs$$/d' tests/driver/$$name.reference > $(C_OUT)/exilc_ho.run; \
	    $(HOST_OUT)/exilc_he > $(C_OUT)/exilc_he.run 2>&1; \
	    if ! diff -q $(C_OUT)/exilc_ho.run $(C_OUT)/exilc_he.run >/dev/null; then \
	      echo "selfhost-exilc-driver: DRIFT $$name [--target host: run output]"; fail=1; \
	    fi; \
	  fi; \
	done; \
	cap=tests/driver/missing_input.reference; \
	while IFS= read -r m; do \
	  probe=`echo "$$m" | sed 's#OUT#$(C_OUT)#'`; \
	  rm -f $(C_OUT)/mi_p.err $(C_OUT)/mi.c; \
	  mo=`grep -F -e "$$m|exit " $$cap | sed 's/.*|exit //'`; \
	  ne=`grep -F -e "$$m|stderr " $$cap | sed 's/.*|stderr //'`; \
	  ice=`grep -F -e "$$m|ice " $$cap | sed 's/.*|ice //'`; \
	  first=`grep -F -e "$$m|first " $$cap | sed 's/^[^|]*|first //'`; \
	  $(EXILC_BIN) $$probe $(C_OUT)/no_such_input.exl >/dev/null 2>$(C_OUT)/mi_p.err; mp=$$?; \
	  if [ -z "$$mo" ] || [ -z "$$ne" ] || [ -z "$$ice" ]; then \
	    echo "selfhost-exilc-driver: $$cap has no answer for [$$probe]"; fail=1; \
	  elif [ $$mo -eq 0 ]; then \
	    echo "selfhost-exilc-driver: reference ACCEPTED a missing input [$$probe] (floor)"; fail=1; \
	  elif [ "$$ne" = 0 ]; then \
	    echo "selfhost-exilc-driver: EMPTY reference diagnostic for a missing input [$$probe] (floor)"; fail=1; \
	  elif [ $$mo -ne $$mp ]; then \
	    echo "selfhost-exilc-driver: MISSING-INPUT STATUS [$$probe] (oracle=$$mo exilc=$$mp)"; fail=1; \
	  elif [ "$$ice" != 0 ]; then \
	    grep -q "cannot read file" $(C_OUT)/mi_p.err \
	      || { echo "selfhost-exilc-driver: MISSING-INPUT [$$probe] — reference ICEs here (register #2); the port must still give a clean diagnostic"; fail=1; }; \
	  elif [ "$$first" != "`head -1 $(C_OUT)/mi_p.err | sed 's#$(C_OUT)/no_such_input.exl#<input>#g'`" ]; then \
	    echo "selfhost-exilc-driver: MISSING-INPUT TEXT [$$probe]"; \
	    echo "  oracle: $$first"; \
	    echo "  port:   `head -1 $(C_OUT)/mi_p.err`"; fail=1; \
	  fi; \
	done < tests/driver/missing_input.txt; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-exilc-driver: clean (exilc == oracle on tokens/ast/typed-ir/after-drop/c; host build+run parity; missing-input text+status)"; \
	else exit 1; fi

# ===== Move pass — text AND exit status =====
#
# The move contract is nine diagnostics that must match the reference byte for
# byte, and a rejected program must also EXIT non-zero: tc-errors compares only
# the message, which is how a compiler that printed an error and exited 0 stayed
# green for months.  This gate compares both from birth.
#
# tests/move/ pins one fixture per diagnostic plus the precedence shapes that
# fixtures written one-defect-at-a-time cannot reach (text + status).  examples/ is the
# FOREIGN set — the pass was derived from tests/move, so a false positive shows
# up there; those are compared on STATUS only, because the reference also emits
# Lint warnings the port does not have yet (Lint is the last unported pass), so
# its first stderr line is not always the error.
selfhost-port-move: $(EXILC_BIN)
	@$(CAPTURE) check port-move || exit 1; fail=0; n=0; 	rm -f $(C_OUT)/mv_p.c $(C_OUT)/mv_o.err $(C_OUT)/mv_p.err; 	ls tests/move/*.exl >/dev/null 2>&1 || { echo "selfhost-port-move: MISSING tests/move fixtures"; exit 1; }; 	for f in tests/move/*.exl; do 	  n=$$((n+1)); 	  rm -f $(C_OUT)/mv_p.c $(C_OUT)/mv_o.err $(C_OUT)/mv_p.err; 	  $(call captured_run,$${f%.exl}.reference,$(C_OUT)/mv_o.err); ro=$$?; 	  $(EXILC_BIN) --target c --c-out $(C_OUT)/mv_p.c $$f >/dev/null 2>$(C_OUT)/mv_p.err; rp=$$?; 	  if [ $$ro -eq 0 ]; then 	    echo "selfhost-port-move: reference ACCEPTED $$f — a move fixture must be rejected"; fail=1; 	  elif [ ! -s $(C_OUT)/mv_o.err ]; then 	    echo "selfhost-port-move: EMPTY reference diagnostic for $$f (mutual-failure floor)"; fail=1; 	  elif [ $$ro -ne $$rp ]; then 	    echo "selfhost-port-move: STATUS $$f (oracle=$$ro exilc=$$rp)"; fail=1; 	  elif ! diff -q <(head -1 $(C_OUT)/mv_o.err) <(head -1 $(C_OUT)/mv_p.err) >/dev/null; then 	    echo "selfhost-port-move: TEXT $$f"; 	    echo "  oracle: `head -1 $(C_OUT)/mv_o.err`"; 	    echo "  port:   `head -1 $(C_OUT)/mv_p.err`"; fail=1; 	  fi; 	done; 	for f in $(patsubst %,examples/%.exl,$(EXAMPLE_NAMES)); do 	  [ -f $$f ] || { echo "selfhost-port-move: MISSING sample $$f"; fail=1; continue; }; 	  n=$$((n+1)); 	  $(EXILC_BIN) --target c --c-out $(C_OUT)/mv_p.c $$f >/dev/null 2>&1 	    || { echo "selfhost-port-move: FALSE POSITIVE — exilc rejects valid $$f"; fail=1; }; 	done; 	if [ $$fail -eq 0 ]; then echo "selfhost-port-move: clean ($$n checked; move fixtures text+status, examples status-only)"; 	else exit 1; fi

# ===== Standalone module roots =====
#
# The CLI makes ANY file a compilation root.  Prelude/instance registration used
# to be lazy (populated at first method-use), so a module file compiled alone
# could drain a prelude body before its tables existed — four documented
# manifestations, all invisible to the corpus gates because those only exercise
# corpus roots.  Every library module must typecheck as its own root.
# Every library module: each tracked `src/*.exl` another file `use`s.
selfhost-port-module-roots: $(SEEDC_TC)
	@fail=0; n=0; \
	mods=`git ls-files 'src/*.exl' | grep -v '/.*/' | while read f; do b=$$(basename $$f .exl); grep -qE "^use $$b(::|;| )" src/*.exl && echo $$f; done`; \
	for f in $$mods; do \
	  n=$$((n+1)); \
	  out=$$(echo $$f | $(SEEDC_TC) 2>&1 >/dev/null | head -1); \
	  if [ -n "$$out" ]; then \
	    echo "selfhost-port-module-roots: FAIL $$f: $$out"; fail=1; \
	  fi; \
	done; \
	if [ $$n -lt 1 ]; then echo "selfhost-port-module-roots: no module found"; exit 1; fi; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-port-module-roots: clean ($$n module files typecheck as standalone roots)"; \
	else exit 1; fi

selfhost-verify: bootstrap-fixpoint capture-selftest selfhost-port-tokens selfhost-port-errors selfhost-port-lex-divergence \
	selfhost-port-module-roots selfhost-exilc-driver \
                 selfhost-port-ast selfhost-port-parse-errors selfhost-port-ir \
                 selfhost-port-drop-ir selfhost-port-drop-errors selfhost-port-escape selfhost-escape-divergence selfhost-owner-divergence selfhost-port-golden-ir selfhost-port-host-run selfhost-borrow-list-ice selfhost-port-move selfhost-port-tc-errors \
                 selfhost-outdir \
                 selfhost-refdefect selfhost-refemit selfhost-loopdrop \
                 selfhost-port-lint selfhost-mono-modules selfhost-xprod \
                 selfhost-no-fabrication selfhost-rune selfhost-ward selfhost-sigil selfhost-defer \
                 selfhost-seal selfhost-atomic selfhost-warning-free selfhost-compile-budget selfhost-freestanding selfhost-bare selfhost-ndk selfhost-addr selfhost-chip selfhost-chipptr selfhost-enuminst selfhost-perf-capture selfhost-annotate-capture selfhost-annotate selfhost-annotate-self selfhost-cli selfhost-libroot selfhost-std selfhost-suite selfhost-tier selfhost-isr selfhost-copper selfhost-parens selfhost-fnptr-tags selfhost-armreturn selfhost-blockdefer selfhost-armexit selfhost-prelude-boundary selfhost-armtail selfhost-viewscope selfhost-declaredtype selfhost-typename selfhost-ckeyword selfhost-reserved selfhost-armbind selfhost-letelse selfhost-letview selfhost-capscope selfhost-mainmethod selfhost-runename selfhost-runeelem selfhost-runeinfer selfhost-runepub selfhost-valuecycle selfhost-polyrec selfhost-monolimit selfhost-pathwalk selfhost-shortcircuit selfhost-grouping selfhost-lastturn selfhost-emptystruct selfhost-nearest selfhost-shown selfhost-floatlit selfhost-compoundassign selfhost-assignover selfhost-tailif selfhost-letwild selfhost-leaving selfhost-moditem selfhost-blockscope selfhost-borrowend selfhost-builder selfhost-arrayrepeat selfhost-viewmatrix selfhost-boundassoc selfhost-assigntarget selfhost-firstfield selfhost-lambdascope selfhost-onederef selfhost-voidvalue selfhost-consteval selfhost-runtime selfhost-constsite selfhost-declscope selfhost-fieldwrite selfhost-heldinst selfhost-derefdot selfhost-loopfresh selfhost-derive-generic selfhost-armsplit selfhost-loopexit selfhost-noentry-externs docs-selfsufficient docs-capability-golden docs-tutorial docs-tutorial-control selfhost-own-tree selfhost-prelude-struct-lists \
                 probe-control sweep-control
	@echo "selfhost-verify: all port gates green"

# ===== a floor binary, named by the commit it was built from =====
#
# A floor is proven red on a compiler from BEFORE the change. A binary kept from
# a working tree cannot be rebuilt, or even named. This builds `exilc` from a
# committed ref in a clean export - never from the working tree, and in its own
# directory, so it shares no build lock with this one - and files it under the
# ref's short hash:  make floor-binary REF=v1.4.1
# The override's own control: every gate that claims to compare the port reads
# `EXILC_BIN`, so a floor passed through it measures the floor and not the tree.
# A mute compiler - prints nothing, exits 0 - must turn each of them red; a gate
# that stays green under it compares something other than the binary it names.
# It costs one pass of each gate, so it runs on its own, not in selfhost-verify.
.PHONY: selfhost-exilc-bin-control
EXILC_BIN_GATES := selfhost-port-errors selfhost-port-parse-errors selfhost-port-tc-errors \
  selfhost-port-lex-divergence selfhost-port-ir selfhost-port-drop-errors selfhost-port-drop-ir selfhost-port-escape \
  selfhost-port-lint selfhost-port-move selfhost-xprod selfhost-owner-divergence \
  selfhost-escape-divergence selfhost-port-golden-ir selfhost-port-host-run selfhost-letview selfhost-capscope probe-control \
  selfhost-suite selfhost-shortcircuit selfhost-grouping selfhost-lastturn selfhost-emptystruct selfhost-nearest selfhost-shown selfhost-floatlit selfhost-compoundassign selfhost-assignover selfhost-tailif selfhost-letwild selfhost-leaving selfhost-moditem selfhost-blockscope selfhost-borrowend selfhost-builder selfhost-arrayrepeat selfhost-viewmatrix docs-tutorial
selfhost-exilc-bin-control:
	@stub=$(HOST_OUT)/exilc_mute; mkdir -p $(HOST_OUT) $(C_OUT); \
	printf '#!/bin/sh\nexit 0\n' > $$stub; chmod +x $$stub; \
	n=0; red=""; \
	for g in $(EXILC_BIN_GATES); do \
	  n=$$((n+1)); rm -f $(C_OUT)/ebc.log; \
	  $(MAKE) --no-print-directory -o $$stub EXILC_BIN=$$stub $$g > $(C_OUT)/ebc.log 2>&1; rc=$$?; \
	  if grep -q 'No rule to make target' $(C_OUT)/ebc.log; then echo "selfhost-exilc-bin-control: $$g is not a target"; exit 1; fi; \
	  if [ $$rc -eq 0 ]; then \
	    echo "selfhost-exilc-bin-control: $$g stays green under a mute EXILC_BIN - it does not compare the binary it names"; \
	    tail -2 $(C_OUT)/ebc.log; exit 1; fi; \
	  red="$$red $$g"; \
	done; \
	rm -f $$stub $(C_OUT)/ebc.log; \
	echo "selfhost-exilc-bin-control: clean ($$n gates, each red under a mute EXILC_BIN:$$red)"

.PHONY: floor-binary probe-control
FLOOR_DIR := _build/floor
# The floor at REF, built as the port builds itself (K3): in a clean export of
# REF, by that commit's OWN seed ladder - the seed's compiler builds stage B,
# stage B builds the source with `--target host` in the reference's form - each
# step under the ladder's cap from tests/budget/selfcompile.budget. A commit whose
# seed is too old for its source (every commit before the seed's refresh of
# 5f538a98) grows past the cap and is refused in a line of its own: its floor
# needed the reference, which left the tree after the commit
# tools/capture/AFTER-TAG names.
floor-binary:
	@test -n "$(REF)" || { echo "floor-binary: REF=<tag-or-commit> is required"; exit 1; }; \
	sha=`git rev-parse --verify -q --short "$(REF)^{commit}"` || { echo "floor-binary: '$(REF)' is not a commit"; exit 1; }; \
	cap=`sed -n 's/^ladder_vm_kb //p' $(BUDGET) 2>/dev/null`; \
	case "$$cap" in ''|*[!0-9]*) echo "floor-binary: $(BUDGET) holds no whole ladder_vm_kb ('$$cap') - the ladder would run uncapped"; exit 1;; esac; \
	tmp=`mktemp -d "$${TMPDIR:-/tmp}/exile-floor.XXXXXX"`; \
	git archive "$$sha" | tar -x -C "$$tmp" || { rm -rf "$$tmp"; echo "floor-binary: export of $$sha failed"; exit 1; }; \
	mkdir -p $(FLOOR_DIR) "$$tmp/_build/out/c"; rm -f $(FLOOR_DIR)/exilc-$$sha; \
	test -s "$$tmp/$(SEED_C)" || { rm -rf "$$tmp"; echo "floor-binary: $$sha carries no seed - a commit this old has no floor without the reference: build it in a checkout of last-ocaml or older, with OCaml"; exit 1; }; \
	( cd "$$tmp" && ulimit -v $$cap && cc -ansi -pedantic -Wall $(CC_QUIET) -o seed_a $(SEED_C) $(SYS_HOST) ) > $(FLOOR_DIR)/exilc-$$sha.log 2>&1 \
	  || { rm -rf "$$tmp"; echo "floor-binary: cc could not build the seed of $$sha within the ladder's cap of $$cap kB virtual (ulimit -v)"; exit 1; }; \
	( cd "$$tmp" && ulimit -v $$cap && ./seed_a --target host --c-out _build/out/c/seed_b.c --link $(SYS_HOST) -o seed_b src/exilc.exl ) >> $(FLOOR_DIR)/exilc-$$sha.log 2>&1 \
	  || { rm -rf "$$tmp"; echo "floor-binary: the seed of $$sha cannot build its source within the ladder's cap of $$cap kB virtual (ulimit -v) - a commit this old has no floor without the reference: build it in a checkout of last-ocaml or older, with OCaml"; exit 1; }; \
	( cd "$$tmp" && ulimit -v $$cap && ./seed_b --target host --c-out _build/out/c/exilc.c --link $(SYS_HOST) -o exilc src/exilc.exl ) >> $(FLOOR_DIR)/exilc-$$sha.log 2>&1 \
	  || { rm -rf "$$tmp"; echo "floor-binary: stage B of $$sha cannot build its source within the ladder's cap of $$cap kB virtual (ulimit -v)"; exit 1; }; \
	cp "$$tmp/exilc" $(FLOOR_DIR)/exilc-$$sha; rm -rf "$$tmp"; \
	test -x $(FLOOR_DIR)/exilc-$$sha || { echo "floor-binary: no binary came out of the ladder at $$sha"; exit 1; }; \
	echo "floor-binary: $(FLOOR_DIR)/exilc-$$sha - built from $(REF) ($$sha) by its own seed ladder in a clean export, no OCaml involved"

# ===== corpus sweep =====
#
# What a change did to every tracked `.exl` outside the compiler's own modules:
# the same corpus through a port built from REF and through the current one,
# and the files whose verdict or emitted C moved.  make sweep REF=HEAD
.PHONY: sweep sweep-control
SWEEP_DIR := _build/sweep
sweep: $(EXILC_BIN)
	@test -n "$(REF)" || { echo "sweep: REF=<tag-or-commit> is required"; exit 1; }; \
	sha=`git rev-parse --verify -q --short "$(REF)^{commit}"` || { echo "sweep: '$(REF)' is not a commit"; exit 1; }; \
	test -x $(FLOOR_DIR)/exilc-$$sha || $(MAKE) --no-print-directory floor-binary REF=$$sha || exit 1; \
	mkdir -p $(SWEEP_DIR); rm -f $(SWEEP_DIR)/ref.txt $(SWEEP_DIR)/cur.txt; \
	sh tools/sweep.sh $(FLOOR_DIR)/exilc-$$sha $(SWEEP_DIR)/ref.txt || exit 1; \
	sh tools/sweep.sh $(EXILC_BIN) $(SWEEP_DIR)/cur.txt || exit 1; \
	sh tools/sweep.sh --diff $(SWEEP_DIR)/ref.txt $(SWEEP_DIR)/cur.txt; rc=$$?; \
	[ $$rc -le 1 ]

# The instrument's own control: each verdict class on an input that has it, a
# cap no compile fits in read as CRASH rather than as a verdict, a worker that
# leaves no line ending the sweep, and the diff counting one changed line and
# none, and refusing two different corpora.
SWEEP_CONTROL := examples/hello_world.exl:ACCEPT tests/escape/p1.exl:REFUSE
sweep-control: $(EXILC_BIN)
	@test -f tools/sweep.sh || { echo "sweep-control: MISSING tools/sweep.sh"; exit 1; }; \
	mkdir -p $(SWEEP_DIR); \
	rm -f $(SWEEP_DIR)/ctl.lst $(SWEEP_DIR)/ctl.txt $(SWEEP_DIR)/ctl_cap.txt $(SWEEP_DIR)/ctl_lost.txt \
	      $(SWEEP_DIR)/ctl_short.txt $(SWEEP_DIR)/ctl_moved.txt; \
	for row in $(SWEEP_CONTROL); do \
	  f=$${row%%:*}; test -f $$f || { echo "sweep-control: MISSING control input $$f"; exit 1; }; echo $$f; \
	done > $(SWEEP_DIR)/ctl.lst; \
	SWEEP_LIST=$(SWEEP_DIR)/ctl.lst sh tools/sweep.sh $(EXILC_BIN) $(SWEEP_DIR)/ctl.txt >/dev/null \
	  || { echo "sweep-control: the sweep itself failed"; exit 1; }; \
	seen=""; \
	for row in $(SWEEP_CONTROL); do \
	  f=$${row%%:*}; want=$${row##*:}; \
	  got=`grep "^$$f|" $(SWEEP_DIR)/ctl.txt | cut -d'|' -f2`; \
	  [ "$$got" = "$$want" ] || { echo "sweep-control: $$f classified as '$$got', its class is $$want"; exit 1; }; \
	  seen="$$seen $$want"; \
	done; \
	SWEEP_LIST=$(SWEEP_DIR)/ctl.lst SWEEP_ULIMIT=3000 sh tools/sweep.sh $(EXILC_BIN) $(SWEEP_DIR)/ctl_cap.txt >/dev/null \
	  || { echo "sweep-control: the capped sweep itself failed"; exit 1; }; \
	lost=`SWEEP_LIST=$(SWEEP_DIR)/ctl.lst SWEEP_ONE_FAULT=tests/escape/p1.exl sh tools/sweep.sh $(EXILC_BIN) $(SWEEP_DIR)/ctl_lost.txt 2>&1 >/dev/null`; rc=$$?; \
	[ $$rc -eq 2 ] && [ "$$lost" = "sweep: 1 lines for 2 files - a compile left no line" ] \
	  || { echo "sweep-control: a worker that left no line ended the sweep with exit $$rc and '$$lost'"; exit 1; }; \
	ncap=`grep -c '|CRASH|' $(SWEEP_DIR)/ctl_cap.txt`; \
	[ "$$ncap" -eq 2 ] || { echo "sweep-control: under a cap no compile fits in, $$ncap of 2 inputs read CRASH - the rest were taken for verdicts"; exit 1; }; \
	sh tools/sweep.sh --diff $(SWEEP_DIR)/ctl.txt $(SWEEP_DIR)/ctl.txt >/dev/null \
	  || { echo "sweep-control: a sweep compared with itself reads as changed"; exit 1; }; \
	head -1 $(SWEEP_DIR)/ctl.txt > $(SWEEP_DIR)/ctl_short.txt; \
	sh tools/sweep.sh --diff $(SWEEP_DIR)/ctl.txt $(SWEEP_DIR)/ctl_short.txt >/dev/null 2>&1; rc=$$?; \
	[ $$rc -eq 2 ] || { echo "sweep-control: two sweeps over different corpora compared with exit $$rc, not refused"; exit 1; }; \
	sed '1s/|ACCEPT|/|REFUSE|/' $(SWEEP_DIR)/ctl.txt > $(SWEEP_DIR)/ctl_moved.txt; \
	moved=`sh tools/sweep.sh --diff $(SWEEP_DIR)/ctl.txt $(SWEEP_DIR)/ctl_moved.txt | tail -1`; \
	[ "$$moved" = "sweep: 1 of 2 files changed" ] || { echo "sweep-control: one moved line read as '$$moved'"; exit 1; }; \
	r=$(SWEEP_DIR)/ctl_repo; rm -rf $(SWEEP_DIR)/ctl_repo; mkdir -p $$r/a $$r/src/deep; \
	( cd $$r && git init -q . && echo 'a/ignored.exl' > .gitignore \
	  && for f in a/kept.exl a/gone.exl a/ignored.exl src/root.exl src/deep/mod.exl; do echo 'fn main() { }' > $$f; done \
	  && git add .gitignore a/kept.exl a/gone.exl src/root.exl src/deep/mod.exl && rm a/gone.exl \
	  && echo 'fn main() { }' > a/new.exl ) \
	  || { echo "sweep-control: could not make the control's repository"; exit 1; }; \
	listed=`cd $$r && sh $(CURDIR)/tools/sweep.sh --list | tr '\n' ' '`; \
	rm -rf $(SWEEP_DIR)/ctl_repo; \
	[ "$$listed" = "a/kept.exl a/new.exl src/deep/mod.exl " ] \
	  || { echo "sweep-control: a tree with a tracked, a deleted, a new and an ignored file and a compiler module read as the corpus '$$listed'"; exit 1; }; \
	echo "sweep-control: clean (each class on its own input:$$seen CRASH; a lost line ends the sweep; the diff counts one moved line and none, and refuses two different corpora; the corpus is the tree's - a tracked and a new file, not a deleted or an ignored one or a compiler module)"

# ===== the probe runner's own control =====
#
# `tools/probe.sh` classifies every differential probe the rounds are measured
# with, so a defect in it misreports every result taken through it. This runs it
# on one input per verdict class, against a partner made for it
# (tests/probe/partner.sh): the port's own answer on an example (agreement) and on
# a refusal (both word it alike), and a fixed departure from it on the others - a
# refusal of an input the port accepts, a line added to an emission, an abort -
# plus an input that does not exist. Each class word is checked on its own input, and the exit
# status is checked as what it claims to be: the number of inputs that are not
# agreement. EMPTY (success with no file written) has no stable input and is not
# covered.
PROBE_CONTROL := examples/arithmetic.exl:AGREE \
                 src/tc_errors/value_arm_void_block_let.exl:REJECT-BOTH \
                 tests/armreturn/arm_returns.exl:REJECT-ONE \
                 tests/defer/exits.exl:DIVERGE \
                 tests/refdefect/const_ptr_field_prints_address.exl:CRASH
PROBE_ABSENT  := tests/probe-control-absent.exl
PROBE_PARTNER := tests/probe/partner.sh

probe-control: $(EXILC_BIN)
	@test -f tools/probe.sh || { echo "probe-control: MISSING tools/probe.sh"; exit 1; }; \
	test -x $(PROBE_PARTNER) || { echo "probe-control: MISSING $(PROBE_PARTNER) - the partner that gives each class"; exit 1; }; \
	test ! -e $(PROBE_ABSENT) || { echo "probe-control: $(PROBE_ABSENT) exists - the MISSING row needs an absent path"; exit 1; }; \
	seen=""; files=""; \
	for row in $(PROBE_CONTROL); do \
	  f=$${row%%:*}; want=$${row##*:}; \
	  test -f $$f || { echo "probe-control: MISSING control input $$f"; exit 1; }; \
	  got=`EXILC_BIN=$(EXILC_BIN) PROBE_ORACLE=$(PROBE_PARTNER) sh tools/probe.sh $$f 2>&1 | head -1 | awk '{print $$1}'`; \
	  if [ "$$got" != "$$want" ]; then \
	    echo "probe-control: $$f classified as '$$got', its class is $$want - the instrument or the input moved"; exit 1; fi; \
	  seen="$$seen $$want"; files="$$files $$f"; \
	done; \
	got=`EXILC_BIN=$(EXILC_BIN) PROBE_ORACLE=$(PROBE_PARTNER) sh tools/probe.sh $(PROBE_ABSENT) 2>&1 | head -1 | awk '{print $$1}'`; \
	if [ "$$got" != "MISSING" ]; then echo "probe-control: an absent input classified as '$$got', not MISSING"; exit 1; fi; \
	EXILC_BIN=$(EXILC_BIN) PROBE_ORACLE=$(PROBE_PARTNER) sh tools/probe.sh $$files $(PROBE_ABSENT) >/dev/null 2>&1; rc=$$?; \
	if [ "$$rc" != "4" ]; then \
	  echo "probe-control: exit $$rc for the six inputs together; four are not agreement (REJECT-ONE, DIVERGE, CRASH, MISSING)"; exit 1; fi; \
	echo "probe-control: clean (each class on its own input:$$seen MISSING; exit $$rc = the inputs that are not agreement)"

# The subset a fresh clone can run with nothing but `cc` — no dune, no opam.
# Same five recipes `selfhost-verify` runs; this target only names them as a
# group so the OCaml-free path is one command rather than a claim in a comment.
selfhost-seed-gates: bootstrap-fixpoint selfhost-port-tokens selfhost-port-ast \
                     selfhost-port-module-roots selfhost-no-fabrication
	@echo "selfhost-seed-gates: five gates green, built from the seed — no OCaml on the path"

# ===== Seed bootstrap — the OCaml-free entry =====
#
# `seed/exilc.c` is the compiler's own C, committed so a fresh clone can build
# exilc with nothing but `cc`.  It is a deliberate SNAPSHOT, refreshed when
# `bootstrap-from-seed` says it can no longer build the current source, or that a
# step of its ladder outgrows the cap it holds each step to (`ladder_vm_kb` of
# tests/budget/selfcompile.budget, 4 GiB virtual) - an old seed grows with the
# source it is asked to build (15-19 GB before this refresh), and a ladder a
# 15 GB machine cannot run does not let you in.  NOT on every commit:
# regenerating the seed per source change would drown the history to buy a
# property nobody needs: the seed's job is to let you in without OCaml, not to
# mirror HEAD.  It is generated by the port, so OCaml stays out of the refresh
# loop.  `SEED_C` and `CC_QUIET` are defined near the top of
# this file, where the gates that consume them can see them.

seed: $(EXILC_BIN)
	@$(EXILC_BIN) --target c --c-out $(SEED_C) src/exilc.exl >/dev/null
	@echo "seed: regenerated $(SEED_C) (`wc -l < $(SEED_C)` lines) — commit it deliberately"

# The compiler, for someone who just wants to write exile.  `seed/exilc.c` is
# the self-hosted compiler's own C output, so this needs no OCaml, no opam and
# no dune: cc builds the seed, the seed compiles the current `src/*.exl`, and cc
# builds THAT into `./exilc`.  Two stages, because two is what a user needs —
# the third stage and the byte-equality check are the PROOF, and they live in
# `bootstrap-from-seed`, which is the gate.  This target must therefore never be
# cited as evidence of anything; it only hands you a compiler.
.PHONY: compiler
compiler:
	@if [ ! -s $(SEED_C) ]; then echo "compiler: MISSING or EMPTY $(SEED_C)"; exit 1; fi; \
	mkdir -p $(C_OUT) $(HOST_OUT); \
	rm -f $(C_OUT)/user_a.c $(C_OUT)/user_smoke.c $(HOST_OUT)/exilc_user_a ./exilc; \
	cc -ansi -pedantic -Wall $(CC_QUIET) -o $(HOST_OUT)/exilc_user_a $(SEED_C) $(SYS_HOST) 2>/dev/null \
	  || { echo "compiler: cc could not build the seed"; exit 1; }; \
	$(HOST_OUT)/exilc_user_a --target c --c-out $(C_OUT)/user_a.c src/exilc.exl >/dev/null 2>&1 \
	  || { echo "compiler: the seed cannot build the current source — refresh it (make seed)"; exit 1; }; \
	if [ ! -s $(C_OUT)/user_a.c ]; then echo "compiler: EMPTY C from the seed compiler"; exit 1; fi; \
	cc -ansi -pedantic -Wall $(CC_QUIET) -o ./exilc $(C_OUT)/user_a.c $(SYS_HOST) 2>/dev/null \
	  || { echo "compiler: cc could not build the compiler"; exit 1; }; \
	./exilc --target c --c-out $(C_OUT)/user_smoke.c examples/hello_world.exl >/dev/null 2>&1 \
	  || { echo "compiler: the built binary cannot compile hello_world"; exit 1; }; \
	if [ ! -s $(C_OUT)/user_smoke.c ]; then echo "compiler: the built binary emitted EMPTY C"; exit 1; fi; \
	echo "compiler: ./exilc ready (`wc -l < $(C_OUT)/user_a.c` lines of C, built by cc; no OCaml involved)"

# The bootstrap ladder, using cc and the seed ONLY (no dune, no opam):
#   S  = compiler built from the seed        (seed's codegen — may be older)
#   Cb = S's C for the CURRENT source        (current codegen, emitted by old)
#   B  = compiler built from Cb
#   Cc = B's C for the CURRENT source        (current codegen, emitted by current)
# Cb == Cc is the fixpoint.  Cb differing from the seed's own text is EXPECTED —
# the seed is allowed to lag.  The gate goes red exactly when the seed can no
# longer compile the current source, which is precisely when it needs refreshing.
bootstrap-from-seed:
	@if [ ! -s $(SEED_C) ]; then echo "bootstrap-from-seed: MISSING or EMPTY $(SEED_C)"; exit 1; fi; \
	test -s tools/measure.py || { echo "bootstrap-from-seed: MISSING/EMPTY tools/measure.py"; exit 1; }; \
	cap=`sed -n 's/^ladder_vm_kb //p' $(BUDGET) 2>/dev/null`; \
	case "$$cap" in ''|*[!0-9]*) echo "bootstrap-from-seed: $(BUDGET) holds no whole ladder_vm_kb ('$$cap') - the ladder would run uncapped"; exit 1;; esac; \
	mkdir -p $(C_OUT) $(HOST_OUT); \
	rm -f $(C_OUT)/seed_b.c $(C_OUT)/seed_c.c $(C_OUT)/seed_ex.c $(C_OUT)/seed_enums.out $(C_OUT)/ladder.measure \
	      $(HOST_OUT)/exilc_seed $(HOST_OUT)/exilc_seed_b $(HOST_OUT)/seed_enums; \
	( ulimit -v $$cap; python3 tools/measure.py --to $(C_OUT)/ladder.measure cc -ansi -pedantic -Wall $(CC_QUIET) -o $(HOST_OUT)/exilc_seed $(SEED_C) $(SYS_HOST) ) 2>/dev/null \
	  || { echo "bootstrap-from-seed: cc could not build the seed within the ladder's cap of $$cap kB virtual (ulimit -v)"; exit 1; }; \
	( ulimit -v $$cap; python3 tools/measure.py --to $(C_OUT)/ladder.measure $(HOST_OUT)/exilc_seed --target c --c-out $(C_OUT)/seed_b.c src/exilc.exl ) >/dev/null 2>&1 \
	  || { echo "bootstrap-from-seed: the seed compiler cannot build the current source within the ladder's cap of $$cap kB virtual (ulimit -v) - refresh it (make seed)"; exit 1; }; \
	if [ ! -s $(C_OUT)/seed_b.c ]; then echo "bootstrap-from-seed: EMPTY stage-B C (mutual-failure floor)"; exit 1; fi; \
	( ulimit -v $$cap; python3 tools/measure.py --to $(C_OUT)/ladder.measure cc -ansi -pedantic -Wall $(CC_QUIET) -o $(HOST_OUT)/exilc_seed_b $(C_OUT)/seed_b.c $(SYS_HOST) ) 2>/dev/null \
	  || { echo "bootstrap-from-seed: cc could not build stage B within the ladder's cap of $$cap kB virtual (ulimit -v)"; exit 1; }; \
	( ulimit -v $$cap; python3 tools/measure.py --to $(C_OUT)/ladder.measure $(HOST_OUT)/exilc_seed_b --target c --c-out $(C_OUT)/seed_c.c src/exilc.exl ) >/dev/null 2>&1 \
	  || { echo "bootstrap-from-seed: stage B cannot build the current source within the ladder's cap of $$cap kB virtual (ulimit -v)"; exit 1; }; \
	if [ ! -s $(C_OUT)/seed_c.c ]; then echo "bootstrap-from-seed: EMPTY stage-C C (mutual-failure floor)"; exit 1; fi; \
	if ! cmp -s $(C_OUT)/seed_b.c $(C_OUT)/seed_c.c; then \
	  echo "bootstrap-from-seed: DRIFT — stage C != stage B, the chain reaches no fixpoint"; \
	  diff $(C_OUT)/seed_b.c $(C_OUT)/seed_c.c | head -20; exit 1; fi; \
	$(HOST_OUT)/exilc_seed_b --target host --c-out $(C_OUT)/seed_ex.c --link $(SYS_HOST) \
	  -o $(HOST_OUT)/seed_enums examples/enums.exl >/dev/null 2>&1 \
	  || { echo "bootstrap-from-seed: the seed-built compiler cannot build an example"; exit 1; }; \
	$(HOST_OUT)/seed_enums > $(C_OUT)/seed_enums.out 2>&1; \
	if ! diff -q examples/enums.expected $(C_OUT)/seed_enums.out >/dev/null; then \
	  echo "bootstrap-from-seed: the seed-built compiler emits a WRONG binary"; \
	  diff examples/enums.expected $(C_OUT)/seed_enums.out | head; exit 1; fi; \
	steps=`awk -v cap=$$cap 'NF != 13 || $$1 != "measure:" || $$11 + 0 <= 0 || $$13 + 0 <= 0 { bad = 1 } \
	  { r[NR] = $$11; v[NR] = $$13 } END { if (bad || NR != 4) { print "BAD"; exit } \
	  printf "cc the seed %d / %d, the seed on the source %d / %d, cc stage B %d / %d, stage B on the source %d / %d", r[1], v[1], r[2], v[2], r[3], v[3], r[4], v[4] }' $(C_OUT)/ladder.measure`; \
	if [ "$$steps" = "BAD" ] || [ -z "$$steps" ]; then \
	  echo "bootstrap-from-seed: tools/measure.py gave no four nonzero measures of the ladder's steps - the cap was held against nothing"; exit 1; fi; \
	echo "bootstrap-from-seed: clean (seed -> exilc -> itself; fixpoint at `wc -l < $(C_OUT)/seed_c.c` lines; no OCaml involved; each step's peak kB resident / virtual, under the cap of $$cap kB virtual: $$steps)"

# ===== rune — the first kernel-era feature's golden-C witness =====
#
# rune is judged by its own gate, not the frozen oracle (kernel-era features have
# no reference).  The SPINE is a standalone write-rune, and its
# witness is golden C: the port compiles the fixture and this gate asserts both
# directions of it.  PRESENCE — the `volatile <T> *` binding and its UL-suffixed
# base address are emitted; MULTIPLICITY — the count of volatile stores EQUALS the
# count of source `.write`s (a count, not a grep: elision drops it below, a
# duplicated store lifts it above — two distinct betrayals).  The emitted C must
# also be valid C89 with zero warnings.  It is NOT run: the fixture points at a
# real custom-chip register, so a store moves no copper here — the runnable
# rune-over-RAM witness is ram_roundtrip.exl.  Port-only, so it lives outside the
# oracle-comparing gates; needs only cc, so it rides in `selfhost-verify`.
RUNE_FIXTURE := tests/rune/write_spine.exl
selfhost-rune: $(EXILC_BIN)
	@rm -f $(C_OUT)/rune_spine.c $(C_OUT)/rune_spine.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/rune_spine.c $(RUNE_FIXTURE) >/dev/null 2>&1 \
	  || { echo "selfhost-rune: port rejected the rune fixture"; exit 1; }; \
	if [ ! -s $(C_OUT)/rune_spine.c ]; then \
	  echo "selfhost-rune: EMPTY emitted C (mutual-failure floor)"; exit 1; fi; \
	grep -q 'volatile unsigned long \*cop1lc;' $(C_OUT)/rune_spine.c \
	  || { echo "selfhost-rune: MISSING volatile rune binding (presence)"; exit 1; }; \
	grep -q '(volatile unsigned long \*)14676096UL;' $(C_OUT)/rune_spine.c \
	  || { echo "selfhost-rune: MISSING UL-suffixed base address (no-cast-warning)"; exit 1; }; \
	writes=`sed 's|//.*||' $(RUNE_FIXTURE) | grep -c '\.write('`; \
	stores=`grep -c '\*cop1lc = ' $(C_OUT)/rune_spine.c`; \
	if [ "$$stores" -eq 0 ]; then \
	  echo "selfhost-rune: zero volatile stores (floor)"; exit 1; fi; \
	if [ "$$writes" != "$$stores" ]; then \
	  echo "selfhost-rune: multiplicity — $$writes source writes but $$stores volatile stores (elision or duplication)"; exit 1; fi; \
	cc -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/rune_spine.c -o $(C_OUT)/rune_spine.o \
	  || { echo "selfhost-rune: emitted C is not clean C89 (-ansi -pedantic -Wall -Werror)"; exit 1; }; \
	rm -f $(C_OUT)/rune_read.c $(C_OUT)/rune_read.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/rune_read.c tests/rune/read_load.exl >/dev/null 2>&1 \
	  || { echo "selfhost-rune: port rejected the read fixture"; exit 1; }; \
	grep -q '\*out = \*status;' $(C_OUT)/rune_read.c \
	  || { echo "selfhost-rune: MISSING volatile load feeding store (read: *out = *status)"; exit 1; }; \
	cc -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/rune_read.c -o $(C_OUT)/rune_read.o \
	  || { echo "selfhost-rune: read_load C is not clean C89"; exit 1; }; \
	rm -f $(C_OUT)/rune_rfe.c $(C_OUT)/rune_rfe.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/rune_rfe.c tests/rune/read_for_effect.exl >/dev/null 2>&1 \
	  || { echo "selfhost-rune: port rejected a read kept for its effect on the hardware (read_for_effect)"; exit 1; }; \
	rfe_reads=`sed 's|//.*||' tests/rune/read_for_effect.exl | grep -c '\.read();'`; \
	rfe_loads=`grep -cE '^    (\*serdatr|colors\[3\]|\*\(\(volatile unsigned short \*\)\(14675968UL \+ 30UL\)\)|\(\(volatile unsigned short \*\)\(14675968UL \+ 384UL\)\)\[7\]);$$' $(C_OUT)/rune_rfe.c`; \
	if [ "$$rfe_reads" -ne 4 ] || [ "$$rfe_loads" != "$$rfe_reads" ]; then \
	  echo "selfhost-rune: read_for_effect - $$rfe_reads discarded reads but $$rfe_loads volatile loads kept as statements"; exit 1; fi; \
	cc -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/rune_rfe.c -o $(C_OUT)/rune_rfe.o \
	  || { echo "selfhost-rune: read_for_effect C is not clean C89"; exit 1; }; \
	rm -f $(C_OUT)/rune_wide.c $(C_OUT)/rune_wide.o $(C_OUT)/rune_wide.ir; \
	test -f tests/rune/wide_address.exl || { echo "selfhost-rune: MISSING tests/rune/wide_address.exl"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/rune_wide.c tests/rune/wide_address.exl >/dev/null 2>&1 \
	  || { echo "selfhost-rune: the port failed on an address wider than ten digits (wide_address)"; exit 1; }; \
	for want in '1099511627776UL' '2199023255552UL'; do \
	  grep -q "$$want" $(C_OUT)/rune_wide.c || { echo "selfhost-rune: wide_address - $$want is not in the C whole"; exit 1; }; \
	done; \
	cc -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/rune_wide.c -o $(C_OUT)/rune_wide.o \
	  || { echo "selfhost-rune: wide_address C is not clean C89"; exit 1; }; \
	$(EXILC_BIN) --emit-typed-ir --user-only tests/rune/wide_address.exl > $(C_OUT)/rune_wide.ir 2>/dev/null; \
	grep -q '1099511627776' $(C_OUT)/rune_wide.ir || { echo "selfhost-rune: wide_address - the typed IR dump does not carry the address whole"; exit 1; }; \
	for wr in 'reject_wide_literal_write:literal 10000000000 does not fit the rune'"'"'s width (u32)' \
	          'reject_wide_index:index 20000000000 out of rune extent 10000000000'; do \
	  wf=$${wr%%:*}; wm=$${wr#*:}; \
	  test -f tests/rune/$$wf.exl || { echo "selfhost-rune: MISSING tests/rune/$$wf.exl"; exit 1; }; \
	  rm -f $(C_OUT)/rune_ww.c $(C_OUT)/rune_ww.err; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/rune_ww.c tests/rune/$$wf.exl >/dev/null 2>$(C_OUT)/rune_ww.err; then \
	    echo "selfhost-rune: $$wf - the port ACCEPTED it"; exit 1; fi; \
	  grep -qF "$$wm" $(C_OUT)/rune_ww.err || { echo "selfhost-rune: $$wf - not refused with the number whole: `head -1 $(C_OUT)/rune_ww.err`"; exit 1; }; \
	done; \
	rm -f $(C_OUT)/r1.c $(C_OUT)/r1.err $(C_OUT)/r2.c $(C_OUT)/r2.err; \
	rm -f $(C_OUT)/r8.c $(C_OUT)/r8.err $(C_OUT)/r9.c $(C_OUT)/r9.err $(C_OUT)/r10.c $(C_OUT)/r10.err; \
	for rr in r8:tests/rune/reject_read_args.exl r9:tests/rune/reject_reg_read_args.exl \
	          r10:tests/rune/reject_ward_field_read_args.exl; do \
	  tag=$${rr%%:*}; fx=$${rr##*:}; \
	  test -f $$fx || { echo "selfhost-rune: MISSING $$fx"; exit 1; }; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/$$tag.c $$fx >/dev/null 2>$(C_OUT)/$$tag.err; then \
	    echo "selfhost-rune: $$tag - port ACCEPTED extra arguments to a rune .read (they are DROPPED, not ignored)"; exit 1; fi; \
	  if [ ! -s $(C_OUT)/$$tag.err ]; then echo "selfhost-rune: $$tag empty diagnostic (floor)"; exit 1; fi; \
	  grep -q 'a rune `.read` takes no arguments' $(C_OUT)/$$tag.err \
	    || { echo "selfhost-rune: $$tag wrong message: `head -1 $(C_OUT)/$$tag.err`"; exit 1; }; \
	done; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/r1.c tests/rune/reject_write_on_read.exl >/dev/null 2>$(C_OUT)/r1.err; then \
	  echo "selfhost-rune: R1 — port ACCEPTED a write on a read-only rune"; exit 1; fi; \
	if [ ! -s $(C_OUT)/r1.err ]; then echo "selfhost-rune: R1 empty diagnostic (floor)"; exit 1; fi; \
	grep -q 'cannot write a read-only rune' $(C_OUT)/r1.err \
	  || { echo "selfhost-rune: R1 wrong message: `head -1 $(C_OUT)/r1.err`"; exit 1; }; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/r2.c tests/rune/reject_read_on_write.exl >/dev/null 2>$(C_OUT)/r2.err; then \
	  echo "selfhost-rune: R2 — port ACCEPTED a read on a write-only rune"; exit 1; fi; \
	if [ ! -s $(C_OUT)/r2.err ]; then echo "selfhost-rune: R2 empty diagnostic (floor)"; exit 1; fi; \
	grep -q 'cannot read a write-only rune' $(C_OUT)/r2.err \
	  || { echo "selfhost-rune: R2 wrong message: `head -1 $(C_OUT)/r2.err`"; exit 1; }; \
	rm -f $(C_OUT)/rune_strobe.c $(C_OUT)/rune_strobe.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/rune_strobe.c tests/rune/strobe_spine.exl >/dev/null 2>&1 \
	  || { echo "selfhost-rune: port rejected the strobe fixture"; exit 1; }; \
	strobes=`sed 's|//.*||' tests/rune/strobe_spine.exl | grep -c '\.strobe('`; \
	zstores=`grep -c '\*copjmp1 = 0;' $(C_OUT)/rune_strobe.c`; \
	if [ "$$zstores" -eq 0 ]; then echo "selfhost-rune: strobe emitted zero stores (floor)"; exit 1; fi; \
	if [ "$$strobes" != "$$zstores" ]; then \
	  echo "selfhost-rune: strobe multiplicity — $$strobes strobes but $$zstores '= 0;' stores (a duplicated strobe is two copper starts)"; exit 1; fi; \
	cc -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/rune_strobe.c -o $(C_OUT)/rune_strobe.o \
	  || { echo "selfhost-rune: strobe C is not clean C89"; exit 1; }; \
	rm -f $(C_OUT)/rune_rf.c $(C_OUT)/rune_rf.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/rune_rf.c tests/rune/reg_file.exl >/dev/null 2>&1 \
	  || { echo "selfhost-rune: port rejected the register-file fixture"; exit 1; }; \
	grep -q 'volatile unsigned short \*color;' $(C_OUT)/rune_rf.c \
	  || { echo "selfhost-rune: MISSING register-file volatile binding"; exit 1; }; \
	grep -q 'color\[0\] = 4095;' $(C_OUT)/rune_rf.c \
	  || { echo "selfhost-rune: MISSING static indexed store color[0]=4095"; exit 1; }; \
	grep -q 'color\[i\] = 0;' $(C_OUT)/rune_rf.c \
	  || { echo "selfhost-rune: MISSING runtime indexed store color[i] (unchecked index)"; exit 1; }; \
	grep -q '= color\[0\];' $(C_OUT)/rune_rf.c \
	  || { echo "selfhost-rune: MISSING register-file read load color[0]"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/rune_rf.c -o $(C_OUT)/rune_rf.o \
	  || { echo "selfhost-rune: register-file C is not clean C89 at -O2"; exit 1; }; \
	rm -f $(C_OUT)/rune_r4.c $(C_OUT)/rune_r4.err; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/rune_r4.c tests/rune/reject_index_over_extent.exl >/dev/null 2>$(C_OUT)/rune_r4.err; then \
	  echo "selfhost-rune: R4 — port ACCEPTED a static index past the extent"; exit 1; fi; \
	if [ ! -s $(C_OUT)/rune_r4.err ]; then echo "selfhost-rune: R4 empty diagnostic (floor)"; exit 1; fi; \
	grep -q 'index 40 out of rune extent 32' $(C_OUT)/rune_r4.err \
	  || { echo "selfhost-rune: R4 wrong message: `head -1 $(C_OUT)/rune_r4.err`"; exit 1; }; \
	rm -f $(C_OUT)/rjA.c $(C_OUT)/rjA.err; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/rjA.c tests/rune/reject_amp_rune.exl >/dev/null 2>$(C_OUT)/rjA.err; then \
	  echo "selfhost-rune: R5 — port ACCEPTED &rune"; exit 1; fi; \
	grep -q 'a rune is not an ordinary pointer' $(C_OUT)/rjA.err \
	  || { echo "selfhost-rune: R5 wrong message: `head -1 $(C_OUT)/rjA.err`"; exit 1; }; \
	rm -f $(C_OUT)/rjB.c $(C_OUT)/rjB.err; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/rjB.c tests/rune/reject_free_rune.exl >/dev/null 2>$(C_OUT)/rjB.err; then \
	  echo "selfhost-rune: R6 — port ACCEPTED free(rune)"; exit 1; fi; \
	grep -q 'got write rune<u32>' $(C_OUT)/rjB.err \
	  || { echo "selfhost-rune: R6 wrong message: `head -1 $(C_OUT)/rjB.err`"; exit 1; }; \
	for rx in reject_assign_rune_by_its_path_beside_an_extern_var:"cannot assign to 'raw::K' - it's a rune (write it with \`.write()\`)" \
	          reject_assign_rune_in_its_module_beside_an_extern_var:"cannot assign to 'K' - it's a rune (write it with \`.write()\`)" \
	          reject_assign_rune_at_the_root:"cannot assign to 'K' - it's a rune (write it with \`.write()\`)" \
	          reject_assign_rune_at_the_root_read_only:"cannot assign to 'K' - it's a rune (write it with \`.write()\`)" \
	          reject_assign_root_rune_from_a_module:"cannot assign to 'K' - it's a rune (write it with \`.write()\`)" \
	          reject_assign_local_rune:"cannot assign to 'cell' - it's a rune (write it with \`.write()\`)" \
	          reject_assign_rune_in_its_module:"cannot assign to 'K' - it's a rune (write it with \`.write()\`)" \
	          reject_assign_rune_by_its_path:"cannot assign to 'm::K' - it's a rune (write it with \`.write()\`)" \
	          reject_assign_alias_of_a_constant_beside_a_root_rune:"cannot assign to immutable 'K'" \
	          accept_assign_local_named_like_a_module_rune:"ACCEPT" \
	          accept_write_rune_beside_an_assignment_refusal:"ACCEPT" \
	          accept_write_rune_by_its_path:"ACCEPT" \
	          accept_write_rune_by_a_path_past_a_nearer_fn:"ACCEPT"; do \
	  rf=tests/rune/$${rx%%:*}.exl; rw=$${rx#*:}; \
	  test -f $$rf || { echo "selfhost-rune: MISSING $$rf"; exit 1; }; \
	  rm -f $(C_OUT)/rjR.c $(C_OUT)/rjR.err; \
	  if [ "$$rw" = ACCEPT ]; then \
	    $(EXILC_BIN) --target c --c-out $(C_OUT)/rjR.c $$rf >/dev/null 2>$(C_OUT)/rjR.err \
	      || { echo "selfhost-rune: port REFUSED $$rf: `grep -m1 'error:' $(C_OUT)/rjR.err`"; exit 1; }; \
	    cc -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/rjR.c -o $(C_OUT)/rjR.o \
	      || { echo "selfhost-rune: $$rf - the emission is not clean C89"; exit 1; }; \
	    continue; fi; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/rjR.c $$rf >/dev/null 2>$(C_OUT)/rjR.err; then \
	    echo "selfhost-rune: port ACCEPTED an assignment to a rune ($$rf)"; exit 1; fi; \
	  test ! -f $(C_OUT)/rjR.c || { echo "selfhost-rune: port wrote C for $$rf"; exit 1; }; \
	  grep -qF "$$rw" $(C_OUT)/rjR.err \
	    || { echo "selfhost-rune: $$rf wrong message: `head -1 $(C_OUT)/rjR.err`"; exit 1; }; \
	done; \
	rm -f $(C_OUT)/rjC.c $(C_OUT)/rjC.err; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/rjC.c tests/rune/reject_write_overflow.exl >/dev/null 2>$(C_OUT)/rjC.err; then \
	  echo "selfhost-rune: R7 — port ACCEPTED a too-wide rune write"; exit 1; fi; \
	grep -q "does not fit the rune's width" $(C_OUT)/rjC.err \
	  || { echo "selfhost-rune: R7 wrong message: `head -1 $(C_OUT)/rjC.err`"; exit 1; }; \
	rm -f $(C_OUT)/rjD.c $(C_OUT)/rjD.err; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/rjD.c tests/rune/reject_toplevel_ampglobal.exl >/dev/null 2>$(C_OUT)/rjD.err; then \
	  echo "selfhost-rune: R3b — port ACCEPTED a top-level &GLOBAL rune"; exit 1; fi; \
	if grep -q 'internal:' $(C_OUT)/rjD.err; then echo "selfhost-rune: R3b is ICE-enforced, not a clean diagnostic (tl3)"; exit 1; fi; \
	grep -q 'top-level rune base must be an integer' $(C_OUT)/rjD.err \
	  || { echo "selfhost-rune: R3b wrong message: `head -1 $(C_OUT)/rjD.err`"; exit 1; }; \
	rm -f $(C_OUT)/rune_tl.c $(C_OUT)/rune_tl.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/rune_tl.c tests/rune/top_level.exl >/dev/null 2>&1 \
	  || { echo "selfhost-rune: port rejected the top-level fixture (item kind not yet ported?)"; exit 1; }; \
	tlg=`grep -c '\*const .* = (volatile' $(C_OUT)/rune_tl.c`; \
	if [ "$$tlg" != "3" ]; then echo "selfhost-rune: expected 3 top-level 'volatile T *const' globals, got $$tlg"; exit 1; fi; \
	grep -q 'volatile unsigned long \*const ex_cop1lc = (volatile unsigned long \*)14676096UL;' $(C_OUT)/rune_tl.c \
	  || { echo "selfhost-rune: MISSING top-level *const global (ex_cop1lc)"; exit 1; }; \
	grep -q '\*ex_cop1lc = list_addr;' $(C_OUT)/rune_tl.c \
	  || { echo "selfhost-rune: MISSING top-level rune use across functions (*ex_cop1lc = list_addr)"; exit 1; }; \
	grep -q 'ex_color\[i\] = 0;' $(C_OUT)/rune_tl.c \
	  || { echo "selfhost-rune: MISSING top-level register-file use (ex_color[i])"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/rune_tl.c -o $(C_OUT)/rune_tl.o \
	  || { echo "selfhost-rune: top-level rune C is not clean C89 at -O2"; exit 1; }; \
	rm -f $(C_OUT)/rune_sig.c $(C_OUT)/rune_sig.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/rune_sig.c tests/rune/sig_annotation.exl >/dev/null 2>&1 \
	  || { echo "selfhost-rune: P1 — port rejected the signature annotation"; exit 1; }; \
	grep -q 'volatile unsigned short \*r' $(C_OUT)/rune_sig.c \
	  || { echo "selfhost-rune: P1 param did not lower to a volatile T* (the annotation must be the same type, not a new one)"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/rune_sig.c -o $(C_OUT)/rune_sig.o \
	  || { echo "selfhost-rune: P1 signature C is not clean C89 at -O2"; exit 1; }; \
	rm -f $(C_OUT)/rune_att.c; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/rune_att.c tests/rune/accept_attenuation.exl >/dev/null 2>&1 \
	  || { echo "selfhost-rune: ACCEPT-probe — port REJECTED attenuation (readwrite lent as read/write is FEWER rights)"; exit 1; }; \
	for row in \
	  "P1-dir|reject_sig_direction|expected write rune<u16>, got read rune<u16>" \
	  "P1-widen|reject_sig_widening|expected readwrite rune<u16>, got write rune<u16>" \
	  "P1-bare|reject_bare_rune_ty|a rune type needs its direction" ; do \
	  id=`echo "$$row" | cut -d'|' -f1`; fx=`echo "$$row" | cut -d'|' -f2`; msg=`echo "$$row" | cut -d'|' -f3`; \
	  rm -f $(C_OUT)/prow.c $(C_OUT)/prow.err; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/prow.c tests/rune/$$fx.exl >/dev/null 2>$(C_OUT)/prow.err; then \
	    echo "selfhost-rune: $$id — port ACCEPTED tests/rune/$$fx.exl"; exit 1; fi; \
	  if grep -q 'internal:' $(C_OUT)/prow.err; then echo "selfhost-rune: $$id is ICE-enforced"; exit 1; fi; \
	  grep -qF "$$msg" $(C_OUT)/prow.err \
	    || { echo "selfhost-rune: $$id wrong message: `head -1 $(C_OUT)/prow.err`"; exit 1; }; \
	done; \
	rm -f $(C_OUT)/rune_rr.c $(HOST_OUT)/rune_rr $(C_OUT)/rune_rr.out $(C_OUT)/rune_rr.expected; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/rune_rr.c tests/rune/ram_roundtrip.exl >/dev/null 2>&1 \
	  || { echo "selfhost-rune: port rejected the rune-over-RAM witness"; exit 1; }; \
	grep -q '(volatile unsigned long \*)(&SCRATCH))' $(C_OUT)/rune_rr.c \
	  || { echo "selfhost-rune: MISSING &global rune base ((volatile T*)(&SCRATCH))"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/rune_rr $(C_OUT)/rune_rr.c tests/rune/ram_roundtrip_stub.c $(SYS_HOST) \
	  || { echo "selfhost-rune: rune-over-RAM C is not clean C89 at -O2"; exit 1; }; \
	$(HOST_OUT)/rune_rr > $(C_OUT)/rune_rr.out 2>&1; \
	printf '11\n22\n0\n305419896\n' > $(C_OUT)/rune_rr.expected; \
	if ! diff -q $(C_OUT)/rune_rr.expected $(C_OUT)/rune_rr.out >/dev/null; then \
	  echo "selfhost-rune: rune-over-RAM round-trip WRONG (volatile lowering broken at -O2):"; cat $(C_OUT)/rune_rr.out; exit 1; fi; \
	echo "selfhost-rune: clean (golden $$writes==$$stores + read + $$rfe_loads reads kept for their effect + a 13-digit address whole in C and IR, and 11-digit literal and index whole in refusals + strobe $$strobes==$$zstores + register-file color[i] + top-level $$tlg *const globals + rejection table R1-R10 (all three read paths refuse arguments) + P1 signatures (dir across the call boundary, widening, bare) + ACCEPT attenuation + rune-over-RAM round-trip+width at -O2; cc -Wall -Werror)"

# ===== ward capability — the port's golden gate =====
#
# The ward era's differential gate.  Ward composes rune: a field access folds to
# a rune at (base + offset), the base and offset kept SEPARATE.  The
# type+instance+field spine asserts the fold shape, zero-storage (the
# instance leaks no C variable), and clean C89.  Grows with the feature — offset
# overlap (W1), the runnable ward-over-RAM witness, and the full W table ride
# later increments.
selfhost-ward: $(EXILC_BIN)
	@rm -f $(C_OUT)/ward_spine.c $(C_OUT)/ward_spine.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/ward_spine.c tests/ward/ward_spine.exl >/dev/null 2>&1 \
	  || { echo "selfhost-ward: port rejected the ward spine"; exit 1; }; \
	if [ ! -s $(C_OUT)/ward_spine.c ]; then echo "selfhost-ward: EMPTY emitted C (floor)"; exit 1; fi; \
	grep -q '(volatile unsigned long \*)(14675968UL + 128UL)) = 74565;' $(C_OUT)/ward_spine.c \
	  || { echo "selfhost-ward: MISSING ward field write as base+offset"; exit 1; }; \
	grep -q '(volatile unsigned short \*)(14675968UL + 136UL)) = 0;' $(C_OUT)/ward_spine.c \
	  || { echo "selfhost-ward: MISSING ward field strobe as base+offset"; exit 1; }; \
	if grep -q 'custom' $(C_OUT)/ward_spine.c; then \
	  echo "selfhost-ward: instance 'custom' leaked into C (zero-storage violated)"; exit 1; fi; \
	cc -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/ward_spine.c -o $(C_OUT)/ward_spine.o \
	  || { echo "selfhost-ward: emitted C is not clean C89 (-ansi -pedantic -Wall -Werror)"; exit 1; }; \
	rm -f $(C_OUT)/ward_ov.c $(C_OUT)/ward_ov.err; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/ward_ov.c tests/ward/reject_overlap.exl >/dev/null 2>$(C_OUT)/ward_ov.err; then \
	  echo "selfhost-ward: W1 — port ACCEPTED overlapping ward fields"; exit 1; fi; \
	if grep -q 'internal:' $(C_OUT)/ward_ov.err; then echo "selfhost-ward: W1 is ICE-enforced, not a clean diagnostic"; exit 1; fi; \
	grep -q "fields 'a' \[0, 4) and 'b' \[2, 4) overlap" $(C_OUT)/ward_ov.err \
	  || { echo "selfhost-ward: W1 wrong message (must name both fields + ranges): `head -1 $(C_OUT)/ward_ov.err`"; exit 1; }; \
	rm -f $(C_OUT)/ward_ovw.c $(C_OUT)/ward_ovw.err; \
	test -f tests/ward/reject_overlap_wide.exl || { echo "selfhost-ward: MISSING tests/ward/reject_overlap_wide.exl"; exit 1; }; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/ward_ovw.c tests/ward/reject_overlap_wide.exl >/dev/null 2>$(C_OUT)/ward_ovw.err; then \
	  echo "selfhost-ward: W1 wide - port ACCEPTED overlapping ward fields"; exit 1; fi; \
	grep -q "fields 'a' \[1099511627776, 1099511627780) and 'b' \[1099511627778, 1099511627780) overlap" $(C_OUT)/ward_ovw.err \
	  || { echo "selfhost-ward: W1 wide - the ranges are not named whole: `head -1 $(C_OUT)/ward_ovw.err`"; exit 1; }; \
	rm -f $(C_OUT)/ward_rf.c $(C_OUT)/ward_rf.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/ward_rf.c tests/ward/reg_field.exl >/dev/null 2>&1 \
	  || { echo "selfhost-ward: port rejected the register-file field fixture"; exit 1; }; \
	grep -q '((volatile unsigned short \*)(14675968UL + 384UL))\[31\] = 0;' $(C_OUT)/ward_rf.c \
	  || { echo "selfhost-ward: MISSING register-file field extreme index color[31] at 0x180"; exit 1; }; \
	grep -q '((volatile unsigned short \*)(14675968UL + 384UL))\[0\] = 4095;' $(C_OUT)/ward_rf.c \
	  || { echo "selfhost-ward: MISSING register-file field color[0]"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/ward_rf.c -o $(C_OUT)/ward_rf.o \
	  || { echo "selfhost-ward: register-file field C is not clean C89 at -O2"; exit 1; }; \
	rm -f $(C_OUT)/ward_fo.c $(C_OUT)/ward_fo.err; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/ward_fo.c tests/ward/reject_file_overlap.exl >/dev/null 2>$(C_OUT)/ward_fo.err; then \
	  echo "selfhost-ward: W1(file) — port ACCEPTED a file overlapping a scalar"; exit 1; fi; \
	grep -q "fields 'bank' \[0, 16) and 'x' \[8, 10) overlap" $(C_OUT)/ward_fo.err \
	  || { echo "selfhost-ward: W1(file) wrong message (file range N·size): `head -1 $(C_OUT)/ward_fo.err`"; exit 1; }; \
	rm -f $(C_OUT)/ward_tl.c $(C_OUT)/ward_tl.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/ward_tl.c tests/ward/top_level.exl >/dev/null 2>&1 \
	  || { echo "selfhost-ward: port rejected the top-level ward fixture"; exit 1; }; \
	tla=`grep -c '(14675968UL + 128UL))' $(C_OUT)/ward_tl.c`; \
	if [ "$$tla" != "2" ]; then echo "selfhost-ward: top-level field fold not identical per use-site — expected 2 (chipa.cop1lc from 2 fns), got $$tla"; exit 1; fi; \
	grep -q '(14548992UL + 128UL))' $(C_OUT)/ward_tl.c \
	  || { echo "selfhost-ward: NDK second-instance fold missing (chipb at a different base)"; exit 1; }; \
	if grep -qE 'chipa|chipb' $(C_OUT)/ward_tl.c; then echo "selfhost-ward: top-level ward instance leaked into C (zero-storage violated)"; exit 1; fi; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/ward_tl.c -o $(C_OUT)/ward_tl.o \
	  || { echo "selfhost-ward: top-level ward C is not clean C89 at -O2"; exit 1; }; \
	rm -f $(C_OUT)/ward_tg.c $(C_OUT)/ward_tg.err; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/ward_tg.c tests/ward/reject_toplevel_ampglobal.exl >/dev/null 2>$(C_OUT)/ward_tg.err; then \
	  echo "selfhost-ward: top-level &GLOBAL — port ACCEPTED"; exit 1; fi; \
	if grep -q 'internal:' $(C_OUT)/ward_tg.err; then echo "selfhost-ward: top-level &GLOBAL is ICE-enforced, not clean (R3b mirror)"; exit 1; fi; \
	grep -q 'top-level ward base must be an integer' $(C_OUT)/ward_tg.err \
	  || { echo "selfhost-ward: top-level &GLOBAL wrong message: `head -1 $(C_OUT)/ward_tg.err`"; exit 1; }; \
	for row in \
	  "W2|reject_nonconst_base|must be an integer (MMIO) or \`&GLOBAL\` (RAM)" \
	  "W3|reject_unknown_field|no field 'zzz' on ward 'C'" \
	  "W5|reject_ward_as_value|a ward is an overlay, not a value" \
	  "W4-R1|reject_field_r1|cannot write a read-only rune" \
	  "W4-R7|reject_field_r7|does not fit the rune's width" \
	  "W4-R5|reject_field_r5|a rune is not an ordinary pointer" ; do \
	  id=`echo "$$row" | cut -d'|' -f1`; fx=`echo "$$row" | cut -d'|' -f2`; msg=`echo "$$row" | cut -d'|' -f3`; \
	  rm -f $(C_OUT)/wrow.c $(C_OUT)/wrow.err; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/wrow.c tests/ward/$$fx.exl >/dev/null 2>$(C_OUT)/wrow.err; then \
	    echo "selfhost-ward: $$id — port ACCEPTED tests/ward/$$fx.exl"; exit 1; fi; \
	  if [ ! -s $(C_OUT)/wrow.err ]; then echo "selfhost-ward: $$id empty diagnostic (floor)"; exit 1; fi; \
	  if grep -q 'internal:' $(C_OUT)/wrow.err; then echo "selfhost-ward: $$id is ICE-enforced, not a clean diagnostic"; exit 1; fi; \
	  grep -qF "$$msg" $(C_OUT)/wrow.err \
	    || { echo "selfhost-ward: $$id wrong message: `head -1 $(C_OUT)/wrow.err`"; exit 1; }; \
	done; \
	rm -f $(C_OUT)/ward_ai.c $(C_OUT)/ward_ai.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/ward_ai.c tests/ward/accept_runtime_index.exl >/dev/null 2>&1 \
	  || { echo "selfhost-ward: ACCEPT-probe — port REJECTED a runtime register-file index (deliberately unchecked; the limit is a contract)"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/ward_ai.c -o $(C_OUT)/ward_ai.o \
	  || { echo "selfhost-ward: ACCEPT-probe C is not clean at -O2"; exit 1; }; \
	rm -f $(C_OUT)/ward_rr.c $(HOST_OUT)/ward_rr $(C_OUT)/ward_rr.out $(C_OUT)/ward_rr.expected; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/ward_rr.c tests/ward/ward_roundtrip.exl >/dev/null 2>&1 \
	  || { echo "selfhost-ward: port rejected the ward-over-RAM witness"; exit 1; }; \
	tn=`grep -o 'extern struct ex_[a-z0-9_]* SCRATCH' $(C_OUT)/ward_rr.c | sed 's/extern struct //;s/ SCRATCH//'`; \
	if [ -z "$$tn" ]; then echo "selfhost-ward: the ward-over-RAM emission no longer declares SCRATCH as a struct - the stub cannot define what it does not name"; exit 1; fi; \
	grep -q "struct $$tn {" tests/ward/ward_roundtrip_stub.c \
	  || { echo "selfhost-ward: the emission declares SCRATCH as 'struct $$tn' and the stub defines a different type - they would link to different storage"; exit 1; }; \
	grep -q '(char \*)&SCRATCH + 4UL' $(C_OUT)/ward_rr.c \
	  || { echo "selfhost-ward: MISSING &global field address ((char*)&SCRATCH + offset)"; exit 1; }; \
	cc -O2 -fno-strict-aliasing -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ward_rr $(C_OUT)/ward_rr.c tests/ward/ward_roundtrip_stub.c $(SYS_HOST) \
	  || { echo "selfhost-ward: ward-over-RAM C is not clean at -O2 (-fno-strict-aliasing: MMIO overlays untyped memory)"; exit 1; }; \
	$(HOST_OUT)/ward_rr > $(C_OUT)/ward_rr.out 2>&1; \
	printf '43981\n4660\n255\n' > $(C_OUT)/ward_rr.expected; \
	if ! diff -q $(C_OUT)/ward_rr.expected $(C_OUT)/ward_rr.out >/dev/null; then \
	  echo "selfhost-ward: ward-over-RAM WRONG (offsets/disjointness broken at -O2):"; cat $(C_OUT)/ward_rr.out; exit 1; fi; \
	echo "selfhost-ward: clean (spine + register-file field color[31]@0x180 + top-level instances (fold ×2 + NDK 2-base + zero-storage) + rejection table W1-W5 (W1 scalar+file+13-digit ranges, W2, W3, W4→R1/R5/R7 through a FIELD, W5) + ACCEPT runtime-index limit + ward-over-RAM 43981/4660/255 at -O2; cc -Wall -Werror)"

# ===== defer x loop jumps (P3) — the exit guarantee, on EVERY path =====
#
# `defer` used to be swallowed by `break` / `continue`: a registered hole
# that seal turns from a wart into a hazard, since a seal left by a
# `break` would leave interrupts masked forever.  Port-only: the FROZEN oracle
# still has the old behaviour, so this is a deliberate, registered divergence —
# see SELFHOST-PLUMBING-REGISTER.md #5.  The corpus was measured neutral before
# the fix (no function anywhere pairs defer with a loop jump), which is why no
# comparing gate moves.  `arm_jumps` holds the promise for a jump written
# inside a match arm, which a second walker emitted and first left bare.
selfhost-defer: $(EXILC_BIN)
	@rm -f $(C_OUT)/defer_exits.c $(HOST_OUT)/defer_exits $(C_OUT)/defer_exits.out; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/defer_exits.c tests/defer/exits.exl >/dev/null 2>&1 \
	  || { echo "selfhost-defer: port rejected the exits fixture"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/defer_exits $(C_OUT)/defer_exits.c $(SYS_HOST) \
	  || { echo "selfhost-defer: emitted C is not clean C89 at -O2"; exit 1; }; \
	$(HOST_OUT)/defer_exits > $(C_OUT)/defer_exits.out 2>&1; \
	if ! diff -q tests/defer/exits.expected $(C_OUT)/defer_exits.out >/dev/null; then \
	  echo "selfhost-defer: WRONG defer trace (an exit path lost or gained a defer):"; \
	  diff tests/defer/exits.expected $(C_OUT)/defer_exits.out | head -8; exit 1; fi; \
	test -s tests/defer/arm_jumps.expected || { echo "selfhost-defer: MISSING/EMPTY tests/defer/arm_jumps.expected"; exit 1; }; \
	rm -f $(C_OUT)/defer_arms.c $(HOST_OUT)/defer_arms $(C_OUT)/defer_arms.out; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/defer_arms.c tests/defer/arm_jumps.exl >/dev/null 2>&1 \
	  || { echo "selfhost-defer: port rejected the arm-jumps fixture"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/defer_arms $(C_OUT)/defer_arms.c $(SYS_HOST) \
	  || { echo "selfhost-defer: arm-jumps C is not clean C89 at -O2"; exit 1; }; \
	$(HOST_OUT)/defer_arms > $(C_OUT)/defer_arms.out 2>&1; \
	if ! diff -q tests/defer/arm_jumps.expected $(C_OUT)/defer_arms.out >/dev/null; then \
	  echo "selfhost-defer: WRONG defer trace for a jump out of a match arm:"; \
	  diff tests/defer/arm_jumps.expected $(C_OUT)/defer_arms.out | head -8; exit 1; fi; \
	echo "selfhost-defer: clean (defer fires on normal exit, continue, break, return, and through nesting - inner jumps leave outer defers alone - RUNS `tr '\n' '/' < $(C_OUT)/defer_exits.out | sed 's|/$$||'`; and on a break or continue out of a match arm, in statement and value position, while an arm's own loop leaves them alone - RUNS `tr '\n' '/' < $(C_OUT)/defer_arms.out | sed 's|/$$||'`)"

# ===== differential fuzzing =====
#
# A6: `make fuzz` is a SEPARATE seeded target, deterministic per seed, outside
# `selfhost-verify` — the verification suite must stay deterministic.
#
# The pair is the port and its partner: the port's previous release, the floor
# of FUZZ_REF built by its own seed ladder (make floor-binary) and kept in
# $(FLOOR_DIR). By default FUZZ_REF is the nearest tag before HEAD that is
# last-ocaml or a release after it (tools/fuzz/partner.sh); before last-ocaml
# exists the caller names it: FUZZ_REF=<commit>.
FUZZ_SEED  ?= 1
FUZZ_N     ?= 150
# The mix is STEERED by the measured death-per-stage split, so the
# hand-set rate is no longer the default. `FUZZ_STEER=0` reproduces the
# earlier stream shape and is what `FUZZ_RATE` is for.
FUZZ_STEER ?= 1
FUZZ_RATE  ?= 0
FUZZ_FLAGS := $(if $(filter 0,$(FUZZ_STEER)),--no-steer --graft-rate $(FUZZ_RATE),)
FUZZ_REF   ?= $(shell sh tools/fuzz/partner.sh)
FUZZ_ORACLE = $(FLOOR_DIR)/exilc-$(shell git rev-parse --verify -q --short "$(FUZZ_REF)^{commit}" 2>/dev/null)
.PHONY: fuzz fuzz-partner fuzz-partner-control fuzz-witness fuzz-classes fuzz-seed-hunt fuzz-budget-witness fuzz-limits fuzz-gates
fuzz-partner:
	@test -n "$(FUZZ_REF)" || { echo "fuzz-partner: no partner - there is no tag last-ocaml yet; name one: FUZZ_REF=<commit>"; exit 1; }; \
	sha=`git rev-parse --verify -q --short "$(FUZZ_REF)^{commit}"` || { echo "fuzz-partner: '$(FUZZ_REF)' is not a commit"; exit 1; }; \
	test -x $(FLOOR_DIR)/exilc-$$sha || $(MAKE) --no-print-directory floor-binary REF=$$sha || exit 1; \
	echo "fuzz-partner: $(FLOOR_DIR)/exilc-$$sha, the port of $(FUZZ_REF)"

# The partner's rule, along a history made for it: none before last-ocaml, then
# last-ocaml on it and after it (an older release passed over), then the newest
# release once one follows.
fuzz-partner-control:
	@test -f tools/fuzz/partner.sh || { echo "fuzz-partner-control: MISSING tools/fuzz/partner.sh"; exit 1; }; \
	r=$(C_OUT)/fuzz_partner_repo; rm -rf $(C_OUT)/fuzz_partner_repo; mkdir -p $$r; \
	p=$(CURDIR)/tools/fuzz/partner.sh; \
	g="git -C $$r -c user.name=control -c user.email=control@localhost -c commit.gpgsign=false"; \
	{ $$g init -q . && $$g commit -q --allow-empty -m one && $$g tag v1.4.1 && $$g commit -q --allow-empty -m two; } \
	  || { echo "fuzz-partner-control: could not make the control's repository"; exit 1; }; \
	at0=`cd $$r && sh $$p`; \
	$$g tag last-ocaml; at1=`cd $$r && sh $$p`; \
	$$g commit -q --allow-empty -m three; at2=`cd $$r && sh $$p`; \
	$$g tag v2.0.0; at3=`cd $$r && sh $$p`; \
	$$g commit -q --allow-empty -m four; at4=`cd $$r && sh $$p`; \
	rm -rf $(C_OUT)/fuzz_partner_repo; \
	got="[$$at0] [$$at1] [$$at2] [$$at3] [$$at4]"; want="[] [last-ocaml] [last-ocaml] [last-ocaml] [v2.0.0]"; \
	[ "$$got" = "$$want" ] || { echo "fuzz-partner-control: along the history the partner read $$got, not $$want"; exit 1; }; \
	echo "fuzz-partner-control: clean (no last-ocaml: none, the caller names it; on last-ocaml and after it: last-ocaml, the older v1.4.1 passed over; on the release v2.0.0: last-ocaml; after it: v2.0.0)"

# The comparator's own control: each class - silence, a status, a line, the C,
# an abort on either side, C that is no C89, a hang on either side under a
# budget of 2 s - on an input made for it, against
# two stand-ins for the compilers (tools/fuzz/fuzz.py --selftest). Before the tag
# this gate was fuzz-filters, the floor of the recognisers of the divergences
# registered against the reference, which left with it.
fuzz-classes: $(EXILC_BIN)
	@EXILC_BIN=$(EXILC_BIN) python3 tools/fuzz/fuzz.py --seed 0 --selftest --cc --budget 2

# The fuzzer's stated limits, executable. A limit nobody measures
# drifts into folklore, and one measured here goes red the day a future round
# closes it, so closing it has to be a decision rather than a side effect.
fuzz-limits: $(EXILC_BIN) fuzz-partner
	@EXILC_BIN=$(EXILC_BIN) FUZZ_ORACLE=$(FUZZ_ORACLE) python3 tools/fuzz/limits.py

# The era's gates as one command. They are deliberately outside
# `selfhost-verify`, which must stay deterministic input-for-input; each of these
# is deterministic per seed, which is a weaker property.
fuzz-gates: fuzz-partner-control fuzz-classes fuzz-limits fuzz-witness fuzz-budget-witness
	@echo "fuzz-gates: five green - the partner's rule, the comparator's classes, limits, planted-defect witness, budget witness; the partner the port of $(FUZZ_REF)"

fuzz: $(EXILC_BIN) fuzz-partner
	@EXILC_BIN=$(EXILC_BIN) FUZZ_ORACLE=$(FUZZ_ORACLE) python3 tools/fuzz/fuzz.py --seed $(FUZZ_SEED) -n $(FUZZ_N) $(FUZZ_FLAGS) --cc --shrink

# The witness, and the reason it is shaped this way: a run that
# finds nothing is indistinguishable from a run that did nothing, so the gate
# does NOT assert "no findings". It asserts that the fuzzer REDISCOVERS a defect
# deliberately planted in the port. A fuzzer that has never rediscovered a defect
# is not a fuzzer; it is a green light.
#
# E1: the seed is part of the gate. It selects a STREAM over the corpus the
# fuzzer harvests - every `.exl` under examples/ and tests/, a round's new
# fixtures included - so when the generator or that corpus changes the seed must
# be RE-HUNTED and re-pinned here. A failed hunt — no seed
# within budget rediscovers the plant — is itself a finding ABOUT THE GENERATOR,
# never grounds for widening the budget or weakening the plant.
FUZZ_WITNESS_SEED ?= 1
FUZZ_HUNT_SEEDS   ?= 12

# The one count the witness and the hunt both read: seed $(1)'s emitted-c
# findings through $(EXILC_BIN).  A seed witnesses the plant when the count with
# it is above the count without it.
fuzz_emitted_c = EXILC_BIN=$(EXILC_BIN) FUZZ_ORACLE=$(FUZZ_ORACLE) python3 tools/fuzz/fuzz.py --seed $(1) -n $(FUZZ_N) $(FUZZ_FLAGS) 2>&1 | grep -c 'F1:emitted-c'

# E1 made operational: the hunt is a TARGET, not a session activity, so the seed
# a future generator change re-pins is chosen by a recipe anyone can re-run and
# whose budget is printed. It reports every seed it tried, hit or miss — a hunt
# that showed only its winner would hide how thin the margin was.
fuzz-seed-hunt: $(EXILC_BIN) fuzz-partner
	@test -f tools/fuzz/plant.py || { echo "fuzz-seed-hunt: MISSING tools/fuzz/plant.py"; exit 1; }; \
	rm -f $(C_OUT)/hunt_base.txt; mkdir -p $(C_OUT); \
	for s in `seq 1 $(FUZZ_HUNT_SEEDS)`; do \
	  echo "$$s `$(call fuzz_emitted_c,$$s)`" >> $(C_OUT)/hunt_base.txt; \
	done; \
	test `wc -l < $(C_OUT)/hunt_base.txt` -eq $(FUZZ_HUNT_SEEDS) || { echo "fuzz-seed-hunt: the counts without the plant are incomplete"; exit 1; }; \
	python3 tools/fuzz/plant.py plant || exit 1; \
	$(MAKE) -s $(EXILC_BIN) >/dev/null 2>&1; \
	hits=""; \
	for s in `seq 1 $(FUZZ_HUNT_SEEDS)`; do \
	  base=`sed -n "s/^$$s //p" $(C_OUT)/hunt_base.txt`; got=`$(call fuzz_emitted_c,$$s)`; \
	  if [ "$$got" -gt "$$base" ]; then \
	    echo "  seed $$s: $$base without the plant, $$got with it - rediscovers the plant"; hits="$$hits $$s"; \
	  else echo "  seed $$s: $$base without the plant, $$got with it - misses"; fi; \
	done; \
	rm -f $(C_OUT)/hunt_base.txt; \
	python3 tools/fuzz/plant.py restore; \
	$(MAKE) -s $(EXILC_BIN) >/dev/null 2>&1; \
	if [ -z "$$hits" ]; then \
	  echo "fuzz-seed-hunt: NO seed in 1..$(FUZZ_HUNT_SEEDS) at n=$(FUZZ_N) rediscovers the plant."; \
	  echo "  Per E1 that is a finding ABOUT THE GENERATOR — diagnose it, do not widen the budget."; \
	  exit 1; fi; \
	echo "fuzz-seed-hunt: budget $(FUZZ_HUNT_SEEDS) seeds x $(FUZZ_N) inputs; hits:$$hits"; \
	echo "  pin FUZZ_WITNESS_SEED to the first of these."

# The budgets, witnessed. A class that has never fired is a green
# light, and F4 had never fired: its two early-return paths still handed back
# 4-tuples after a later round added a fifth field, so the first input to trip a
# budget would have taken the fuzzer down with it. That sat undetected precisely
# because nothing exercised the class.
#
# Both directions, with the numbers stated: a time budget below any real compile
# must produce F4; a memory cap below the compiler's own floor must produce F4;
# and at the SHIPPED budgets neither may fire.
FUZZ_TINY_BUDGET ?= 0.002
FUZZ_TINY_RSS    ?= 2
fuzz-budget-witness: $(EXILC_BIN) fuzz-partner
	@t=`EXILC_BIN=$(EXILC_BIN) FUZZ_ORACLE=$(FUZZ_ORACLE) python3 tools/fuzz/fuzz.py --seed 3 -n 20 --budget $(FUZZ_TINY_BUDGET) --quiet 2>&1 | grep -oE 'budget=[0-9]+' | tail -1`; \
	if [ "$$t" = "budget=0" ] || [ -z "$$t" ]; then \
	  echo "fuzz-budget-witness: the TIME budget did not fire at $(FUZZ_TINY_BUDGET)s — F4's timeout path is not reachable"; exit 1; fi; \
	m=`EXILC_BIN=$(EXILC_BIN) FUZZ_ORACLE=$(FUZZ_ORACLE) python3 tools/fuzz/fuzz.py --seed 3 -n 20 --rss $(FUZZ_TINY_RSS) --quiet 2>&1 | grep -oE 'budget=[0-9]+' | tail -1`; \
	if [ "$$m" = "budget=0" ] || [ -z "$$m" ]; then \
	  echo "fuzz-budget-witness: the MEMORY cap did not fire at $(FUZZ_TINY_RSS)MB — F4's rss path is not reachable"; exit 1; fi; \
	q=`EXILC_BIN=$(EXILC_BIN) FUZZ_ORACLE=$(FUZZ_ORACLE) python3 tools/fuzz/fuzz.py --seed 3 -n 40 --quiet 2>&1 | grep -oE 'budget=[0-9]+' | tail -1`; \
	if [ "$$q" != "budget=0" ]; then \
	  echo "fuzz-budget-witness: a budget fired at the SHIPPED limits ($$q) — the caps are too tight to distinguish a finding from the machine"; exit 1; fi; \
	echo "fuzz-budget-witness: clean (time $(FUZZ_TINY_BUDGET)s -> $$t, memory $(FUZZ_TINY_RSS)MB -> $$m, shipped limits -> $$q)"

fuzz-witness: $(EXILC_BIN) fuzz-partner
	@test -f tools/fuzz/plant.py || { echo "fuzz-witness: MISSING tools/fuzz/plant.py"; exit 1; }; \
	base=`$(call fuzz_emitted_c,$(FUZZ_WITNESS_SEED))`; \
	python3 tools/fuzz/plant.py plant || exit 1; \
	$(MAKE) -s $(EXILC_BIN) >/dev/null 2>&1; \
	printf 'fn main() { let mut i = 0; while i < 2 { println(i); i = i + 1; } }\n' > $(C_OUT)/canary.exl; \
	rm -f $(C_OUT)/canary.c; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/canary.c $(C_OUT)/canary.exl >/dev/null 2>&1; \
	if ! grep -q 'while ( ' $(C_OUT)/canary.c 2>/dev/null; then \
	  python3 tools/fuzz/plant.py restore; $(MAKE) -s $(EXILC_BIN) >/dev/null 2>&1; \
	  echo "fuzz-witness: THE PLANT DID NOT REACH THE ARTIFACT - the compiler under test does not carry the defect,"; \
	  echo "  so anything the run finds is a real finding and the witness would be green for the wrong reason."; \
	  echo "  (This floor exists because exactly that happened: a later round added a TWhile arm ABOVE gen_while,"; \
	  echo "   the replace-first plant moved into the defer-body emitter, and the string-existence guard was happy.)"; \
	  exit 1; fi; \
	got=`$(call fuzz_emitted_c,$(FUZZ_WITNESS_SEED))`; \
	python3 tools/fuzz/plant.py restore; \
	$(MAKE) -s $(EXILC_BIN) >/dev/null 2>&1; \
	if [ "$$got" -le "$$base" ]; then \
	  echo "fuzz-witness: seed $(FUZZ_WITNESS_SEED) produced $$got emitted-c findings WITH the plant and $$base without it."; \
	  echo "  The signature alone proves nothing: this stream already carries a REAL emitted-c divergence, so"; \
	  echo "  \`grep -q\` would pass with no plant at all. The witness asks for the DIFFERENCE the plant makes."; \
	  echo "  Per E1 a shortfall is a finding ABOUT THE GENERATOR - re-hunt the seed, do not widen the budget."; \
	  exit 1; fi; \
	echo "fuzz-witness: clean (seed $(FUZZ_WITNESS_SEED): $$base emitted-c findings without the plant, $$got with it - the difference is the plant, and the canary proved it reached the artifact)"

# ===== register #12 - a jump out of a `match` arm (B2 divergence) =====
#
# `return`, and - where the match is a value - `break` and `continue` too: the arm
# never finishes, so it owes no value, and the port lowers the jump into the
# switch. The FROZEN reference cannot, at two different barriers, and
# the codegen one names `defer` in a program that has none (`emit_simple_stmt`
# was written for defer bodies and the TMatch lowering routes arms through it).
# The seal era is built on this shape, so the port keeps it - which makes the
# gate mandatory rather than optional, per the same argument register #7 made: a
# divergence nothing measures is a divergence that rots.
#
# BOTH sides are pinned. The port must compile, emit a real `return` inside the
# switch, survive -Werror and RUN to the expected trace; the reference must still
# REFUSE it. If the frozen oracle ever accepted this, the register entry would be
# stale and this gate is what would say so. `arm_jumps` pins the value-position
# jumps the same way, and names one width: a statement after the jump is accepted
# without a diagnostic.
selfhost-armreturn: $(EXILC_BIN)
	@$(CAPTURE) check armreturn || exit 1; \
	test -f tests/armreturn/arm_returns.exl || { echo "selfhost-armreturn: MISSING tests/armreturn/arm_returns.exl"; exit 1; }; \
	test -s tests/armreturn/arm_returns.expected || { echo "selfhost-armreturn: MISSING/EMPTY expected"; exit 1; }; \
	if $(call captured_run,tests/armreturn/arm_returns.reference,/dev/null); then \
	  echo "selfhost-armreturn: the FROZEN reference now ACCEPTS this - register #12 is stale, re-measure it"; exit 1; fi; \
	rm -f $(C_OUT)/armret.c $(HOST_OUT)/armret $(C_OUT)/armret.out; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/armret.c tests/armreturn/arm_returns.exl >/dev/null 2>&1 \
	  || { echo "selfhost-armreturn: the port REJECTED \`return\` in a match arm - the seal era rests on this shape"; exit 1; }; \
	if [ ! -s $(C_OUT)/armret.c ]; then echo "selfhost-armreturn: EMPTY emitted C (floor)"; exit 1; fi; \
	n=`sed 's|//.*||' $(C_OUT)/armret.c | grep -c 'return 10;\|return 20;\|return 30;'`; \
	if [ "$$n" != "3" ]; then \
	  echo "selfhost-armreturn: expected 3 arm returns lowered into the switch, found $$n"; exit 1; fi; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/armret $(C_OUT)/armret.c $(SYS_HOST) \
	  || { echo "selfhost-armreturn: the emission is not clean C89 at -O2"; exit 1; }; \
	$(HOST_OUT)/armret > $(C_OUT)/armret.out 2>&1; \
	if ! diff -q tests/armreturn/arm_returns.expected $(C_OUT)/armret.out >/dev/null; then \
	  echo "selfhost-armreturn: an arm left by the wrong path:"; \
	  diff tests/armreturn/arm_returns.expected $(C_OUT)/armret.out | head -6; exit 1; fi; \
	test -f tests/armreturn/arm_jumps.exl || { echo "selfhost-armreturn: MISSING tests/armreturn/arm_jumps.exl"; exit 1; }; \
	test -s tests/armreturn/arm_jumps.expected || { echo "selfhost-armreturn: MISSING/EMPTY arm_jumps.expected"; exit 1; }; \
	if $(call captured_run,tests/armreturn/arm_jumps.reference,/dev/null); then \
	  echo "selfhost-armreturn: the FROZEN reference now ACCEPTS a jump out of a value arm - register #12 is stale, re-measure it"; exit 1; fi; \
	rm -f $(C_OUT)/armjmp.c $(HOST_OUT)/armjmp $(C_OUT)/armjmp.out; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/armjmp.c tests/armreturn/arm_jumps.exl >/dev/null 2>&1 \
	  || { echo "selfhost-armreturn: the port REJECTED a jump out of a value arm - \`break\`, \`continue\` and \`return\` leave it"; exit 1; }; \
	if [ ! -s $(C_OUT)/armjmp.c ]; then echo "selfhost-armreturn: EMPTY emitted C for arm_jumps (floor)"; exit 1; fi; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/armjmp $(C_OUT)/armjmp.c $(SYS_HOST) \
	  || { echo "selfhost-armreturn: the arm_jumps emission is not clean C89 at -O2"; exit 1; }; \
	$(HOST_OUT)/armjmp > $(C_OUT)/armjmp.out 2>&1; \
	if ! diff -q tests/armreturn/arm_jumps.expected $(C_OUT)/armjmp.out >/dev/null; then \
	  echo "selfhost-armreturn: a jump out of a value arm went the wrong way:"; \
	  diff tests/armreturn/arm_jumps.expected $(C_OUT)/armjmp.out | head -6; exit 1; fi; \
	echo "selfhost-armreturn: clean (3 arm returns lowered into the switch, -Werror clean, RUNS `tr '\n' '/' < $(C_OUT)/armret.out | sed 's|/$$||'`; break, continue and a let-position return out of a value arm RUN `tr '\n' '/' < $(C_OUT)/armjmp.out | sed 's|/$$||'`; the frozen reference still refuses both)"

# ===== register #200 - a view match is decided by the declaration its head reaches =====
#
# The reference keeps every view's bare name in one table: a one-segment head
# `X::Case` names a view whenever any view anywhere is called `X`, the scrutinee
# counts as the view's enum only when its type is the root path `X`, and the
# wrapped call `X(scrutinee)` resolves wherever the match stands.  The port walks
# the head through the scopes like any enum path, and runs the scrutinee through
# the view's own fn when the head reaches a view's enum and the scrutinee is not
# that enum at its whole path (the user's decision on #200).  Both sides of every
# fixture are pinned:
#   run_*     the reference refuses with exactly the line in .reference; the port
#             builds clean C89 at -O2 and its run prints .expected
#   refuse_*  both refuse: the reference with the line in .reference, the port
#             with the line in .expected and no C
# A fixture whose reference line moves is a divergence that changed: re-measure
# #200 before touching it.
.PHONY: selfhost-viewscope
VIEWSCOPE_FIXTURES := run_module_view_beside_root_generic_enum run_root_view_beside_module_enum_matched_bare \
                      run_module_view_called_then_matched run_module_view_value_through_param \
                      run_module_view_and_root_generic_enum_both_matched run_root_view_beside_module_generic_enum_matched_bare \
                      run_root_view_beside_module_fn_of_its_name refuse_module_enum_shadows_root_view_on_an_int \
                      refuse_module_view_head_on_a_root_enum_value
selfhost-viewscope: $(EXILC_BIN)
	@$(CAPTURE) check viewscope || exit 1; \
	nr=0; nf=0; fail=0; \
	for b in $(VIEWSCOPE_FIXTURES); do \
	  test -f tests/viewscope/$$b.exl || { echo "selfhost-viewscope: MISSING tests/viewscope/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/viewscope/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(VIEWSCOPE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-viewscope: $$b is not in VIEWSCOPE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(VIEWSCOPE_FIXTURES); do \
	  f=tests/viewscope/$$b.exl; exp=tests/viewscope/$$b.expected; ref=tests/viewscope/$$b.reference; \
	  test -s $$exp || { echo "selfhost-viewscope: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-viewscope: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f $(C_OUT)/vs_p.c $(C_OUT)/vs_p.err $(C_OUT)/vs_run.txt $(HOST_OUT)/vs_p; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/vs_p.c $$f >/dev/null 2>$(C_OUT)/vs_p.err \
	        || { echo "selfhost-viewscope: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/vs_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/vs_p.c || { echo "selfhost-viewscope: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/vs_p $(C_OUT)/vs_p.c $(SYS_HOST) \
	        || { echo "selfhost-viewscope: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/vs_p > $(C_OUT)/vs_run.txt 2>&1; \
	      cmp -s $(C_OUT)/vs_run.txt $$exp || { echo "selfhost-viewscope: $$b - OUTPUT"; diff $$exp $(C_OUT)/vs_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/vs_p.c $$f >/dev/null 2>$(C_OUT)/vs_p.err; \
	      test ! -f $(C_OUT)/vs_p.c || { echo "selfhost-viewscope: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/vs_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-viewscope: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-viewscope: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/vs_p.c $(C_OUT)/vs_p.err $(C_OUT)/vs_run.txt $(HOST_OUT)/vs_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-viewscope: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-viewscope: clean ($$nr run_ fixtures the reference refuses with its pinned line and the port builds and runs to its expected output, $$nf refuse_ fixtures both refuse, each with its pinned line)"

# ===== register #206 - a declared type is no instance =====
#
# The reference asks `Mono.is_instance_of` of a NAME: a root `Vec_q`, `Option_q`
# or `Range_q` is taken for the prelude's instance, and a hand-written `G_q`
# beside `G<T>` for `G`'s.  Where the shape does not fit it ends in an internal
# error or in C that does not build; where it fits it runs the type as the
# prelude's (or dispatches `G`'s method).  The port asks the record, as the user
# decided for #206: an instance carries the arguments it was made with, and a
# declared type carries none, so it is the user's own type - no `try`, `orelse`,
# range loop, indexing, container drop, skeleton method or literal's `..base` by
# its name.  Parity
# cannot hold, so both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line,
#               `cc-fails` and its C's first cc error (in the C locale, whose
#               quotes do not depend on the machine), or `runs` and its output
#   run_*       the port builds clean C89 at -O2 and its run prints .expected
#   refuse_*    the port refuses with the line in .expected and writes no C
# A fixture whose reference half moves is a divergence that changed: re-measure
# #206 before touching it.
.PHONY: selfhost-declaredtype
DECLAREDTYPE_FIXTURES := run_vec_q_dropped_by_its_fields run_hashmap_q_dropped_by_its_fields \
                         run_stringbuilder_q_dropped_by_its_fields run_hand_written_generic_calls_its_own_method \
                         refuse_try_on_option_q_shaped_like_option refuse_try_on_generic_option_q \
                         refuse_try_on_option_q_with_other_variants refuse_try_on_result_q \
                         refuse_orelse_on_option_q refuse_orelse_on_result_q refuse_orelse_on_result_q_with_other_variants \
                         refuse_for_over_range_q refuse_for_over_range_inclusive_q refuse_for_over_range_q_shaped_like_range \
                         refuse_index_into_vec_q refuse_index_into_slice_q refuse_skeleton_method_on_hand_written_generic \
                         refuse_trait_bound_met_by_a_name refuse_iterator_bound_met_by_a_name \
                         refuse_skeleton_pattern_on_hand_written_enum refuse_base_of_a_hand_written_instance_name
selfhost-declaredtype: $(EXILC_BIN)
	@$(CAPTURE) check declaredtype || exit 1; \
	nr=0; nf=0; rr=0; rc=0; rx=0; fail=0; \
	for b in $(DECLAREDTYPE_FIXTURES); do \
	  test -f tests/declaredtype/$$b.exl || { echo "selfhost-declaredtype: MISSING tests/declaredtype/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/declaredtype/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(DECLAREDTYPE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-declaredtype: $$b is not in DECLAREDTYPE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(DECLAREDTYPE_FIXTURES); do \
	  f=tests/declaredtype/$$b.exl; exp=tests/declaredtype/$$b.expected; ref=tests/declaredtype/$$b.reference; \
	  test -s $$exp || { echo "selfhost-declaredtype: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-declaredtype: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/dt_p.c $(C_OUT)/dt_p.err $(C_OUT)/dt_run.txt $(HOST_OUT)/dt_p; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; cc-fails) rc=$$((rc+1));; runs) rx=$$((rx+1));; esac; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/dt_p.c $$f >/dev/null 2>$(C_OUT)/dt_p.err \
	        || { echo "selfhost-declaredtype: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/dt_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/dt_p.c || { echo "selfhost-declaredtype: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/dt_p $(C_OUT)/dt_p.c $(SYS_HOST) \
	        || { echo "selfhost-declaredtype: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/dt_p > $(C_OUT)/dt_run.txt 2>&1; \
	      cmp -s $(C_OUT)/dt_run.txt $$exp || { echo "selfhost-declaredtype: $$b - OUTPUT"; diff $$exp $(C_OUT)/dt_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/dt_p.c $$f >/dev/null 2>$(C_OUT)/dt_p.err; \
	      test ! -f $(C_OUT)/dt_p.c || { echo "selfhost-declaredtype: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/dt_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-declaredtype: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-declaredtype: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/dt_p.c $(C_OUT)/dt_p.err $(C_OUT)/dt_run.txt $(HOST_OUT)/dt_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-declaredtype: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	if [ $$rr -lt 1 ] || [ $$rc -lt 1 ] || [ $$rx -lt 1 ]; then echo "selfhost-declaredtype: the reference refuses $$rr, fails cc on $$rc and runs $$rx - each verdict needs one"; exit 1; fi; \
	echo "selfhost-declaredtype: clean ($$nr run_ fixtures the port builds and runs to its expected output, $$nf refuse_ fixtures it refuses with its pinned line; the reference refuses $$rr, writes C cc refuses for $$rc and runs $$rx as the name's, each pinned)"

# ===== register #409 - an assignment's target and a name read are what the name names in the scope =====
#
# The reference resolves an assignment's target by its flat extern tables: a
# path's last segment, or a bare name, is an extern var of that C name wherever
# it is declared, before any constant or fn is asked. The port resolves it as
# its scope does, as the user decided for #409: a path names the item of the
# module the deepest prefix of the scope finds - an extern var only when that
# module declares it - and a bare name is its scope's constant, rune, alias or
# fn first and an extern by its C name last. A read is resolved the same way (a
# path read passing a fn, as the reference's walk does), where the reference asks
# its flat extern consts first and lets a path fall on any module's extern of
# the C name. Parity cannot hold, so both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first line, or the md5
#               of its C and `runs` and its output, or `cc-fails` and cc's first
#               error, linked with the fixture's stub
#   run_*       the target or the read names what the reference's does: the port
#               writes the reference's C byte for byte, and where it runs, its
#               output
#   div_*       the reference writes C to or reads the extern of the C name; the
#               port refuses with the line in .expected and writes no C
#   split_*     both refuse, the port with the line in .expected, the reference
#               with its own
#   other_*     both write C and each reads another item: the port's C is not
#               the reference's, it runs with the fixture's stub to .expected,
#               and that is not the reference's run
.PHONY: selfhost-assigntarget
ASSIGNTARGET_FIXTURES := div_bare_name_in_a_child_of_the_module_with_the_constant \
                         div_bare_name_in_the_module_of_its_extern_const_beside_another_modules_extern_var \
                         div_bare_name_of_a_modules_own_constant_beside_an_extern_var \
                         div_bare_name_of_a_modules_own_fn_beside_an_extern_var \
                         div_nested_path_to_an_extern_const_beside_another_modules_extern_var \
                         div_path_into_a_module_whose_name_extends_the_externs \
                         div_path_into_no_module_beside_an_extern_var \
                         div_path_into_raw_beside_a_raw_nested_in_raw2 \
                         div_path_into_the_parent_of_the_externs_module \
                         div_path_naming_nothing_beside_an_extern_var \
                         div_path_to_a_modules_constant_beside_an_extern_var \
                         div_path_to_a_modules_fn_beside_an_extern_var \
                         div_path_to_a_modules_private_constant_beside_an_extern_var \
                         div_path_to_an_extern_const_beside_another_modules_extern_var \
                         div_path_to_another_modules_constant_beside_an_extern_var \
                         div_read_path_naming_nothing_beside_an_extern_var \
                         div_read_path_to_a_modules_fn_beside_an_extern_var \
                         other_read_bare_name_of_a_modules_constant_beside_an_extern_const \
                         other_read_bare_name_of_a_root_constant_beside_an_extern_const \
                         other_read_condition_of_a_modules_constant_beside_an_extern_const \
                         other_read_path_to_a_nearer_modules_extern_past_an_outer_constant \
                         run_assign_in_the_module_of_its_extern_var_by_a_bare_name_runs_the_place_first \
                         run_assign_through_a_pointer_an_extern_var_holds_runs_the_pointer_first \
                         run_bare_name_beside_an_extern_const_declared_after \
                         run_bare_name_beside_an_extern_const_declared_before \
                         run_bare_name_in_the_module_of_its_extern_beside_a_root_constant \
                         run_bare_name_in_the_module_of_its_extern_beside_a_root_fn \
                         run_bare_name_naming_nothing_in_scope \
                         run_compound_assign_through_a_path_and_a_bare_name_to_extern_vars \
                         run_nested_path_naming_the_extern_var_itself \
                         run_path_beside_a_local_named_like_its_module \
                         run_path_from_a_child_to_a_root_module \
                         run_path_naming_the_extern_var_itself \
                         run_path_to_one_of_two_extern_vars_of_the_c_name \
                         run_plain_assign_at_an_extern_var_index_the_value_changes_runs_the_index_first \
                         run_plain_assign_of_a_literal_over_an_extern_var_a_part_reads_reads_the_old_one \
                         run_plain_assign_to_what_an_extern_var_holds_by_value_holds_nothing \
                         run_plain_assign_whose_place_calls_beside_a_literal_of_an_extern_var_reads_what_the_call_left \
                         run_read_bare_name_naming_only_an_extern_const \
                         run_read_path_naming_the_extern_its_module_declares \
                         run_read_unit_variant_no_module_holds_as_a_value \
                         run_relative_path_from_its_parent_module \
                         split_bare_name_in_the_module_of_its_extern_var_beside_another_declared_first \
                         split_bare_name_of_a_modules_own_constant_beside_an_extern_const \
                         split_bare_name_of_a_root_constant_beside_an_extern_const \
                         split_bare_name_of_a_root_constant_beside_an_extern_var_array \
                         split_bare_name_of_a_root_fn_beside_an_extern_const \
                         split_path_assigned_stops_at_a_nearer_fn_before_an_outer_constant \
                         split_path_holds_the_value_to_the_extern_it_names \
                         split_path_naming_nothing_beside_an_extern_const \
                         split_path_to_a_modules_constant_beside_an_extern_const \
                         split_path_to_a_modules_constant_beside_an_extern_var_array \
                         split_path_to_a_modules_fn_beside_an_extern_const \
                         split_read_address_of_a_modules_fn_beside_an_extern_var \
                         split_read_argument_of_a_root_constant_beside_an_extern_const \
                         split_read_bare_name_of_a_modules_constant_beside_an_extern_const \
                         split_read_call_of_a_modules_fn_beside_an_extern_fn_pointer \
                         split_read_index_of_a_modules_constant_beside_an_extern_const \
                         split_read_method_of_a_modules_constant_beside_an_extern_const \
                         split_read_operand_of_a_modules_own_extern_beside_another_modules \
                         split_read_path_naming_nothing_beside_an_extern_var \
                         split_read_path_to_a_nearer_modules_extern_past_an_outer_constant
selfhost-assigntarget: $(EXILC_BIN)
	@$(CAPTURE) check assigntarget || exit 1; \
	nr=0; nd=0; ns=0; no=0; fail=0; \
	for b in $(ASSIGNTARGET_FIXTURES); do \
	  test -f tests/assigntarget/$$b.exl || { echo "selfhost-assigntarget: MISSING tests/assigntarget/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/assigntarget/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(ASSIGNTARGET_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-assigntarget: $$b is not in ASSIGNTARGET_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(ASSIGNTARGET_FIXTURES); do \
	  f=tests/assigntarget/$$b.exl; exp=tests/assigntarget/$$b.expected; ref=tests/assigntarget/$$b.reference; stub=tests/assigntarget/$${b}_stub.c; \
	  test -s $$exp || { echo "selfhost-assigntarget: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-assigntarget: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/at_p.c $(C_OUT)/at_p.err $(C_OUT)/at_run.txt $(HOST_OUT)/at_p; \
	  rv=`head -1 $$ref`; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      test "$$rv" = runs || test "$$rv" = cc-fails || { echo "selfhost-assigntarget: $$b - a run_ row the reference writes no C for: $$rv"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/at_p.c $$f >/dev/null 2>$(C_OUT)/at_p.err \
	        || { echo "selfhost-assigntarget: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/at_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/at_p.c || { echo "selfhost-assigntarget: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/at_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-assigntarget: $$b - the port's C is not the reference's"; fail=1; continue; }; \
	      tail -n +3 $$ref | cmp -s - $$exp || { echo "selfhost-assigntarget: $$b - .expected is not the reference's run"; fail=1; continue; }; \
	      if [ "$$rv" = runs ]; then \
	        sl=""; test -f $$stub && sl=$$stub; \
	        cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/at_p $(C_OUT)/at_p.c $(SYS_HOST) $$sl \
	          || { echo "selfhost-assigntarget: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	        $(HOST_OUT)/at_p > $(C_OUT)/at_run.txt 2>&1; \
	        cmp -s $(C_OUT)/at_run.txt $$exp || { echo "selfhost-assigntarget: $$b - OUTPUT"; diff $$exp $(C_OUT)/at_run.txt | head -4; fail=1; }; \
	      fi; \
	      ;; \
	    div_*|split_*) \
	      case "$$b" in div_*) nd=$$((nd+1)); test "$$rv" = runs || test "$$rv" = cc-fails || { echo "selfhost-assigntarget: $$b - a div_ row the reference writes no C for: $$rv"; fail=1; continue; };; \
	                    *) ns=$$((ns+1)); test "$$rv" = refuses || { echo "selfhost-assigntarget: $$b - a split_ row the reference does not refuse: $$rv"; fail=1; continue; };; esac; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/at_p.c $$f >/dev/null 2>$(C_OUT)/at_p.err; \
	      test ! -f $(C_OUT)/at_p.c || { echo "selfhost-assigntarget: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/at_p.err`; want=`cat $$exp`; \
	      test "$$want" != "`sed -n 2p $$ref`" || { echo "selfhost-assigntarget: $$b - .expected is the reference's line: no divergence"; fail=1; continue; }; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-assigntarget: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    other_*) \
	      no=$$((no+1)); \
	      test "$$rv" = runs || { echo "selfhost-assigntarget: $$b - an other_ row the reference does not run: $$rv"; fail=1; continue; }; \
	      test -n "`tail -n +3 $$ref`" || { echo "selfhost-assigntarget: $$b - an other_ row whose reference prints nothing: its run would go unheld"; fail=1; continue; }; \
	      if tail -n +3 $$ref | cmp -s - $$exp; then echo "selfhost-assigntarget: $$b - .expected is the reference's run: no divergence"; fail=1; continue; fi; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/at_p.c $$f >/dev/null 2>$(C_OUT)/at_p.err \
	        || { echo "selfhost-assigntarget: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/at_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/at_p.c || { echo "selfhost-assigntarget: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/at_p.c | cut -c1-32`" != "`sed -n 2p $$ref`" || { echo "selfhost-assigntarget: $$b - the port's C is the reference's: no divergence"; fail=1; continue; }; \
	      sl=""; test -f $$stub && sl=$$stub; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/at_p $(C_OUT)/at_p.c $(SYS_HOST) $$sl \
	        || { echo "selfhost-assigntarget: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/at_p > $(C_OUT)/at_run.txt 2>&1; \
	      cmp -s $(C_OUT)/at_run.txt $$exp || { echo "selfhost-assigntarget: $$b - OUTPUT"; diff $$exp $(C_OUT)/at_run.txt | head -4; fail=1; }; \
	      ;; \
	    *) echo "selfhost-assigntarget: $$b has no class prefix (run_, div_, split_ or other_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/at_p.c $(C_OUT)/at_p.err $(C_OUT)/at_run.txt $(HOST_OUT)/at_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nd -lt 1 ] || [ $$ns -lt 1 ] || [ $$no -lt 1 ]; then echo "selfhost-assigntarget: $$nr run_, $$nd div_, $$ns split_ and $$no other_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-assigntarget: clean ($$nr run_ fixtures whose target or read names what the reference's does, the port's C the reference's byte for byte and its run the reference's; $$nd div_ fixtures the reference writes to or reads the extern of the C name and the port refuses by what its scope names - a constant, a fn, an extern const, nothing; $$ns split_ fixtures both refuse, each in its own line; $$no other_ fixtures both write C, the port reading its scope's item and the reference the extern of the C name, their runs apart)"

# ===== registers #124 / #266 - a pointer into memory a device touches =====
#
# `*chip P` points into memory declared `extern var NAME: T chip reads` (or
# `writes`). Its pointee is any type the scope names - a builtin, a struct, an
# enum, an alias, a module's struct, an array, a pointer - the cell holding it
# the volatile one - a type parameter - and the chip is
# a node of the type walk, of inference, of every name a type is mangled into and
# of the walks that keep an instance it names declared,
# so a chip pointer stands wherever a type is written: a parameter, a return, a
# field, a tuple's member, an array's element, a fn pointer's and a lambda's
# parameter, an Option, a generic fn's or struct's parameter. A struct's field is
# read and written through it, and `&` of a place in chip memory is a chip
# pointer - what a plain pointer held there points at is ordinary memory. Three
# laundering doors stay closed: a plain pointer parameter, a method's `self`
# and `==`, which hands `eq` both operands' addresses. The reference has no
# `chip`, so both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line
#   run_*       the port builds clean C89 at -O2 -Werror with the fixture's
#               `NAME_stub.c` - the board's memory - and its run prints .expected
#   refuse_*    the port refuses with the line in .expected and writes no C
.PHONY: selfhost-chipptr
CHIPPTR_FIXTURES := refuse_address_of_a_deref_of_a_chip_scalar_pointer_into_a_plain_pointer \
                    refuse_address_of_a_deref_of_a_chip_struct_pointer_into_a_plain_pointer \
                    refuse_address_of_a_element_of_a_chip_array_into_a_plain_pointer \
                    refuse_address_of_a_element_of_a_deref_of_a_chip_array_pointer_into_a_plain_pointer \
                    refuse_address_of_a_element_of_an_element_of_a_chip_array_into_a_plain_pointer \
                    refuse_address_of_a_field_of_a_chip_arrays_element_into_a_plain_pointer \
                    refuse_address_of_a_field_of_a_deref_of_a_chip_pointer_into_a_plain_pointer \
                    refuse_address_of_a_field_of_a_whole_chip_variable_into_a_plain_pointer \
                    refuse_address_of_a_field_through_a_chip_pointer_held_in_a_struct_into_a_plain_pointer \
                    refuse_address_of_a_field_through_a_chip_pointer_into_a_plain_pointer \
                    refuse_method_on_a_chip_arrays_element refuse_method_on_a_deref_of_a_chip_pointer \
                    refuse_method_on_a_field_through_a_chip_pointer refuse_method_on_a_whole_chip_variable \
                    run_address_of_a_deref_of_a_chip_scalar_pointer_into_a_chip_pointer \
                    run_address_of_a_deref_of_a_chip_struct_pointer_into_a_chip_pointer \
                    run_address_of_a_element_of_a_chip_array_into_a_chip_pointer \
                    run_address_of_a_element_of_a_deref_of_a_chip_array_pointer_into_a_chip_pointer \
                    run_address_of_a_element_of_an_element_of_a_chip_array_into_a_chip_pointer \
                    run_address_of_a_field_of_a_chip_arrays_element_into_a_chip_pointer \
                    run_address_of_a_field_of_a_deref_of_a_chip_pointer_into_a_chip_pointer \
                    run_address_of_a_field_of_a_whole_chip_variable_into_a_chip_pointer \
                    run_address_of_a_field_through_a_chip_pointer_held_in_a_struct_into_a_chip_pointer \
                    run_address_of_a_field_through_a_chip_pointer_into_a_chip_pointer \
                    run_by_value_self_on_chip_memory run_field_of_a_whole_chip_variable_written \
                    run_generic_fn_over_a_chip_pointee_inferred_from_its_argument run_generic_fn_over_a_tuple_holding_a_chip_pointer \
                    refuse_chip_struct_pointer_given_to_a_plain_struct_pointer \
                    refuse_method_called_through_a_chip_pointer run_address_of_a_whole_chip_struct \
                    run_alias_pointee_parameter run_array_of_chip_pointers run_array_pointee_parameter \
                    run_enum_pointee_parameter run_fn_pointer_taking_a_chip_enum_pointer \
                    run_fn_pointer_taking_a_chip_pointer run_generic_fn_over_a_chip_pointee_never_called \
                    run_generic_fn_over_chip_pointees_of_two_widths run_generic_struct_holding_a_chip_pointer \
                    run_lambda_taking_a_chip_pointer run_module_struct_pointee_parameter \
                    run_option_of_a_chip_pointer run_struct_field_holding_a_chip_struct_pointer \
                    run_struct_field_written_through_a_chip_pointer \
                    run_struct_read_through_a_chip_pointer_parameter run_tuple_holding_a_chip_pointer \
                    refuse_address_behind_a_plain_pointer_read_from_chip_memory_into_a_chip_pointer \
                    refuse_enum_equality_in_chip_memory refuse_equality_of_a_field_through_a_chip_pointer \
                    refuse_equality_of_a_whole_chip_variable_and_a_local \
                    refuse_equality_of_a_whole_chip_variable_with_itself refuse_equality_of_two_chip_elements \
                    refuse_equality_through_a_chip_pointer \
                    refuse_equality_through_a_chip_pointer_stored_in_chip_memory \
                    refuse_equality_without_eq_of_a_whole_chip_variable \
                    refuse_field_read_through_a_whole_chip_variable_holding_a_pointer \
                    refuse_field_written_through_a_whole_chip_variable_holding_a_pointer \
                    refuse_index_address_behind_a_plain_pointer_stored_in_chip_memory_into_a_chip_pointer \
                    refuse_inequality_of_a_chip_element_and_a_local \
                    refuse_inequality_through_two_chip_pointers \
                    refuse_local_equal_to_a_chip_element_on_the_right \
                    refuse_local_equal_to_a_generic_struct_in_chip_memory_on_the_right \
                    refuse_method_through_a_chip_pointer_stored_in_chip_memory \
                    run_address_behind_a_plain_pointer_element_of_a_chip_array_is_plain \
                    run_address_of_a_whole_chip_variable_holding_a_pointer \
                    run_chip_pointer_to_a_chip_pointer_as_a_field run_chip_pointer_to_a_chip_pointer_as_a_let \
                    run_chip_pointer_to_a_chip_pointer_as_a_parameter \
                    run_chip_pointer_to_a_chip_pointer_as_a_tuple run_chip_pointer_to_a_const_pointer \
                    run_chip_pointer_to_a_fn_pointer run_chip_pointer_to_a_pointer_as_a_field \
                    run_chip_pointer_to_a_pointer_as_a_let run_chip_pointer_to_a_pointer_as_a_parameter \
                    run_chip_pointer_to_a_pointer_as_a_tuple run_chip_pointer_to_a_str \
                    run_equality_behind_plain_pointers_stored_in_chip_memory \
                    run_equality_of_a_value_read_out_of_chip_memory \
                    run_field_address_behind_a_plain_pointer_stored_in_a_chip_array_is_plain \
                    run_field_address_through_a_chip_pointer_stored_in_chip_memory_is_chip \
                    run_field_read_behind_a_plain_pointer_stored_in_a_chip_array \
                    run_index_address_behind_a_plain_pointer_stored_in_chip_memory_is_plain \
                    run_method_on_the_deref_of_a_plain_pointer_stored_in_chip_memory \
                    run_method_through_a_plain_pointer_field_of_a_chip_struct \
                    run_method_through_a_plain_pointer_field_of_a_whole_chip_variable \
                    run_method_through_a_plain_pointer_field_read_through_a_chip_pointer \
                    run_method_through_a_plain_pointer_stored_in_a_chip_array \
                    run_method_through_the_pointer_a_chip_pointer_to_a_pointer_points_at \
                    refuse_generic_struct_array_in_chip_memory run_alias_to_a_builtin_in_chip_memory \
                    run_array_of_a_generic_named_only_behind_a_chip_pointer \
                    run_generic_enum_named_only_behind_a_chip_pointer \
                    run_generic_struct_named_only_behind_a_chip_pointer \
                    run_generic_struct_named_only_behind_a_chip_pointer_field \
                    run_generic_struct_named_only_behind_a_chip_pointer_in_a_let \
                    run_generic_struct_named_only_behind_a_chip_pointer_result \
                    run_generic_struct_named_only_behind_a_chip_pointer_to_a_chip_pointer \
                    run_generic_struct_reached_through_a_program_struct_in_chip_memory \
                    run_nested_generic_named_only_behind_a_chip_pointer \
                    run_option_named_only_behind_a_chip_pointer run_own_pointer_cell_as_a_parameter \
                    run_own_pointer_cell_in_a_let run_own_pointer_cell_in_a_tuple \
                    refuse_alias_cycle_in_chip_memory refuse_generic_behind_a_chip_pointer_in_chip_memory \
                    run_prelude_allocator_named_only_behind_a_chip_pointer \
                    run_prelude_arena_named_only_behind_a_chip_pointer \
                    run_prelude_string_builder_named_only_behind_a_chip_pointer \
                    run_prelude_string_named_only_behind_a_chip_pointer \
                    run_prelude_allocator_read_through_a_chip_pointer_in_a_field \
                    run_prelude_allocator_read_through_a_chip_pointer_in_a_variant \
                    run_prelude_allocator_read_through_a_chip_pointer_in_an_option \
                    run_prelude_arena_read_through_a_chip_pointer_in_a_field \
                    run_prelude_arena_read_through_a_chip_pointer_in_a_variant \
                    run_prelude_arena_read_through_a_chip_pointer_in_an_option \
                    run_prelude_string_builder_read_through_a_chip_pointer_in_a_field \
                    run_prelude_string_builder_read_through_a_chip_pointer_in_a_variant \
                    run_prelude_string_builder_read_through_a_chip_pointer_in_an_option \
                    run_prelude_string_read_through_a_chip_pointer_in_a_field \
                    run_prelude_string_read_through_a_chip_pointer_in_a_variant \
                    run_prelude_string_read_through_a_chip_pointer_in_an_option \
                    run_prelude_allocator_behind_a_chip_pointer_in_an_unused_parameter \
                    run_prelude_arena_behind_a_chip_pointer_in_an_unused_parameter \
                    run_prelude_string_behind_a_chip_pointer_in_an_unused_parameter \
                    run_prelude_string_builder_behind_a_chip_pointer_in_an_unused_parameter \
                    run_generic_enum_behind_a_chip_pointer_in_a_field \
                    run_generic_enum_behind_a_chip_pointer_in_an_option_field \
                    run_generic_enum_matched_through_a_chip_pointer_in_a_variant \
                    run_chip_pointer_to_c_void
selfhost-chipptr: $(EXILC_BIN)
	@$(CAPTURE) check chipptr || exit 1; \
	nr=0; nf=0; fail=0; \
	for b in $(CHIPPTR_FIXTURES); do \
	  test -f tests/chipptr/$$b.exl || { echo "selfhost-chipptr: MISSING tests/chipptr/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/chipptr/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(CHIPPTR_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-chipptr: $$b is not in CHIPPTR_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(CHIPPTR_FIXTURES); do \
	  f=tests/chipptr/$$b.exl; exp=tests/chipptr/$$b.expected; ref=tests/chipptr/$$b.reference; \
	  stub=""; [ -f tests/chipptr/$${b}_stub.c ] && stub=tests/chipptr/$${b}_stub.c; \
	  test -s $$exp || { echo "selfhost-chipptr: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-chipptr: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  test "`head -1 $$ref`" = refuses || { echo "selfhost-chipptr: $$b - the reference no longer refuses it: `head -1 $$ref` - re-measure #124 and #266"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/cp_p.c $(C_OUT)/cp_p.err $(C_OUT)/cp_run.txt $(HOST_OUT)/cp_p; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/cp_p.c $$f >/dev/null 2>$(C_OUT)/cp_p.err \
	        || { echo "selfhost-chipptr: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/cp_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/cp_p.c || { echo "selfhost-chipptr: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/cp_p $(C_OUT)/cp_p.c $$stub $(SYS_HOST) \
	        || { echo "selfhost-chipptr: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/cp_p > $(C_OUT)/cp_run.txt 2>&1; \
	      cmp -s $(C_OUT)/cp_run.txt $$exp || { echo "selfhost-chipptr: $$b - OUTPUT"; diff $$exp $(C_OUT)/cp_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/cp_p.c $$f >/dev/null 2>$(C_OUT)/cp_p.err; \
	      test ! -f $(C_OUT)/cp_p.c || { echo "selfhost-chipptr: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/cp_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-chipptr: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-chipptr: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/cp_p.c $(C_OUT)/cp_p.err $(C_OUT)/cp_run.txt $(HOST_OUT)/cp_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-chipptr: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-chipptr: clean ($$nr run_ fixtures the port builds with the board's memory and runs to its expected output, $$nf refuse_ fixtures it refuses with its pinned line; the reference refuses all $$((nr+nf)), each pinned)"

# K4's capture of the reference's `--perf-report` (the user's decision of
# 2026-11-25): each program of tests/perfreport is one rule of the cost model,
# and its capture in tests/golden/perfreport the reference's report in both
# forms - the floor of the port's flag, which K5 ports. Until then no port runs
# here: the gate holds the captures, present, fresh and each holding the report
# in both forms and the lines its fixture names (`// expect:` is the end of a
# line of the human report past `Totals:`, `// order:` such ends in their order,
# `// absent:` in none of them).
# Named, not globbed: a deleted fixture is MISSING, an unlisted one unwalked.
PERFREPORT_FIXTURES := array_passed_by_value \
                       closure_call_in_a_loop \
                       div32_in_a_match_arm \
                       div32_in_a_match_guard \
                       div32_of_two_literals \
                       div32_outside_a_loop \
                       div_of_u32 \
                       enum_passed_by_value \
                       fn_pointer_local_called \
                       fn_pointer_parameter_called \
                       generic_with_three_instances \
                       hashmap_with_capacity_of_one \
                       hot_fn_beside_a_cold_fn \
                       indirect_call_in_a_for_in_a_match_arm \
                       indirect_call_in_a_loop \
                       indirect_call_outside_a_loop \
                       method_named_by_its_type \
                       mod32_in_a_for \
                       mod32_outside_a_loop \
                       mod_of_u16 \
                       module_fn_named_by_its_module \
                       module_with_capacity_in_a_loop \
                       mul32_in_a_defer \
                       mul32_in_a_for \
                       mul32_in_a_generic_instance \
                       mul32_in_a_match_arm \
                       mul32_in_a_nested_loop \
                       mul32_in_a_while_body \
                       mul32_in_a_while_condition \
                       mul32_in_an_else \
                       mul32_in_an_if \
                       mul32_of_a_literal_and_a_variable \
                       mul32_of_a_negated_literal \
                       mul32_of_cast_literals \
                       mul32_of_two_literals \
                       mul32_of_two_literals_in_a_loop \
                       mul32_outside_a_loop \
                       mul_of_i16 \
                       mul_of_u16 \
                       mul_of_u32 \
                       mul_of_u8_and_i8 \
                       nested_products_outer_first \
                       no_cost_site \
                       pointer_to_a_struct_passed \
                       struct_copied_in_a_loop \
                       struct_passed_by_value \
                       struct_passed_through_an_indirect_call \
                       struct_receiver_by_value \
                       struct_returned_by_value \
                       struct_returned_in_a_let_else_body \
                       struct_returned_in_a_loop \
                       suite_folds_at_o2_on_literal_times_literal_only \
                       suite_hot_flag_on_i32_modulo_anywhere \
                       suite_i32_mul_div_mod_are_soft_call_sites \
                       suite_in_loop_on_a_site_in_a_while_body \
                       suite_json_report_carries_its_envelope \
                       suite_no_cap_on_vec_with_capacity_below_8 \
                       suite_skeleton_grouping_collapses_instances \
                       tuple_passed_by_value \
                       two_fns_of_one_size \
                       type_with_capacity_of_a_short_name \
                       with_capacity_not_a_literal \
                       with_capacity_of_eight \
                       with_capacity_of_seven \
                       with_capacity_of_zero \
                       with_capacity_of_zero_in_a_loop
.PHONY: selfhost-perf-capture
selfhost-perf-capture:
	@$(CAPTURE) check perfreport || exit 1; \
	n=0; fail=0; mkdir -p $(C_OUT); \
	test -s tools/perfreport_expect.py || { echo "selfhost-perf-capture: MISSING tools/perfreport_expect.py"; exit 1; }; \
	for b in $(PERFREPORT_FIXTURES); do \
	  test -f tests/perfreport/$$b.exl || { echo "selfhost-perf-capture: MISSING tests/perfreport/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/perfreport/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(PERFREPORT_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-perf-capture: $$b is not in PERFREPORT_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(PERFREPORT_FIXTURES); do \
	  ref=tests/golden/perfreport/$$b.reference; \
	  test -s $$ref || { echo "selfhost-perf-capture: MISSING/EMPTY $$ref - the reference's report would go unheld"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  why=`python3 tools/perfreport_expect.py tests/perfreport/$$b.exl $$ref 2>&1` \
	    || { echo "selfhost-perf-capture: $$b - the capture does not hold what the fixture names:"; echo "$$why" | sed 's/^/  /'; fail=1; }; \
	done; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-perf-capture: no fixture - the cost model would go unheld"; exit 1; fi; \
	echo "selfhost-perf-capture: clean ($$n fixtures, each capture the reference's cost report in both forms holding the lines its fixture names; the port's --perf-report is K5's)"

# K4's capture of the reference's `--annotate` (the user's decision of
# 2026-11-25): each program of tests/annotate is one rule of where the
# reference writes `/* FILE:LINE:COL */` - each statement a block emits, each
# kind of fn, the statements a `for` is lowered to in each form - and its
# capture beside it the status, the md5 of the annotated C and its marker lines
# in their order, written from the fixture's relative path so it reads the
# same in any tree. The port's flag is K5's; until then no port runs here: the
# gate holds the captures, present, fresh, each holding the markers its fixture
# names in their order (`// expect:`), none it says are absent (`// absent:`),
# and as many at a position as it counts (`// count:`).
# Named, not globbed: a deleted fixture is MISSING, an unlisted one unwalked.
ANNOTATE_FIXTURES := array_of_structs_freed_element_by_element \
                     assign_deref_marked_at_its_star \
                     assign_field_marked_at_its_dot \
                     assign_index_marked_at_its_bracket \
                     assign_marked_at_its_target \
                     break_and_continue_marked_at_their_keywords \
                     call_statement_marked_at_its_name \
                     closure_marked_at_its_bar \
                     defer_marked_where_written \
                     derived_fn_marked_at_its_struct \
                     drop_at_scope_exit_marked_at_its_binding \
                     drop_glue_marked_at_its_struct \
                     else_if_has_no_marker_of_its_own \
                     extern_fn_has_no_marker \
                     file_module_fn_marked_at_its_file \
                     fn_marked_at_its_name \
                     fn_parameter_freed_at_each_exit_at_the_fn \
                     for_bound_needing_a_temporary_marked_at_the_for \
                     for_over_a_range_marked_at_its_keyword \
                     for_over_a_range_value_marked_at_its_keyword \
                     for_over_an_inclusive_range_marked_at_its_keyword \
                     for_over_an_inclusive_range_value_marked_at_its_keyword \
                     for_over_an_iterator_marked_at_its_keyword \
                     generic_instances_each_marked_at_the_generic \
                     hashmap_of_owning_values_freed_through_its_glue \
                     hoisted_enum_marked_before_its_statement \
                     hoisted_in_an_if_value_branch_unmarked \
                     hoisted_slice_marked_before_its_statement \
                     if_marked_at_its_condition \
                     lambda_marked_at_its_bar \
                     let_else_body_nested_blocks_marked \
                     let_else_in_a_loop_marks_its_break \
                     let_else_marks_its_else_body \
                     let_marked_at_its_name \
                     let_tuple_marked_at_its_let \
                     loop_marked_at_its_keyword \
                     match_statement_marked_at_its_keyword \
                     match_value_marked_at_its_let \
                     method_call_statement_marked_at_its_dot \
                     method_marked_at_its_name \
                     module_fn_marked_at_its_name \
                     nested_field_freed_at_its_binding \
                     nothing_in_a_match_arm_is_marked \
                     old_value_freed_before_an_assignment \
                     orelse_marked_at_its_let \
                     own_pointer_to_a_struct_freed_through_its_glue \
                     prelude_fn_marked_prelude \
                     return_marked_at_its_keyword \
                     return_of_a_struct_marked_once \
                     tail_expression_marked_at_its_value \
                     trait_method_marked_at_its_name \
                     try_marked_at_its_let \
                     vec_of_structs_freed_through_its_glue \
                     view_marked_at_its_name \
                     view_parameter_freed_at_each_exit_at_the_view \
                     while_condition_needing_a_temporary_marked_at_the_condition \
                     while_marked_at_its_condition \
                     with_marked_at_its_keyword
.PHONY: selfhost-annotate-capture
selfhost-annotate-capture:
	@$(CAPTURE) check annotate || exit 1; \
	n=0; fail=0; \
	test -s tools/annotate_expect.py || { echo "selfhost-annotate-capture: MISSING tools/annotate_expect.py"; exit 1; }; \
	for b in $(ANNOTATE_FIXTURES); do \
	  test -f tests/annotate/$$b.exl || { echo "selfhost-annotate-capture: MISSING tests/annotate/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/annotate/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(ANNOTATE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-annotate-capture: $$b is not in ANNOTATE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(ANNOTATE_FIXTURES); do \
	  ref=tests/annotate/$$b.reference; \
	  test -s $$ref || { echo "selfhost-annotate-capture: MISSING/EMPTY $$ref - its markers would go unheld"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  why=`python3 tools/annotate_expect.py tests/annotate/$$b.exl $$ref 2>&1` \
	    || { echo "selfhost-annotate-capture: $$b - the capture does not hold what the fixture names:"; echo "$$why" | sed 's/^/  /'; fail=1; }; \
	done; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-annotate-capture: no fixture - the markers would go unheld"; exit 1; fi; \
	echo "selfhost-annotate-capture: clean ($$n fixtures, each capture - of the reference's annotated C, or answered by hand - holding the markers its fixture names in their order)"

# The port's --annotate (K5, the user's decision of 2026-11-25): the reference's
# bytes. Each fixture of tests/annotate is compiled by the port with the flag from
# its relative path, and its status, the md5 of its annotated C and its marker
# lines are its capture byte for byte; the annotated C less its markers is the C
# the port writes without the flag. The captures of the programs that build a
# `String` are answered by hand, their markers written in the fixture: the text
# carries the bytes its buffer was taken with, and the reference's did not (#531).
.PHONY: selfhost-annotate
selfhost-annotate: $(EXILC_BIN) selfhost-annotate-capture
	@n=0; fail=0; mkdir -p $(C_OUT); \
	for b in $(ANNOTATE_FIXTURES); do \
	  f=tests/annotate/$$b.exl; ref=tests/annotate/$$b.reference; \
	  test -f $$f || { echo "selfhost-annotate: MISSING $$f"; exit 1; }; \
	  test -s $$ref || { echo "selfhost-annotate: MISSING/EMPTY $$ref - the port's markers would go unheld"; fail=1; continue; }; \
	  rm -f $(C_OUT)/ann_a.c $(C_OUT)/ann_p.c $(C_OUT)/ann_ans $(C_OUT)/ann_strip; \
	  $(EXILC_BIN) --target c --annotate --c-out $(C_OUT)/ann_a.c $$f >/dev/null 2>&1; echo "exit $$?" > $(C_OUT)/ann_ans; \
	  if [ -s $(C_OUT)/ann_a.c ]; then echo "c `md5sum < $(C_OUT)/ann_a.c | cut -c1-32`" >> $(C_OUT)/ann_ans; else echo "c none" >> $(C_OUT)/ann_ans; fi; \
	  grep -E '^ */[*] .+:[0-9]+:[0-9]+ [*]/$$' $(C_OUT)/ann_a.c >> $(C_OUT)/ann_ans 2>/dev/null || true; \
	  if ! cmp -s $(C_OUT)/ann_ans $$ref; then \
	    echo "selfhost-annotate: $$b - the port's annotated C is not its capture's:"; diff $$ref $(C_OUT)/ann_ans | head -6 | sed 's/^/  /'; fail=1; continue; \
	  fi; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/ann_p.c $$f >/dev/null 2>&1; \
	  grep -vE '^ */[*] .+:[0-9]+:[0-9]+ [*]/$$' $(C_OUT)/ann_a.c > $(C_OUT)/ann_strip || true; \
	  if ! cmp -s $(C_OUT)/ann_strip $(C_OUT)/ann_p.c; then echo "selfhost-annotate: $$b - the annotated C less its markers is not the plain C"; fail=1; continue; fi; \
	  n=$$((n+1)); \
	done; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-annotate: no fixture - the markers would go unheld"; exit 1; fi; \
	echo "selfhost-annotate: clean ($$n fixtures, the port's annotated C its capture's byte for byte - the reference's, or an answer by hand where a String is built - and less its markers the port's plain C)"

# The compiler's own source under --annotate (K5): the port's annotated C of
# src/exilc.exl less its markers is its plain C, and every marker names a line
# of the file it points into - the largest program there is, in every statement
# form the compiler is written in. Where the markers stand is held to the
# reference's by the captures of `selfhost-annotate`.
.PHONY: selfhost-annotate-self
selfhost-annotate-self: $(EXILC_BIN)
	@rm -f $(C_OUT)/annself_a.c $(C_OUT)/annself_p.c $(C_OUT)/annself_strip.c $(C_OUT)/annself_marks $(C_OUT)/annself_lens; \
	$(EXILC_BIN) --target c --annotate --c-out $(C_OUT)/annself_a.c src/exilc.exl >/dev/null 2>&1 \
	  || { echo "selfhost-annotate-self: the port failed on src/exilc.exl under --annotate (exit $$?)"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/annself_p.c src/exilc.exl >/dev/null 2>&1 \
	  || { echo "selfhost-annotate-self: the port failed on src/exilc.exl without the flag (exit $$?)"; exit 1; }; \
	if [ ! -s $(C_OUT)/annself_a.c ] || [ ! -s $(C_OUT)/annself_p.c ]; then echo "selfhost-annotate-self: EMPTY C (floor)"; exit 1; fi; \
	grep -E '^ */[*] .+:[0-9]+:[0-9]+ [*]/$$' $(C_OUT)/annself_a.c | sed -E 's|^ */[*] (.+):([0-9]+):[0-9]+ [*]/$$|\1 \2|' > $(C_OUT)/annself_marks; \
	n=`wc -l < $(C_OUT)/annself_marks`; \
	if [ $$n -lt 1 ]; then echo "selfhost-annotate-self: the annotated C holds no marker - the flag was not read"; exit 1; fi; \
	grep -vE '^ */[*] .+:[0-9]+:[0-9]+ [*]/$$' $(C_OUT)/annself_a.c > $(C_OUT)/annself_strip.c || true; \
	if ! cmp -s $(C_OUT)/annself_strip.c $(C_OUT)/annself_p.c; then \
	  echo "selfhost-annotate-self: DRIFT - the annotated C of src/exilc.exl less its markers is not its plain C"; \
	  diff $(C_OUT)/annself_p.c $(C_OUT)/annself_strip.c | head -10; exit 1; fi; \
	for f in src/*.exl; do echo "$$f `wc -l < $$f`"; done > $(C_OUT)/annself_lens; \
	off=`awk 'FNR == NR { len[$$1] = $$2; next } $$1 != "<prelude>" && (!($$1 in len) || $$2 < 1 || $$2 > len[$$1]) { print; exit }' $(C_OUT)/annself_lens $(C_OUT)/annself_marks`; \
	if [ -n "$$off" ]; then echo "selfhost-annotate-self: a marker points outside its file: $$off"; exit 1; fi; \
	echo "selfhost-annotate-self: clean (src/exilc.exl under --annotate: $$n markers, each on a line of the file it names, and less them the plain C, `wc -l < $(C_OUT)/annself_p.c` lines)"

# The port's command line beside the reference's (K5): each fixture of tests/cli
# names one on its `// args:` line, `$F` the fixture itself. A `same_` fixture is
# answered as the reference answers it; a `div_` fixture by the port's own answer
# pinned in its `.expected`, which its capture must differ from - `--help` is the
# port's text on stdout with status 0, where the reference prints its usage line
# on stderr with status 1. tools/help_flags.py holds --help to the parser both
# ways: a flag the parser takes with no line, or a line for a flag it does not.
CLI_FIXTURES := div_help_alone div_help_short div_help_beside_a_file div_help_before_a_file \
                div_help_twice div_help_before_a_bad_flag div_help_after_annotate div_no_input \
                div_o_without_its_value div_c_out_without_its_value div_link_without_its_value \
                div_target_without_its_value div_profile_without_its_value \
                same_help_after_a_bad_flag same_help_after_double_dash same_help_as_the_targets_value \
                same_unknown_flag same_unknown_target same_unknown_profile \
                same_two_input_files same_missing_input_file same_two_emit_flags same_one_emit_flag_twice div_no_target
.PHONY: selfhost-cli
selfhost-cli: $(EXILC_BIN)
	@$(CAPTURE) check cli || exit 1; \
	n=0; dv=0; fail=0; mkdir -p $(C_OUT); \
	test -s tools/cli_answer.sh || { echo "selfhost-cli: MISSING tools/cli_answer.sh"; exit 1; }; \
	test -s tools/help_flags.py || { echo "selfhost-cli: MISSING tools/help_flags.py"; exit 1; }; \
	for b in $(CLI_FIXTURES); do \
	  test -f tests/cli/$$b.exl || { echo "selfhost-cli: MISSING tests/cli/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/cli/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(CLI_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-cli: $$b is not in CLI_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(CLI_FIXTURES); do \
	  f=tests/cli/$$b.exl; ref=tests/cli/$$b.reference; \
	  test -s $$ref || { echo "selfhost-cli: MISSING/EMPTY $$ref - the reference's side would go unheld"; fail=1; continue; }; \
	  case $$b in \
	    div_*) want=tests/cli/$$b.expected; \
	      test -s $$want || { echo "selfhost-cli: MISSING/EMPTY $$want - a divergence row compares the port with its own answer"; fail=1; continue; }; \
	      if cmp -s $$want $$ref; then echo "selfhost-cli: $$b - the reference's answer is the port's; a divergence row with no divergence pins nothing"; fail=1; continue; fi; \
	      dv=$$((dv+1));; \
	    same_*) want=$$ref;; \
	    *) echo "selfhost-cli: $$b is neither div_ nor same_"; fail=1; continue;; \
	  esac; \
	  rm -f $(C_OUT)/cli_ans; \
	  sh tools/cli_answer.sh $(EXILC_BIN) $$f > $(C_OUT)/cli_ans; \
	  if ! cmp -s $(C_OUT)/cli_ans $$want; then \
	    echo "selfhost-cli: $$b - the port's answer is not the one pinned:"; diff $$want $(C_OUT)/cli_ans | head -8 | sed 's/^/  /'; fail=1; continue; \
	  fi; \
	  n=$$((n+1)); \
	done; \
	why=`python3 tools/help_flags.py src/exilc.exl $(EXILC_BIN) 2>&1` \
	  || { echo "selfhost-cli: --help and the parser disagree:"; echo "$$why" | sed 's/^/  /'; fail=1; }; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-cli: no fixture - the command line would go unheld"; exit 1; fi; \
	echo "selfhost-cli: clean ($$n fixtures, $$dv of them the port's own answer beside the reference's; $$why)"

# A library root (`--lib <name>=<dir>`): each fixture of tests/libroot names its
# command line on its `// args:` line - `$F` the fixture, `$R` the roots under
# tests/libroot/roots, `$T` the answer's directory - and its answer, written by
# hand, stands in its `.expected`: the status, stdout and stderr, and the run of
# the binary it built (tools/libroot_answer.sh). A `guard_` fixture gives no
# `--lib` and holds what a program without one keeps. An `emit_` fixture's
# answer is a dump: what the compiler emitted, read by the review.
LIBROOT_FIXTURES := c_target_names_the_c_file_to_link_with c_target_with_no_c_file_in_the_root_names_none \
                    emit_ast_reads_the_root emit_typed_ir_reads_the_root guard_a_local_std_without_the_flag \
                    guard_a_subdirectory_std_without_the_flag \
                    refuse_a_module_in_the_root_and_under_the_importing_directory \
                    refuse_a_module_only_under_the_importing_directory_once_the_root_is_named \
                    refuse_a_module_the_root_does_not_have refuse_a_program_module_with_the_name_of_a_root_module \
                    refuse_lib_dir_taken_from_the_input_file refuse_lib_naming_a_root_sys refuse_lib_naming_a_root_twice \
                    refuse_lib_whose_dir_does_not_open refuse_lib_whose_dir_holds_an_equals_sign \
                    refuse_lib_whose_dir_is_a_file refuse_lib_whose_dir_is_longer_than_a_path_may_be \
                    refuse_lib_whose_name_is_not_an_identifier refuse_lib_with_an_empty_dir \
                    refuse_lib_without_an_equals_sign refuse_lib_without_its_value refuse_the_root_as_a_module \
                    refuse_the_root_as_a_wildcard_module refuse_the_root_re_exported_by_a_wildcard \
                    refuse_two_roots_with_a_module_of_the_same_name \
                    run_a_c_file_beside_a_module_of_the_program_is_not_linked \
                    run_a_c_file_given_by_link_too_is_linked_once run_a_c_file_of_a_module_of_the_second_root \
                    run_a_c_module_reached_by_use_and_by_a_re_export_is_linked_once \
                    run_a_mod_exl_module_with_the_c_file_beside_it \
                    run_a_module_beside_the_root_whose_path_begins_as_the_roots_does_not_link_its_c_file \
                    run_a_module_in_a_subdirectory_reaches_the_root run_a_module_of_the_root \
                    run_a_module_that_re_exports_a_root_module_by_a_wildcard run_a_module_with_its_c_file_beside_it \
                    run_a_nested_module_of_the_root \
                    run_a_root_module_re_exported_by_a_wildcard_in_the_entry_links_its_c_file \
                    run_an_input_file_in_a_root_does_not_link_its_c_file \
                    run_the_sibling_form_in_the_root_and_the_rooted_use_meet run_two_roots \
                    run_two_roots_given_by_long_paths
.PHONY: selfhost-libroot
selfhost-libroot: $(EXILC_BIN)
	@n=0; fail=0; mkdir -p $(C_OUT); \
	test -s tools/libroot_answer.sh || { echo "selfhost-libroot: MISSING tools/libroot_answer.sh"; exit 1; }; \
	for b in $(LIBROOT_FIXTURES); do \
	  test -f tests/libroot/$$b.exl || { echo "selfhost-libroot: MISSING tests/libroot/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/libroot/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(LIBROOT_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-libroot: $$b is not in LIBROOT_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(LIBROOT_FIXTURES); do \
	  want=tests/libroot/$$b.expected; \
	  test -s $$want || { echo "selfhost-libroot: MISSING/EMPTY $$want - the fixture's answer would go unheld"; fail=1; continue; }; \
	  : > $(C_OUT)/libroot_ans; \
	  sh tools/libroot_answer.sh $(EXILC_BIN) tests/libroot/$$b.exl > $(C_OUT)/libroot_ans; \
	  if ! cmp -s $(C_OUT)/libroot_ans $$want; then \
	    echo "selfhost-libroot: $$b - the port's answer is not the one written:"; diff $$want $(C_OUT)/libroot_ans | head -8 | sed 's/^/  /'; fail=1; continue; \
	  fi; \
	  n=$$((n+1)); \
	done; \
	if ls tests/libroot/*.c >/dev/null 2>&1; then \
	  echo "selfhost-libroot: a fixture's C was written beside it (`ls tests/libroot/*.c | head -1`) - each fixture gives --c-out \$$T/o.c"; fail=1; fi; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-libroot: no fixture - the library root would go unheld"; exit 1; fi; \
	echo "selfhost-libroot: clean ($$n fixtures)"

# The standard library (lib/std): each fixture of tests/std is a program built
# against the library (`--lib std=lib/std`) and run by the command on its
# `// run:` line - `$P` the binary, `$T` the answer's directory - and its
# answer, written by hand, stands in its `.expected`: the build's status and
# its stderr, then the run's status, stdout and stderr (tools/std_answer.sh).
# A row for each service of the library and for each failure of it that a
# command line can bring about - with tools/std_shim.c preloaded for the
# interrupted and short writes and reads and for a path the program may not
# open or examine; a module of the library no fixture uses is refused.
STD_FIXTURES := bytes_a_view_inside_larger_bytes_looks_only_at_its_own \
                bytes_find_gives_where_a_needle_first_stands bytes_leave_nothing_allocated \
                bytes_lines_leave_their_newlines_out bytes_starts_ends_and_after_look_at_either_end \
                bytes_to_int_of_what_spells_no_int_is_none \
                bytes_to_int_reads_decimal_and_hexadecimal \
                bytes_to_str_writes_into_the_arena_and_no_further \
                bytes_trim_drops_blanks_at_both_ends \
                bytes_unescape_in_an_arena_too_small_is_no_room \
                bytes_unescape_of_an_unknown_escape_is_bad_escape bytes_unescape_reads_its_escapes \
                file_kind_follows_a_link file_kind_of_a_link_to_itself_is_an_error \
                file_kind_of_what_is_not_there_is_missing file_kind_refused_is_denied \
                file_kind_tells_a_file_a_directory_and_what_is_neither \
                file_read_error_borrows_a_path_in_an_arena_of_the_caller \
                file_read_error_by_a_return_borrows_a_path_in_an_arena_of_the_function \
                file_read_error_by_a_return_borrows_a_path_the_function_releases \
                file_read_error_by_a_try_borrows_a_path_in_an_arena_of_the_function \
                file_read_error_by_a_try_borrows_a_path_the_function_releases \
                file_read_gives_every_byte_a_nul_among_them \
                file_read_interrupted_and_cut_short_is_whole \
                file_read_of_a_directory_is_is_dir_and_leaves_nothing_allocated \
                file_read_of_an_empty_file_is_empty_and_leaves_nothing_allocated \
                file_read_of_what_is_not_there_is_missing \
                file_read_past_one_read_s_room_is_whole_and_leaves_nothing_allocated \
                file_read_refused_is_denied file_read_that_fails_is_an_error_and_closes \
                file_read_through_a_file_is_not_dir file_read_with_no_descriptor_left_is_an_error \
                path_clean_drops_dots_and_doubled_slashes \
                path_fills_an_arena_to_its_last_byte_and_no_further \
                path_join_puts_one_slash_between path_last_is_what_follows_the_last_slash \
                path_leaves_nothing_allocated path_parent_is_all_before_the_last_part \
                path_relative_is_the_way_from_base \
                path_relative_with_no_way_from_the_base_is_an_error \
                path_stem_and_ext_split_the_last_part_at_its_dot \
                proc_args_in_an_arena_too_small_is_no_room proc_args_leave_nothing_allocated \
                proc_args_leave_the_program_name_out proc_args_past_what_the_compiler_s_seam_keeps \
                proc_args_read_interrupted_and_cut_short_are_whole proc_args_release_what_they_read \
                proc_args_with_a_read_that_fails_is_an_error_and_closes \
                proc_args_with_no_descriptor_left_is_an_error proc_args_with_none_is_empty \
                proc_cwd_in_an_arena_too_small_is_no_room proc_cwd_is_the_working_directory \
                proc_cwd_longer_than_a_path_may_be proc_cwd_removed_is_missing \
                proc_env_tells_unset_from_empty proc_exit_ends_with_its_code \
                proc_exit_writes_out_what_print_holds proc_exit_zero \
                term_err_bytes_gives_the_count_written term_err_bytes_with_stderr_closed_is_closed \
                term_err_with_stderr_closed_is_lost_and_the_program_goes_on \
                term_err_with_stdout_closed_and_text_held_still_writes \
                term_err_writes_its_text_as_it_is term_out_bytes_gives_the_count_written \
                term_out_bytes_leaves_nothing_allocated \
                term_out_bytes_past_a_file_size_limit_is_an_error \
                term_out_bytes_to_a_full_device_keeps_the_code \
                term_out_bytes_to_a_pipe_nobody_reads_is_closed \
                term_out_bytes_with_stdout_closed_is_closed \
                term_writes_come_out_in_the_order_written \
                term_writes_interrupted_and_cut_short_come_out_whole
.PHONY: selfhost-std
selfhost-std: $(EXILC_BIN)
	@n=0; fail=0; mkdir -p $(C_OUT); \
	test -s tools/std_answer.sh || { echo "selfhost-std: MISSING tools/std_answer.sh"; exit 1; }; \
	test -s tools/std_shim.c || { echo "selfhost-std: MISSING tools/std_shim.c - the rows of interrupted and short writes and reads would not build"; exit 1; }; \
	for b in $(STD_FIXTURES); do \
	  test -f tests/std/$$b.exl || { echo "selfhost-std: MISSING tests/std/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/std/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(STD_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-std: $$b is not in STD_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for f in lib/std/*.exl; do \
	  m=`basename $$f .exl`; \
	  grep -q "^use std::$$m;" tests/std/*.exl || { echo "selfhost-std: no fixture uses lib/std/$$m.exl - the module would go unheld"; fail=1; }; \
	done; \
	for b in $(STD_FIXTURES); do \
	  want=tests/std/$$b.expected; \
	  test -s $$want || { echo "selfhost-std: MISSING/EMPTY $$want - the fixture's answer would go unheld"; fail=1; continue; }; \
	  : > $(C_OUT)/std_ans; \
	  sh tools/std_answer.sh $(EXILC_BIN) tests/std/$$b.exl > $(C_OUT)/std_ans; \
	  if ! cmp -s $(C_OUT)/std_ans $$want; then \
	    echo "selfhost-std: $$b - the port's answer is not the one written:"; diff $$want $(C_OUT)/std_ans | head -8 | sed 's/^/  /'; fail=1; continue; \
	  fi; \
	  n=$$((n+1)); \
	done; \
	if ls tests/std/*.c >/dev/null 2>&1; then \
	  echo "selfhost-std: a fixture's C was written beside it (`ls tests/std/*.c | head -1`) - each build gives --c-out \$$T/o.c"; fail=1; fi; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-std: no fixture - the library would go unheld"; exit 1; fi; \
	echo "selfhost-std: clean ($$n fixtures)"

# The OCaml reference's own test suite moved here before the reference left the
# tree: each of its cases is a fixture of tests/suite in the shape its helper
# had - the whole C (c_), an error line (refuse_), text the C holds or lacks
# (expect_), the warnings (lint_), a dump (emit_) - the program as the suite
# holds it and its trailer after it, a case with modules in tests/suite/multi.
# The reference's answer on each is captured (tools/suite_answer.sh, sets suite
# and suite-multi); here the port answers each through the same script. A case
# whose answer is not the reference's stands in one of two lists: PINNED, a
# decided divergence held at the port's own answer, or OWED, a refusal the port
# lacks, held RED until the round of its entry takes it off - the tag asks for
# OWED empty. The capture keys name every fixture.
.PHONY: selfhost-suite
selfhost-suite: $(EXILC_BIN)
	@$(CAPTURE) check suite suite-multi || exit 1; \
	for f in tools/suite_gate.py tools/suite_answer.sh tools/suite_expect.py tests/suite/PINNED tests/suite/OWED; do \
	  test -s $$f || { echo "selfhost-suite: MISSING $$f"; exit 1; }; \
	done; \
	python3 tools/suite_gate.py $(EXILC_BIN)

# ===== registers #358 / #359 - an enum's instance the reference cannot finish =====
#
# A generic enum's instance held in an array, or inside another generic enum's
# payload - an Option's too - named first by a struct's field or an enum's
# payload. The reference leaves the array's element type unresolved and refuses
# a match on it (`got E2<u16>`), meets the inner instance missing from its index
# and stops in a line, or declares its payload after the type holding it and
# writes C cc refuses. The port fills every such instance as it fills the others
# and runs each program, a deliberate divergence as the user decided for K3.
# Both halves of every fixture are pinned:
#   .reference  the reference's verdict, `refuses` and its first error line or
#               `cc-fails` and its C's first cc error - never `runs`
#   run_*       the port builds clean C89 at -O2 and its run prints .expected
# Named, not globbed: a deleted fixture is MISSING, an unlisted one unwalked.
ENUMINST_FIXTURES := run_generic_enum_array_in_a_field_matched run_generic_enum_array_in_a_payload_matched \
                     run_generic_enum_array_with_an_instance_payload_in_a_field_matched \
                     run_generic_enum_in_a_generic_enums_payload_in_a_variant_matched \
                     run_generic_enum_in_a_generic_struct_in_a_generic_enum_matched \
                     run_generic_enum_in_another_generic_enums_payload_matched \
                     run_generic_enum_with_an_instance_payload_in_another_generic_enums_payload_matched \
                     run_option_in_a_generic_enums_payload_matched \
                     run_option_in_a_generic_enums_payload_never_built \
                     run_option_in_a_generic_struct_in_a_generic_enum_matched \
                     run_option_of_a_generic_enum_in_a_generic_enums_payload_matched \
                     run_option_of_a_generic_enum_in_a_generic_enums_payload_never_built \
                     run_generic_enum_pointer_array_in_a_field_matched
.PHONY: selfhost-enuminst
selfhost-enuminst: $(EXILC_BIN)
	@$(CAPTURE) check enuminst || exit 1; \
	n=0; nrf=0; ncc=0; fail=0; \
	for b in $(ENUMINST_FIXTURES); do \
	  test -f tests/enuminst/$$b.exl || { echo "selfhost-enuminst: MISSING tests/enuminst/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/enuminst/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(ENUMINST_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-enuminst: $$b is not in ENUMINST_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(ENUMINST_FIXTURES); do \
	  f=tests/enuminst/$$b.exl; exp=tests/enuminst/$$b.expected; ref=tests/enuminst/$$b.reference; \
	  test -s $$exp || { echo "selfhost-enuminst: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-enuminst: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  case "`head -1 $$ref`" in \
	    refuses) nrf=$$((nrf+1));; \
	    cc-fails) ncc=$$((ncc+1));; \
	    *) echo "selfhost-enuminst: $$b - the reference's verdict is `head -1 $$ref` - re-measure #358 and #359"; fail=1; continue;; \
	  esac; \
	  rm -f $(C_OUT)/ei_p.c $(C_OUT)/ei_p.err $(C_OUT)/ei_run.txt $(HOST_OUT)/ei_p; \
	  case "$$b" in \
	    run_*) \
	      n=$$((n+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ei_p.c $$f >/dev/null 2>$(C_OUT)/ei_p.err \
	        || { echo "selfhost-enuminst: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ei_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/ei_p.c || { echo "selfhost-enuminst: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ei_p $(C_OUT)/ei_p.c $(SYS_HOST) \
	        || { echo "selfhost-enuminst: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/ei_p > $(C_OUT)/ei_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ei_run.txt $$exp || { echo "selfhost-enuminst: $$b - OUTPUT"; diff $$exp $(C_OUT)/ei_run.txt | head -4; fail=1; }; \
	      ;; \
	    *) echo "selfhost-enuminst: $$b has no class prefix (run_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/ei_p.c $(C_OUT)/ei_p.err $(C_OUT)/ei_run.txt $(HOST_OUT)/ei_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-enuminst: no run_ fixture - the class would go unwatched"; exit 1; fi; \
	echo "selfhost-enuminst: clean ($$n run_ fixtures the port builds clean C89 at -O2 and runs to its expected output; the reference refuses $$nrf of them and writes C cc refuses for $$ncc, each pinned)"

# ===== registers #217 / #218 - a declared type's name =====
#
# Two decisions of the user's, one family: a root struct, enum or alias may not
# take a prelude type's name (#217, #226), and an instance may not be made at a
# path a declared type already names (#218).  The reference lets the user's declaration
# shadow the prelude's, so its desugars and drop meet the user's type at the
# prelude's path, and it merges an instance into the declared type of its name -
# it runs some of these, ends others in its prelude or an internal error, and
# writes C cc refuses for others.  The port refuses the declaration (#217) and
# the instance where it is made (#218), each with a line naming both types.
# Parity cannot hold, so both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line,
#               `cc-fails` and its C's first cc error (in the C locale), or
#               `runs` and its output
#   run_*       the port builds clean C89 at -O2 and its run prints .expected
#   refuse_*    the port refuses with the line in .expected and writes no C
# A `NAME_stub.c` beside a fixture is linked on both sides.  A fixture whose
# reference half moves is a divergence that changed: re-measure #217 / #218.
# A name holding `__` is refused before either check (#171): the rows written
# for a struct named like a lifted closure and like a module instance pin that.
.PHONY: selfhost-typename
TYPENAME_FIXTURES := refuse_cycle_at_a_path_a_prelude_struct_and_a_user_enum_share \
                      refuse_cycle_through_user_allocator_reported_at_prelude_arena \
                      refuse_enum_named_allocator_is_the_struct_where_matched \
                      refuse_enum_named_string_holding_a_string refuse_prelude_breaks_on_shadowed_arity \
                      refuse_prelude_breaks_on_shadowed_variant refuse_prelude_module_reads_shadowed_field \
                      refuse_shadow_enum_over_generic_struct refuse_shadow_kind_enum_over_struct \
                      refuse_shadow_struct_over_generic_struct refuse_named_string_in_enum_named_allocator \
                      refuse_named_string_in_enum_named_vec refuse_instance_field_pulls_allocator \
                      refuse_prelude_intact_on_unused_name refuse_prelude_name_collision \
                      refuse_prelude_name_enum_as_a_phantom_enum_argument \
                      refuse_prelude_name_enum_as_a_struct_argument \
                      refuse_prelude_name_enum_as_an_option_argument \
                      refuse_prelude_name_enum_behind_a_const_pointer \
                      refuse_prelude_name_enum_behind_a_pointer \
                      refuse_prelude_name_enum_behind_an_owning_pointer refuse_prelude_name_enum_in_a_tuple \
                      refuse_prelude_name_enum_in_a_vec_built_by_a_generic_fn \
                      refuse_prelude_name_enum_in_an_array refuse_prelude_name_enum_let_built_and_matched \
                      refuse_prelude_name_enum_matched_unbound refuse_prelude_name_enum_through_a_generic_fn \
                      refuse_prelude_name_seed_order refuse_prelude_name_string \
                      refuse_prelude_name_struct_range_holds_arena \
                      refuse_prelude_name_top_string_beside_module_string \
                      refuse_prelude_name_user_string_named_in_signature refuse_prelude_named_and_built \
                      refuse_prelude_named_field_dep refuse_shadow_kind_silent \
                      refuse_prelude_name_struct_named_like_an_instance \
                      refuse_enum_named_result_through_orelse refuse_struct_named_range_iterated \
                      refuse_enum_named_option_unused refuse_struct_named_option \
                      refuse_struct_named_map_unused refuse_struct_named_slot refuse_struct_named_vec_iter \
                      refuse_generic_struct_named_vec refuse_two_prelude_names_first_reported \
                      refuse_struct_named_slice refuse_enum_named_filter refuse_struct_named_take \
                      refuse_enum_named_enumerate refuse_struct_named_hashmap_iter run_module_struct_named_vec \
                      run_module_struct_named_stringbuilder_dropped run_module_enum_named_option_beside_try \
                      run_trait_named_iterator refuse_alias_named_like_a_prelude_type \
                      refuse_option_i32_beside_a_real_option_i32 \
                      refuse_option_i32_beside_option_int_through_try refuse_option_i32_minted_with_no_match \
                      refuse_option_i32_minted_in_a_body refuse_option_i32_minted_by_a_generic_fn \
                      refuse_enum_g_i32_in_other_order_beside_g_i32 \
                      refuse_module_enum_g_i32_beside_module_g_i32 refuse_struct_vec_i32_beside_vec_i32 \
                      refuse_struct_range_i32_beside_a_range_value refuse_struct_g_i32_beside_a_g_literal \
                      refuse_struct_slice_u8_beside_a_byte_view refuse_enum_result_i32_str_beside_result \
                      refuse_generic_skeleton_at_an_instance_path refuse_two_collisions_first_made_reported \
                      run_option_i32_declared_only run_option_i32_built_and_matched \
                      run_struct_vec_i32_with_no_vec_i32 run_enum_g_i32_beside_an_unused_generic_g \
                      run_struct_slice_u8_with_no_byte_view run_struct_vec_u8_beside_a_string \
                      run_alias_option_i32_beside_option_i32 refuse_struct_named_like_a_lifted_closure \
                      refuse_struct_slice_u8_beside_a_closure_named_struct run_module_named_like_an_instance \
                      refuse_prelude_name_before_a_keyword_parameter \
                      refuse_prelude_name_before_a_later_extern_outside_raw \
                      refuse_enum_named_like_an_option_of_an_option refuse_enum_named_like_three_nested_options \
                      refuse_struct_named_like_an_option_of_a_pointer_to_an_instance \
                      refuse_struct_named_like_an_option_of_a_tuple_holding_an_instance \
                      refuse_struct_named_like_an_option_of_an_array_of_an_instance \
                      refuse_struct_named_like_a_generic_of_itself refuse_module_struct_named_like_a_module_generic_of_itself \
                      refuse_struct_named_like_a_result_of_an_instance refuse_struct_named_like_a_generic_of_an_option \
                      refuse_enum_named_like_an_option_of_a_generic \
                      refuse_aliases_named_like_prelude_types_the_program_never_writes \
                      refuse_alias_named_like_a_prelude_enum refuse_alias_named_result \
                      refuse_alias_named_range_beside_a_for refuse_generic_alias_named_like_a_prelude_type \
                      refuse_alias_named_string_of_str refuse_pub_alias_named_option_of_a_vec \
                      refuse_alias_prelude_name_before_a_later_builtin_alias \
                      refuse_alias_prelude_name_before_a_later_extern_outside_raw \
                      refuse_alias_prelude_name_before_a_later_prelude_struct \
                      refuse_prelude_struct_before_a_later_prelude_alias \
                      refuse_alias_prelude_name_before_a_main_in_a_module \
                      refuse_alias_prelude_name_before_a_later_error_in_the_body \
                      run_module_alias_named_like_a_prelude_type run_alias_named_like_a_prelude_trait \
                      refuse_prelude_struct_after_a_main_in_a_module
selfhost-typename: $(EXILC_BIN)
	@$(CAPTURE) check typename || exit 1; \
	nr=0; nf=0; rr=0; rc=0; rx=0; fail=0; \
	for b in $(TYPENAME_FIXTURES); do \
	  test -f tests/typename/$$b.exl || { echo "selfhost-typename: MISSING tests/typename/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/typename/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(TYPENAME_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-typename: $$b is not in TYPENAME_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(TYPENAME_FIXTURES); do \
	  f=tests/typename/$$b.exl; exp=tests/typename/$$b.expected; ref=tests/typename/$$b.reference; \
	  stub=""; [ -f tests/typename/$${b}_stub.c ] && stub=tests/typename/$${b}_stub.c; \
	  test -s $$exp || { echo "selfhost-typename: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-typename: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/tn_p.c $(C_OUT)/tn_p.err $(C_OUT)/tn_run.txt $(HOST_OUT)/tn_p; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; cc-fails) rc=$$((rc+1));; runs) rx=$$((rx+1));; esac; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/tn_p.c $$f >/dev/null 2>$(C_OUT)/tn_p.err \
	        || { echo "selfhost-typename: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/tn_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/tn_p.c || { echo "selfhost-typename: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/tn_p $(C_OUT)/tn_p.c $$stub $(SYS_HOST) \
	        || { echo "selfhost-typename: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/tn_p > $(C_OUT)/tn_run.txt 2>&1; \
	      cmp -s $(C_OUT)/tn_run.txt $$exp || { echo "selfhost-typename: $$b - OUTPUT"; diff $$exp $(C_OUT)/tn_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/tn_p.c $$f >/dev/null 2>$(C_OUT)/tn_p.err; \
	      test ! -f $(C_OUT)/tn_p.c || { echo "selfhost-typename: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/tn_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-typename: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-typename: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/tn_p.c $(C_OUT)/tn_p.err $(C_OUT)/tn_run.txt $(HOST_OUT)/tn_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-typename: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	if [ $$rr -lt 1 ] || [ $$rc -lt 1 ] || [ $$rx -lt 1 ]; then echo "selfhost-typename: the reference refuses $$rr, fails cc on $$rc and runs $$rx - each verdict needs one"; exit 1; fi; \
	echo "selfhost-typename: clean ($$nr run_ fixtures the port builds and runs to its expected output, $$nf refuse_ fixtures it refuses with its pinned line; the reference refuses $$rr, writes C cc refuses for $$rc and runs $$rx, each pinned)"

# ===== register #220 - a name C reserves, where the reference does not check it =====
#
# The user's decision: a name that reaches the C as written may not be a C
# keyword.  The reference checks a local, a parameter and a root function's
# name; it does not check a pattern's binding, a struct's or a struct variant's
# field, or an extern function's, constant's or variable's name, and writes C
# that cc refuses for each.  The port refuses them with the reference's wording
# (`variable`, `field`, `function`, `constant`): a binding where it is declared,
# as a local is; a declaration once the reference is done checking it, so its own
# verdicts on it come first.  A generic type's field is refused with no instance,
# where the reference writes no C and runs the program.  Parity cannot hold, so
# both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line,
#               `cc-fails` and its C's first cc error (in the C locale), or
#               `runs` and its output
#   refuse_*    the port refuses with the line in .expected and writes no C
# The names the C mangles - a type's, a module's, a method's, a variant's, a
# `for` or `with` name - run on both sides and are pinned in selfhost-xprod.
.PHONY: selfhost-ckeyword
CKEYWORD_FIXTURES := refuse_binding_before_a_later_local refuse_binding_before_an_error_in_its_arm \
                     refuse_binding_in_a_generic_enum_arm refuse_binding_in_a_generic_fn_instance \
                     refuse_binding_in_a_lambda refuse_binding_in_a_method \
                     refuse_binding_in_a_module_fn refuse_binding_in_a_nested_pattern \
                     refuse_binding_in_a_trait_default refuse_binding_in_a_tuple_variant \
                     refuse_binding_in_a_view_body refuse_binding_in_an_uncalled_fn \
                     refuse_binding_of_a_struct_variant_field refuse_binding_of_a_view_case_payload \
                     refuse_binding_of_the_whole_scrutinee refuse_extern_const_name \
                     refuse_extern_fn_called refuse_extern_fn_name \
                     refuse_extern_fn_renamed_to_a_keyword refuse_extern_var_name \
                     refuse_extern_var_read refuse_field_before_a_later_local \
                     refuse_generic_struct_field refuse_generic_struct_field_with_no_instance \
                     refuse_generic_variant_field_with_no_instance refuse_module_struct_field \
                     refuse_struct_field refuse_struct_field_of_an_unused_struct \
                     refuse_struct_field_other_keywords refuse_variant_field \
                     refuse_variant_field_bound_by_shorthand refuse_variant_field_of_an_unused_enum \
                     refuse_rune_local \
                     refuse_rune_in_a_method refuse_rune_in_a_view_body refuse_rune_in_a_match_arm \
                     refuse_rune_in_a_seal refuse_rune_over_a_global_named_auto refuse_rune_second_of_two \
                     refuse_rune_register_file refuse_rune_before_a_later_error
selfhost-ckeyword: $(EXILC_BIN)
	@$(CAPTURE) check ckeyword || exit 1; \
	nf=0; rr=0; rc=0; rx=0; fail=0; \
	for b in $(CKEYWORD_FIXTURES); do \
	  test -f tests/ckeyword/$$b.exl || { echo "selfhost-ckeyword: MISSING tests/ckeyword/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/ckeyword/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(CKEYWORD_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-ckeyword: $$b is not in CKEYWORD_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(CKEYWORD_FIXTURES); do \
	  f=tests/ckeyword/$$b.exl; exp=tests/ckeyword/$$b.expected; ref=tests/ckeyword/$$b.reference; \
	  test -s $$exp || { echo "selfhost-ckeyword: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-ckeyword: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/ck_p.c $(C_OUT)/ck_p.err; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; cc-fails) rc=$$((rc+1));; runs) rx=$$((rx+1));; esac; \
	  case "$$b" in \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ck_p.c $$f >/dev/null 2>$(C_OUT)/ck_p.err; \
	      test ! -f $(C_OUT)/ck_p.c || { echo "selfhost-ckeyword: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ck_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-ckeyword: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-ckeyword: $$b has no class prefix (refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/ck_p.c $(C_OUT)/ck_p.err; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nf -lt 1 ]; then echo "selfhost-ckeyword: no refuse_ fixture walked"; exit 1; fi; \
	if [ $$rr -lt 1 ] || [ $$rc -lt 1 ] || [ $$rx -lt 1 ]; then echo "selfhost-ckeyword: the reference refuses $$rr, fails cc on $$rc and runs $$rx - each verdict needs one"; exit 1; fi; \
	echo "selfhost-ckeyword: clean ($$nf refuse_ fixtures the port refuses with its pinned line; the reference refuses $$rr, writes C cc refuses for $$rc and runs $$rx, each pinned)"

# ===== register #171 - a name the compiler or C speaks for =====
#
# The user's decision (K1 under #310): a name the user declares may not hold
# `__` (the compiler's temporaries, a sibling's rename, a module's or an
# instance's mangled path), begin with `ex_` (the mangle's prefix) or with `_`
# and a capital letter (C's own).  Every declaration is asked - a local, a
# parameter, a pattern's or a lambda's binding, a `for` or `with` name, a fn, a
# method, a type and its fields, variants and parameters, a constant, a module,
# a trait, a view, an extern's own name and a capability item's - before
# anything else is checked, and the first in the source refused where it
# stands.  The reference has no such rule: it writes the name into C, where it
# meets the compiler's - a value read from the wrong variable, or C that cc
# refuses.  A C library's name (`printf`) is not reserved: where a local takes
# one, cc refuses the C in both compilers.  Both halves of every fixture are
# pinned:
#   .reference  the reference's verdict: `refuses` and its first error line,
#               `cc-fails` and its C's first cc error (in the C locale), or
#               `runs` and its output
#   refuse_*    the port refuses with the line in .expected and writes no C
# Names beside the spellings run on both sides and are pinned in selfhost-xprod.
.PHONY: selfhost-reserved
RESERVED_FIXTURES := refuse_arm_binding_in_a_struct_variant_field refuse_arm_binding_named_like_a_for_counter \
                     refuse_associated_type refuse_before_a_by_reference_capture_error \
                     refuse_before_a_derive_error refuse_before_an_earlier_type_error \
                     refuse_closure_body_local refuse_constant refuse_enum_name refuse_extern_const_name \
                     refuse_extern_fn_name refuse_extern_struct_name refuse_extern_type_name \
                     refuse_extern_var_name refuse_fn_name refuse_fn_name_with_a_capital_after_an_underscore \
                     refuse_fn_parameter refuse_for_variable refuse_in_a_generic_fn_never_instantiated \
                     refuse_in_a_module_fn refuse_in_a_trait_default_body refuse_lambda_parameter \
                     refuse_let_else_binding refuse_let_holding_two_underscores \
                     refuse_let_mut_named_like_a_for_counter refuse_let_named_like_a_lifted_temporary \
                     refuse_let_named_like_a_mangled_fn refuse_let_named_like_a_sibling_rename \
                     refuse_let_named_like_a_with_binding refuse_let_named_like_an_enum_tag \
                     refuse_let_tuple_name refuse_method_name refuse_method_parameter \
                     refuse_module_constant_beside_a_nested_module refuse_module_name refuse_rune_local \
                     refuse_sigil_name refuse_struct_field refuse_struct_name refuse_the_first_in_the_source \
                     refuse_trait_method_name refuse_trait_name refuse_type_alias \
                     refuse_type_parameter_of_a_fn refuse_type_parameter_of_a_struct \
                     refuse_type_parameter_of_an_alias refuse_type_parameter_of_an_impl refuse_variant_field \
                     refuse_variant_name refuse_view_case refuse_view_name refuse_ward_name refuse_with_name \
                     refuse_in_a_bitwise_not refuse_in_a_call_argument refuse_in_a_cast refuse_in_a_defer_body \
                     refuse_in_a_deref_assignment_value refuse_in_a_field_access \
                     refuse_in_a_field_assignment_value refuse_in_a_global_rune \
                     refuse_in_a_global_ward_instance refuse_in_a_let_else_else_block \
                     refuse_in_a_let_else_value refuse_in_a_logical_not refuse_in_a_method_argument \
                     refuse_in_a_method_receiver refuse_in_a_negation refuse_in_a_range_bound \
                     refuse_in_a_return_value refuse_in_a_scrutinee refuse_in_a_seal_body \
                     refuse_in_a_struct_literal_field refuse_in_a_struct_variant_field refuse_in_a_tail_value \
                     refuse_in_a_trait_method_parameter refuse_in_a_try_operand refuse_in_a_tuple \
                     refuse_in_a_tuple_variant_nested_pattern refuse_in_a_variant_argument \
                     refuse_in_a_view_body refuse_in_a_view_parameter refuse_in_a_ward_field \
                     refuse_in_a_ward_instance refuse_in_a_while_body refuse_in_a_while_condition \
                     refuse_in_a_with_target refuse_in_an_arm_guard refuse_in_an_array_element \
                     refuse_in_an_array_repeat_value refuse_in_an_assignment_value \
                     refuse_in_an_element_assignment_index refuse_in_an_else_block \
                     refuse_in_an_enum_type_parameter refuse_in_an_extern_struct_field \
                     refuse_in_an_if_condition refuse_in_an_index refuse_in_an_operand refuse_in_an_or_pattern \
                     refuse_in_an_orelse_default \
                     refuse_in_a_boxed_struct_allocator refuse_in_a_boxed_struct_base \
                     refuse_in_a_boxed_struct_field refuse_in_a_boxed_variant_allocator \
                     refuse_in_a_boxed_variant_argument refuse_in_a_constant_value \
                     refuse_in_a_deref_assignment_target refuse_in_a_dereference \
                     refuse_in_a_field_assignment_target refuse_in_a_for_body refuse_in_a_range_start \
                     refuse_in_a_reference refuse_in_a_rune_address refuse_in_a_struct_literal_base \
                     refuse_in_a_ward_instance_address refuse_in_a_with_body refuse_in_an_array_repeat_count \
                     refuse_in_an_element_assignment_base refuse_in_an_element_assignment_value \
                     refuse_in_an_index_base refuse_in_an_orelse_operand \
                     refuse_let_named_ex_
selfhost-reserved: $(EXILC_BIN)
	@$(CAPTURE) check reserved || exit 1; \
	nf=0; rr=0; rc=0; rx=0; fail=0; \
	for b in $(RESERVED_FIXTURES); do \
	  test -f tests/reserved/$$b.exl || { echo "selfhost-reserved: MISSING tests/reserved/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/reserved/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(RESERVED_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-reserved: $$b is not in RESERVED_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(RESERVED_FIXTURES); do \
	  f=tests/reserved/$$b.exl; exp=tests/reserved/$$b.expected; ref=tests/reserved/$$b.reference; \
	  test -s $$exp || { echo "selfhost-reserved: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-reserved: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/rs_p.c $(C_OUT)/rs_p.err; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; cc-fails) rc=$$((rc+1));; runs) rx=$$((rx+1));; esac; \
	  case "$$b" in \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/rs_p.c $$f >/dev/null 2>$(C_OUT)/rs_p.err; \
	      test ! -f $(C_OUT)/rs_p.c || { echo "selfhost-reserved: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/rs_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-reserved: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-reserved: $$b has no class prefix (refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/rs_p.c $(C_OUT)/rs_p.err; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nf -lt 1 ]; then echo "selfhost-reserved: no refuse_ fixture walked"; exit 1; fi; \
	if [ $$rr -lt 1 ] || [ $$rc -lt 1 ] || [ $$rx -lt 1 ]; then echo "selfhost-reserved: the reference refuses $$rr, fails cc on $$rc and runs $$rx - each verdict needs one"; exit 1; fi; \
	echo "selfhost-reserved: clean ($$nf refuse_ fixtures the port refuses with its pinned line; the reference refuses $$rr, writes C cc refuses for $$rc and runs $$rx, each pinned)"

# ===== register #170 - an arm's binding of a renamed name =====
#
# The user's decision (#170): the scope pass renames a binding apart from a
# disjoint sibling of its name (`v` -> `v__1`) in its pattern and in the rest
# of its block, a let-else's as a `let`'s, and a closure's env reads the
# renamed binding.  An arm whose pattern binds the name, or a lambda whose
# parameter does, keeps its own binding: both compilers rewrote such an arm's
# guard and body to the renamed outer binding - the sibling's, a `for`'s or a
# `with`'s - and read a value the arm never bound, or refused a body that
# reads its own binding's type.  A binding nested in the renamed sibling's
# block, or written again in it, meets the shadow rule as it does alone: both
# compilers asked the rule of the C names, so the rename hid the outer binding,
# and the reference read it in place of the inner one.  The port is fixed as a
# deliberate divergence, the reference's verdict pinned as the reason:
#   .reference  the reference's verdict: `refuses` and its first error line,
#               `cc-fails` and its C's first cc error (in the C locale), or
#               `runs` and its output
#   div_*       the port builds clean C89 at -O2 and its run prints .expected,
#               which is not the reference's output
#   refuse_*    the port refuses with the line in .expected and writes no C;
#               the reference runs it, or refuses it in another line
# The renames the reference makes right are pinned byte for byte in
# selfhost-xprod.
.PHONY: selfhost-armbind
ARMBIND_FIXTURES := div_arm_guard_reads_its_own_binding div_arm_rebinds_a_for_variable \
                    div_arm_rebinds_a_name_renamed_after_a_block div_arm_rebinds_a_renamed_let_else \
                    div_arm_rebinds_a_renamed_sibling div_arm_rebinds_a_renamed_struct_payload \
                    div_arm_rebinds_a_renamed_tuple_name div_arm_rebinds_a_with_binding \
                    div_arm_rebinds_through_a_struct_variant_field \
                    refuse_for_named_like_a_renamed_sibling refuse_let_else_nested_in_a_renamed_sibling \
                    refuse_let_in_a_deeper_block_of_a_renamed_sibling \
                    refuse_let_in_a_defer_of_a_renamed_sibling \
                    refuse_let_in_a_let_else_else_of_a_renamed_sibling \
                    refuse_let_in_a_while_of_a_renamed_sibling refuse_let_in_an_arm_block_of_a_renamed_sibling \
                    refuse_let_mut_nested_in_a_renamed_sibling refuse_let_nested_in_a_renamed_let_else_sibling \
                    refuse_let_nested_in_a_renamed_rune_sibling refuse_let_nested_in_a_renamed_sibling \
                    refuse_let_nested_in_a_renamed_tuple_sibling refuse_let_nested_in_a_renamed_ward_sibling \
                    refuse_let_written_again_in_a_renamed_sibling refuse_tuple_nested_in_a_renamed_sibling \
                    refuse_with_named_like_a_renamed_sibling \
                    refuse_let_nested_in_a_renamed_sibling_in_a_closure_body \
                    refuse_let_nested_in_a_renamed_sibling_in_a_lambda_body \
                    refuse_let_nested_in_a_renamed_sibling_in_a_view_body \
                    refuse_let_written_again_in_a_renamed_sibling_in_a_lambda_body \
                    refuse_let_written_again_in_a_renamed_sibling_in_a_view_body
selfhost-armbind: $(EXILC_BIN)
	@$(CAPTURE) check armbind || exit 1; \
	nd=0; nf=0; rr=0; rx=0; fail=0; \
	for b in $(ARMBIND_FIXTURES); do \
	  test -f tests/armbind/$$b.exl || { echo "selfhost-armbind: MISSING tests/armbind/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/armbind/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(ARMBIND_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-armbind: $$b is not in ARMBIND_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(ARMBIND_FIXTURES); do \
	  f=tests/armbind/$$b.exl; exp=tests/armbind/$$b.expected; ref=tests/armbind/$$b.reference; \
	  test -s $$exp || { echo "selfhost-armbind: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-armbind: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/ab_p.c $(C_OUT)/ab_p.err $(C_OUT)/ab_run.txt $(HOST_OUT)/ab_p; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; runs) rx=$$((rx+1));; esac; \
	  case "$$b" in \
	    div_*) \
	      nd=$$((nd+1)); \
	      if [ "`head -1 $$ref`" = runs ] && [ "`tail -n +2 $$ref`" = "`cat $$exp`" ]; then \
	        echo "selfhost-armbind: $$b - .expected is the reference's output: no divergence, a row of selfhost-xprod"; fail=1; continue; fi; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ab_p.c $$f >/dev/null 2>$(C_OUT)/ab_p.err \
	        || { echo "selfhost-armbind: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ab_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/ab_p.c || { echo "selfhost-armbind: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ab_p $(C_OUT)/ab_p.c $(SYS_HOST) \
	        || { echo "selfhost-armbind: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/ab_p > $(C_OUT)/ab_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ab_run.txt $$exp || { echo "selfhost-armbind: $$b - OUTPUT"; diff $$exp $(C_OUT)/ab_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      if [ "`head -1 $$ref`" = refuses ] && [ "`sed -n 2p $$ref`" = "`cat $$exp`" ]; then \
	        echo "selfhost-armbind: $$b - .expected is the reference's line: no divergence, a row of src/tc_errors"; fail=1; continue; fi; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ab_p.c $$f >/dev/null 2>$(C_OUT)/ab_p.err; \
	      test ! -f $(C_OUT)/ab_p.c || { echo "selfhost-armbind: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ab_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-armbind: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-armbind: $$b has no class prefix (div_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/ab_p.c $(C_OUT)/ab_p.err $(C_OUT)/ab_run.txt $(HOST_OUT)/ab_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nd -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-armbind: $$nd div_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	if [ $$rr -lt 1 ] || [ $$rx -lt 1 ]; then echo "selfhost-armbind: the reference refuses $$rr and runs $$rx - each verdict needs one"; exit 1; fi; \
	echo "selfhost-armbind: clean ($$nd div_ fixtures the port builds and runs to its expected output, its arm reading its own binding; $$nf refuse_ fixtures it refuses in the shadow rule's line, a binding nested in a renamed sibling's block or written again in it; the reference refuses $$rr and runs $$rx, each pinned)"

# ===== registers #166, #167 and #315 - a capability's name is reached like any other =====
#
# The user's decision (K1 under #310): a capability item carries its module's
# path, as every other name does, and a local one binds as a `let` does.  #166:
# a top-level ward instance binds in its own module's functions and in the
# modules inside it, the nearest declaration of a name winning - as a rune's
# name is reached - and a ward type's name is the one its own module, else the
# nearest enclosing module, else the root declares, its fields read there; a
# module's `use` of a library's ward type or instance binds after its own
# declarations, the first import of a name winning, as a function's does.  The
# port bound every instance into every function (the last collected won, so a
# write went to another device's base, or to one device's base at another's
# offset) and read every ward type by its bare name (a module's instance took
# another module's offsets, or two modules' types were refused as
# overlapping).  #167: a local `rune` and `ward` instance
# are refused where they redeclare or shadow, as a `let` is, and a rune renamed
# apart from a disjoint sibling is its own C variable; the port let two runes of
# one name share one, so a u32 register took a 16-bit write.  #315: the
# atomic rule reads an access's ward where the elaboration resolved it and a
# group by its ward type's path - every instance of a body (an implementor's
# default, a generic's instance) where it was read, none where nothing read
# it; the port's atomic pass named wards and instances by their bare names in
# tables of its own, so a module's atomic instance was written outside a seal
# in silence, a plain ward's field, a parameter's or a `let`'s was refused for
# another's group, and a trait's default was never read.  Port only: the
# reference knows no ward and no rune, so a row's answer is pinned, never
# compared.  A row's C is built with -Wall -Werror.
#   emit_*    the hardware stores of the fixture's C, by function, as
#             tests/capscope/stores.awk prints them (each address, width and
#             writer)
#   run_*     runs, a rune over RAM from tests/capscope/cells_stub.c; the
#             output and the exit code
#   refuse_*  the port's first error line
# CAPSCOPE_ROWS are each red on 72cc5511, the binary before #166 and #167;
# CAPSCOPE_ATOMIC_ROWS each red on 3cd2d9dc, the binary before #315;
# CAPSCOPE_GUARDS read the same on the binary before the change they guard and
# must stay so.
.PHONY: selfhost-capscope
CAPSCOPE_ROWS := emit_ward_root_and_module_instances_of_one_name \
                 emit_ward_instances_of_one_name_in_two_modules \
                 emit_ward_method_in_module_beside_a_root_instance \
                 emit_ward_types_of_one_name_in_two_modules \
                 emit_ward_type_of_one_name_in_the_root_and_a_module \
                 emit_ward_types_of_one_name_at_one_offset_in_two_modules \
                 emit_sibling_runes_of_two_widths \
                 run_sibling_runes_over_ram_of_two_widths \
                 refuse_root_naming_a_modules_ward_instance \
                 refuse_rune_redeclared_in_one_block \
                 refuse_ward_instance_redeclared_in_one_block \
                 refuse_rune_shadowing_a_parameter \
                 refuse_ward_instance_shadowing_a_parameter \
                 refuse_ward_field_of_a_module_struct \
                 run_sibling_rune_and_let_over_ram \
                 refuse_root_instance_of_a_modules_ward_type \
                 refuse_root_instance_of_a_nested_modules_ward_type \
                 refuse_root_naming_a_modules_import \
                 refuse_ward_instance_of_a_sibling_module \
                 emit_ward_module_import_beside_a_root_instance \
                 emit_ward_type_declared_beside_an_import_of_one_name \
                 emit_first_of_two_imports_of_one_instance \
                 emit_first_of_two_imports_of_one_instance_reversed \
                 emit_ward_type_import_not_seen_by_a_sibling_module \
                 emit_ward_instance_import_not_seen_by_a_sibling_module \
                 emit_imported_instance_beside_a_root_type_of_its_types_name \
                 emit_register_file_field_in_one_of_two_types_of_one_name
CAPSCOPE_ATOMIC_ROWS := emit_plain_ward_type_named_like_a_modules_atomic_type \
                 refuse_atomic_type_torn_beside_a_plain_type_of_its_name \
                 refuse_module_atomic_instance_torn_beside_a_root_instance \
                 emit_root_instance_beside_a_module_atomic_instance_of_its_name \
                 refuse_trait_default_torn \
                 refuse_trait_default_torn_for_one_implementor \
                 emit_torn_access_in_a_generic_fn_nothing_instantiates \
                 emit_parameter_named_like_an_atomic_instance \
                 emit_let_named_like_an_atomic_instance \
                 refuse_module_atomic_group_split_across_two_seals \
                 emit_root_local_instance_beside_a_modules_atomic_type_of_its_name
CAPSCOPE_GUARDS := emit_ward_module_naming_a_root_instance \
                 emit_ward_nested_module_naming_a_parent_instance \
                 emit_ward_type_from_a_parent_module \
                 emit_ward_types_with_other_fields_in_two_modules \
                 emit_sibling_wards_of_two_types \
                 run_parameter_named_like_a_root_ward_instance \
                 emit_local_ward_of_its_modules_type \
                 emit_ward_instance_imported_by_use \
                 emit_ward_instance_declared_beside_an_import_of_one_name \
                 emit_ward_type_imported_by_use \
                 emit_ward_module_type_import_beside_a_root_type \
                 emit_first_of_two_imports_of_one_type \
                 emit_ward_type_beside_an_import_of_a_struct_of_its_name \
                 emit_root_instance_in_a_module_declaring_its_types_name \
                 refuse_imported_atomic_instance_torn \
                 refuse_imported_atomic_type_torn_in_a_local_instance \
                 refuse_module_import_of_an_atomic_instance_torn \
                 refuse_generic_method_torn \
                 refuse_called_generic_fn_torn \
                 emit_atomic_group_in_one_seal \
                 refuse_local_instance_of_a_modules_atomic_type_torn \
                 emit_plain_access_at_the_place_of_a_librarys_atomic_access
CAPSCOPE_CFLAGS := -O2 -ansi -pedantic -Wall -Werror
selfhost-capscope: $(EXILC_BIN)
	@fail=0; nr=0; na=0; ng=0; \
	rm -rf $(C_OUT)/csc; mkdir -p $(C_OUT)/csc; \
	for s in tests/capscope/stores.awk tests/capscope/cells_stub.c tests/capscope/chips/mod.exl tests/capscope/other/mod.exl tests/capscope/plain/mod.exl tests/capscope/atomlib/mod.exl tests/capscope/sealedlib/mod.exl; do test -s $$s || { echo "selfhost-capscope: MISSING/EMPTY $$s"; exit 1; }; done; \
	printf 'unsigned short *const g = 0;\nvoid f(void) {\n    *((volatile unsigned short *)(1UL + 0UL)) = 2;\n}\n' > $(C_OUT)/csc/ctl.c; \
	test "`awk -f tests/capscope/stores.awk $(C_OUT)/csc/ctl.c`" = 'f: *((volatile unsigned short *)(1UL + 0UL)) = 2;' \
	  || { echo "selfhost-capscope: the extractor does not name a store and its function - every emit_ row would read alike"; exit 1; }; \
	for f in tests/capscope/*.exl; do b=`basename $$f .exl`; \
	  case " $(CAPSCOPE_ROWS) $(CAPSCOPE_ATOMIC_ROWS) $(CAPSCOPE_GUARDS) " in *" $$b "*) ;; *) echo "selfhost-capscope: $$b is in no list - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(CAPSCOPE_ROWS) $(CAPSCOPE_ATOMIC_ROWS) $(CAPSCOPE_GUARDS); do \
	  f=tests/capscope/$$b.exl; e=tests/capscope/$$b.expected; \
	  for x in exl expected; do test -s tests/capscope/$$b.$$x || { echo "selfhost-capscope: MISSING/EMPTY tests/capscope/$$b.$$x"; fail=1; }; done; \
	  test -s $$f || continue; \
	  rm -f $(C_OUT)/csc/p.c $(C_OUT)/csc/p.o $(C_OUT)/csc/p $(C_OUT)/csc/p.err $(C_OUT)/csc/p.out; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/csc/p.c $$f >/dev/null 2>$(C_OUT)/csc/p.err; then \
	    case $$b in \
	      refuse_*) echo accepted > $(C_OUT)/csc/p.out;; \
	      emit_*) cc $(CAPSCOPE_CFLAGS) -I src -c -o $(C_OUT)/csc/p.o $(C_OUT)/csc/p.c || { echo "selfhost-capscope: $$b - its C does not build"; fail=1; continue; }; \
	              awk -f tests/capscope/stores.awk $(C_OUT)/csc/p.c > $(C_OUT)/csc/p.out;; \
	      run_*) cc $(CAPSCOPE_CFLAGS) -I src -o $(C_OUT)/csc/p $(C_OUT)/csc/p.c tests/capscope/cells_stub.c $(SYS_HOST) || { echo "selfhost-capscope: $$b - its C does not build"; fail=1; continue; }; \
	             { $(C_OUT)/csc/p 2>&1; echo "exit $$?"; } > $(C_OUT)/csc/p.out;; \
	    esac; \
	  else \
	    case $$b in \
	      refuse_*) grep -m1 'error:' $(C_OUT)/csc/p.err > $(C_OUT)/csc/p.out;; \
	      *) echo "selfhost-capscope: $$b - REFUSED: `grep -m1 'error:' $(C_OUT)/csc/p.err`"; fail=1; continue;; \
	    esac; \
	  fi; \
	  cmp -s $(C_OUT)/csc/p.out $$e || { echo "selfhost-capscope: $$b - not as pinned"; diff $$e $(C_OUT)/csc/p.out | head -6; fail=1; continue; }; \
	  case " $(CAPSCOPE_ROWS) " in *" $$b "*) nr=$$((nr+1));; *) case " $(CAPSCOPE_ATOMIC_ROWS) " in *" $$b "*) na=$$((na+1));; *) ng=$$((ng+1));; esac;; esac; \
	done; \
	rm -rf $(C_OUT)/csc; \
	want=$(call tracked_present,tests/capscope/*.exl); n=`expr $$nr + $$na + $$ng`; \
	if [ $$n -lt $$want ]; then echo "selfhost-capscope: walked $$n fixtures, $$want are tracked"; exit 1; fi; \
	test $$nr -ge 27 -a $$na -ge 11 -a $$ng -ge 22 || { echo "selfhost-capscope: $$nr rows, $$na atomic rows and $$ng guards ran - each instance and type shape, each import, each sibling and redeclaration form, each atomic access's ward and body needs one"; exit 1; }; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-capscope: clean (the extractor names a store; $$nr rows, $$na atomic rows and $$ng guards as pinned - each instance and ward type read in its module or imported, each local rune and ward bound as a let, each atomic access read on the ward its body resolved)"; \
	else exit 1; fi

# ===== register #306 - a let-else binding handed no owner is a view =====
#
# The user's decision (2026-11-15), its property as the review put it: a
# `let ... else` binding owns only where its scrutinee hands over an owner this
# frame holds - a by-value local or parameter, a field or an array's element of
# one - or a value nothing else holds - a call's result, a literal.  Anything a
# place still holds hands over a view, which reads the value, is not dropped,
# as a `match` arm's binding is not: a deref of any pointer (`*const`, `*`,
# `own *`, `*self` - an `own *`'s box still releases its payload, so a binding
# of `*t` freed it twice even read once), a field or an index reached through a
# pointer, a slice's or a Vec's element (its `ptr` reaches it), a variable that
# owns nothing, and a branch, a `match` or a block any of whose values may be
# one of these.  A `match` arm's binding - a lowered `try`'s or `orelse`'s too
# - hands over what its scrutinee does, inside the arm and as its value; owning
# nothing is a fact about one binding where it is in scope (a let-else view,
# such an arm's binding), never about a name: a later local, an earlier
# parameter or a `let mut` of the same name owns and stays mutable.  A
# closure's capture is its `self`'s field.  A second let-else on a by-value
# local frees it again in both compilers: #311, out of this gate.  Both
# compilers freed a view's binding at its scope's end, so a second run freed
# the place's block again; the port is fixed as a deliberate divergence.  Every
# program runs with an allocator that writes its blocks down and never gives
# one back (tests/letview/ledger_stub.c): a second release of a block prints
# `second free of a block` and exits 3, and at exit it prints how many blocks
# are still out (an enum held by value that owns a block is not dropped by
# either compiler, #128, so a row's count can be one).
#   free_twice_*  each red on the binary before #306: it freed the block twice;
#                 .reference pins the reference's run - it frees twice too, but
#                 for free_twice_letelse_with_two_bindings, whose bindings the
#                 reference never dropped and the port's lowering did
#   keep_*        a scrutinee that hands over an owner, whose binding frees it
#                 once, and a Copy payload, which owns nothing to free; the
#                 reference refuses keep_letelse_on_a_match_with_a_leaving_arm's
#                 arm block in a value position, the port runs it
#   run_*         a `let mut` named as an earlier arm's binding: accepted and
#                 run, as on the binary before #306 and by the reference
.PHONY: selfhost-letview
LETVIEW_ROWS := free_twice_letelse_through_a_const_pointer \
                 free_twice_letelse_on_a_pointees_field \
                 free_twice_letelse_through_a_mut_pointer \
                 free_twice_letelse_on_an_option_through_a_pointer \
                 free_twice_letelse_on_a_slice_element \
                 free_twice_letelse_on_a_vec_payload_through_a_pointer \
                 free_twice_letelse_with_an_unused_binding \
                 free_twice_letelse_in_a_loop \
                 free_twice_letelse_binding_borrowed \
                 free_twice_letelse_on_self_in_a_method \
                 free_twice_letelse_on_a_field_through_a_pointer_chain \
                 free_twice_letelse_with_two_bindings \
                 free_twice_letelse_on_a_local_vecs_element \
                 free_twice_letelse_on_a_local_vecs_element_in_a_loop \
                 free_twice_letelse_through_an_own_pointer \
                 free_twice_letelse_on_a_field_through_an_own_pointer \
                 free_twice_letelse_on_a_letelse_view \
                 free_twice_letelse_on_a_letelse_views_field \
                 free_twice_letelse_three_views_deep \
                 free_twice_letelse_on_an_array_field_of_a_pointee \
                 free_twice_letelse_through_a_pointer_to_an_array \
                 free_twice_letelse_on_a_branch_of_pointees \
                 free_twice_letelse_on_a_match_of_pointees \
                 free_twice_letelse_on_a_match_of_blocks \
                 free_twice_letelse_on_a_match_arms_binding \
                 free_twice_letelse_on_a_branch_of_a_call_and_a_pointee \
                 free_twice_letelse_on_a_branch_of_a_pointee_and_a_call \
                 free_twice_letelse_on_a_match_of_a_pointee_then_a_call \
                 free_twice_letelse_on_a_match_of_a_call_then_a_pointee \
                 free_twice_letelse_on_a_try \
                 free_twice_letelse_on_an_orelse \
                 free_twice_letelse_on_an_arm_blocks_letelse_view \
                 free_twice_letelse_on_a_nested_arm_binding \
                 free_twice_letelse_on_an_arm_blocks_two_binding_view \
                 free_twice_letelse_on_an_arm_binding_shadowing_a_parameter \
                 free_twice_letelse_on_an_inner_arm_binding_shadowing_an_outer
LETVIEW_KEEPS := keep_letelse_on_a_consumed_local \
                 keep_letelse_on_a_copy_payload \
                 keep_letelse_on_a_local_arrays_element \
                 keep_letelse_on_a_field_of_a_local \
                 keep_letelse_on_a_field_of_a_call_result \
                 keep_letelse_on_a_call_result \
                 keep_letelse_on_a_by_value_parameter \
                 keep_letelse_on_a_branch_of_call_results \
                 keep_letelse_on_a_match_of_call_results \
                 keep_letelse_on_a_match_with_a_leaving_arm \
                 keep_letelse_on_a_local_named_like_another_fns_view \
                 keep_letelse_on_a_local_named_like_an_earlier_arm_binding \
                 keep_letelse_on_a_parameter_named_like_a_later_arm_binding \
                 keep_letelse_on_a_local_named_like_a_statement_matchs_binding \
                 keep_letelse_on_a_match_arms_binding_of_a_call \
                 keep_letelse_on_an_arm_blocks_letelse_of_a_call \
                 keep_letelse_on_an_owning_letelse_binding \
                 keep_letelse_of_two_owners_only_read \
                 keep_letelse_of_a_struct_variant_only_read \
                 keep_letelse_binding_read_in_a_defer
LETVIEW_RUNS := run_let_mut_named_like_an_earlier_arm_binding \
                 run_field_assign_on_a_let_mut_named_like_an_arm_binding \
                 run_let_mut_named_like_a_result_arm_binding
LETVIEW_CFLAGS := -O2 -ansi -pedantic -Wall -Werror -Wno-unused-but-set-variable -Wno-unused-variable
selfhost-letview: $(EXILC_BIN)
	@$(CAPTURE) check letview || exit 1; \
	fail=0; nr=0; nk=0; nu=0; \
	rm -rf $(C_OUT)/lv; mkdir -p $(C_OUT)/lv; \
	for s in tests/letview/ledger_stub.c tests/letview/ledger_control.c; do test -s $$s || { echo "selfhost-letview: MISSING/EMPTY $$s"; exit 1; }; done; \
	cc -ansi -pedantic -Wall -Werror -o $(C_OUT)/lv/ctl tests/letview/ledger_control.c tests/letview/ledger_stub.c \
	  || { echo "selfhost-letview: the ledger control does not build"; exit 1; }; \
	$(C_OUT)/lv/ctl > $(C_OUT)/lv/ctl.out 2>&1; rc=$$?; \
	{ [ $$rc -eq 3 ] && grep -q '^second free of a block$$' $(C_OUT)/lv/ctl.out && ! grep -q 'not reached' $(C_OUT)/lv/ctl.out; } \
	  || { echo "selfhost-letview: the ledger does not see a block released twice, or leaves it readable (rc $$rc) - every row would read clean"; exit 1; }; \
	for f in tests/letview/*.exl; do b=`basename $$f .exl`; \
	  case " $(LETVIEW_ROWS) $(LETVIEW_KEEPS) $(LETVIEW_RUNS) " in *" $$b "*) ;; *) echo "selfhost-letview: $$b is in no list - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(LETVIEW_ROWS) $(LETVIEW_KEEPS) $(LETVIEW_RUNS); do \
	  f=tests/letview/$$b.exl; \
	  for x in exl expected reference; do test -s tests/letview/$$b.$$x || { echo "selfhost-letview: MISSING/EMPTY tests/letview/$$b.$$x"; fail=1; }; done; \
	  test -s $$f || continue; \
	  rm -f $(C_OUT)/lv/p.c $(C_OUT)/lv/p $(C_OUT)/lv/p.out; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/lv/p.c $$f >/dev/null 2>&1 || { echo "selfhost-letview: $$b - REFUSED"; fail=1; continue; }; \
	  cc $(LETVIEW_CFLAGS) -I src -o $(C_OUT)/lv/p $(C_OUT)/lv/p.c tests/letview/ledger_stub.c $(SYS_HOST) || { echo "selfhost-letview: $$b - its C does not build"; fail=1; continue; }; \
	  { $(C_OUT)/lv/p 2>&1; echo "exit $$?"; } > $(C_OUT)/lv/p.out; \
	  if grep -q '^second free of a block$$' $(C_OUT)/lv/p.out; then echo "selfhost-letview: $$b - a block freed twice"; fail=1; continue; fi; \
	  cmp -s $(C_OUT)/lv/p.out tests/letview/$$b.expected || { echo "selfhost-letview: $$b - the run is not the one pinned"; diff tests/letview/$$b.expected $(C_OUT)/lv/p.out | head -4; fail=1; continue; }; \
	  case " $(LETVIEW_ROWS) " in *" $$b "*) nr=$$((nr+1));; *) case " $(LETVIEW_KEEPS) " in *" $$b "*) nk=$$((nk+1));; *) nu=$$((nu+1));; esac;; esac; \
	done; \
	rm -rf $(C_OUT)/lv; \
	want=$(call tracked_present,tests/letview/*.exl); n=`expr $$nr + $$nk + $$nu`; \
	if [ $$n -lt $$want ]; then echo "selfhost-letview: walked $$n fixtures, $$want are tracked"; exit 1; fi; \
	test $$nr -ge 36 -a $$nk -ge 20 -a $$nu -ge 3 || { echo "selfhost-letview: $$nr free_twice_ rows, $$nk keep_ rows and $$nu run_ rows ran - a deref through each pointer, an own pointer's and its field, a pointee's field and array, a field chain, a slice's and a Vec's element, a let-else view and its field, a branch, a match and its blocks each way round, an arm's binding as a value, a try, an orelse, the payload kinds, a loop, two bindings, each owning scrutinee and each name an arm's binding once had need one"; exit 1; }; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-letview: clean (the ledger sees a block released twice; $$nr free_twice_ rows run with no block freed twice, $$nk keep_ rows free no owner twice (a binding taken from a variable is a view and frees nothing - since C2 the variable releases what it holds), $$nu run_ rows run, each run and the reference's as pinned)"; \
	else exit 1; fi

# ===== register #224 - a let-else pattern's head, which the reference does not read =====
#
# The user's decision: a let-else is refused where a `match` arm with the same
# pattern is - a head naming no enum, or one the value does not have, with the
# arm's line at the pattern.  The reference reads the variant off the value's
# enum and ignores the head, so it runs these.  The port gives the reference's
# line wherever the reference refuses the statement, and checks the head last.
# Both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line,
#               `cc-fails` and its C's first cc error (in the C locale), or
#               `runs` and its output
#   refuse_*    the port refuses with the line in .expected and writes no C
# A head the value has runs on both sides and is pinned in selfhost-xprod; a
# statement the reference refuses, foreign head or not, in selfhost-port-tc-errors.
.PHONY: selfhost-letelse
LETELSE_FIXTURES := refuse_head_names_another_enum refuse_head_names_no_type refuse_head_names_a_struct \
                    refuse_head_names_an_alias_of_the_value_enum refuse_head_names_an_alias_of_another_enum \
                    refuse_root_head_on_a_module_enum_value refuse_module_head_on_a_root_enum_value \
                    refuse_head_names_a_one_variant_enum refuse_head_before_a_later_error_in_the_body \
                    refuse_generic_head_on_a_prelude_instance refuse_generic_head_in_a_called_generic_fn
selfhost-letelse: $(EXILC_BIN)
	@$(CAPTURE) check letelse || exit 1; \
	nf=0; rr=0; rx=0; fail=0; \
	for b in $(LETELSE_FIXTURES); do \
	  test -f tests/letelse/$$b.exl || { echo "selfhost-letelse: MISSING tests/letelse/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/letelse/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(LETELSE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-letelse: $$b is not in LETELSE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(LETELSE_FIXTURES); do \
	  f=tests/letelse/$$b.exl; exp=tests/letelse/$$b.expected; ref=tests/letelse/$$b.reference; \
	  test -s $$exp || { echo "selfhost-letelse: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-letelse: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/le_p.c $(C_OUT)/le_p.err; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; runs) rx=$$((rx+1));; esac; \
	  case "$$b" in \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/le_p.c $$f >/dev/null 2>$(C_OUT)/le_p.err; \
	      test ! -f $(C_OUT)/le_p.c || { echo "selfhost-letelse: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/le_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-letelse: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-letelse: $$b has no class prefix (refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/le_p.c $(C_OUT)/le_p.err; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nf -lt 1 ]; then echo "selfhost-letelse: no refuse_ fixture walked"; exit 1; fi; \
	if [ $$rx -lt 1 ]; then echo "selfhost-letelse: the reference runs none of them - the divergence has nothing left to pin"; exit 1; fi; \
	echo "selfhost-letelse: clean ($$nf refuse_ fixtures the port refuses with its pinned line; the reference runs $$rx and refuses $$rr later, each pinned)"

# ===== registers #242 / #235 - a value cycle through an instance =====
#
# The user's decision: the port refuses a value cycle the reference does not see.
# A field's instance names the instances its own fields mint (`W<T> { g: G<T> }`,
# `A { w: W<A> }` names `G_ex_A`), and the reference's refresh of its instances
# drops the ones minted while it runs, so the walk finds no edge out of them and
# the reference writes C cc refuses.  The port's cycle check follows a named
# struct instance into its fields; an enum's stays an application, as the
# reference leaves it.
#
# Register #235, the user's decision: an application inside an array stays one
# in the reference (its normalisation has no array arm, #158's cause), and its
# cycle check walks it as the skeleton and the arguments - so it names a shorter
# chain (`A -> A`), reports another root, and sees a cycle where a pointer
# breaks it.  The port, which names the instance, is right, as for #158.
# Parity cannot hold, so both halves of every fixture are pinned:
# A skeleton naming a growing instance of itself by value (`G<T> { g: G<G<T>> }`)
# sends the reference into a walk without end: its verdict there is `hangs`,
# given when it has said nothing in 10 s (the capture's limit).  Behind a pointer the
# same recursion is selfhost-polyrec's (#243).
#   .reference  the reference's verdict: `refuses` and its first error line,
#               `cc-fails` and its C's first cc error (in the C locale), `runs`
#               and its output, or `hangs` and the seconds it was given
#   run_*       the port builds clean C89 at -O2 and its run prints .expected
#   refuse_*    the port refuses with the line in .expected and writes no C
.PHONY: selfhost-valuecycle
VALUECYCLE_FIXTURES := refuse_cycle_through_a_nested_instance \
                       refuse_cycle_through_a_nested_instance_in_a_tuple \
                       refuse_cycle_through_two_nested_instances refuse_cycle_through_a_module_nested_instance \
                       refuse_cycle_through_a_nested_two_parameter_instance \
                       refuse_cycle_through_a_nested_instance_from_a_second_type \
                       refuse_cycle_through_a_nested_instance_behind_an_alias \
                       refuse_cycle_through_a_nested_instance_in_an_array \
                       refuse_cycle_through_a_nested_instance_held_in_an_array \
                       refuse_cycle_through_a_nested_instance_before_a_later_error \
                       run_nested_instance_without_a_cycle run_nested_vec_without_a_cycle \
                       refuse_poly_recursion_by_value refuse_poly_recursion_by_value_through_a_second_type \
                       run_skeletons_each_holding_the_next_twice \
                       refuse_array_of_an_instance_named_in_the_chain \
                       refuse_array_of_tuples_of_an_instance_named_in_the_chain \
                       refuse_array_of_arrays_of_an_instance_named_in_the_chain \
                       refuse_array_in_a_tuple_of_an_instance_named_in_the_chain \
                       refuse_array_of_an_enum_instance_named_in_the_chain \
                       refuse_enum_payload_array_of_an_instance_named_in_the_chain \
                       refuse_array_of_a_nested_instance_named_in_the_chain \
                       refuse_array_of_options_named_in_the_chain \
                       refuse_array_of_an_aliased_instance_named_in_the_chain \
                       refuse_array_of_a_module_instance_named_in_the_chain \
                       refuse_array_of_an_instance_through_a_second_type_named_in_the_chain \
                       refuse_array_of_a_two_parameter_instance_named_in_the_chain \
                       refuse_array_of_an_application_holding_an_array \
                       refuse_array_of_an_instance_reported_at_the_declared_type \
                       run_array_of_an_instance_holding_a_pointer \
                       refuse_array_of_an_instance_holding_a_pointer_built \
                       refuse_enum_application_in_a_generic_held_by_its_holder \
                       refuse_option_in_a_generic_held_by_its_holder \
                       refuse_enum_application_with_a_pointer_payload_in_a_generic_held_by_its_holder \
                       refuse_enum_application_in_a_generic_held_by_its_holder_before_another_cycle
selfhost-valuecycle: $(EXILC_BIN)
	@$(CAPTURE) check valuecycle || exit 1; \
	nr=0; nf=0; rr=0; rcc=0; rx=0; rh=0; fail=0; \
	for b in $(VALUECYCLE_FIXTURES); do \
	  test -f tests/valuecycle/$$b.exl || { echo "selfhost-valuecycle: MISSING tests/valuecycle/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/valuecycle/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(VALUECYCLE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-valuecycle: $$b is not in VALUECYCLE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(VALUECYCLE_FIXTURES); do \
	  f=tests/valuecycle/$$b.exl; exp=tests/valuecycle/$$b.expected; ref=tests/valuecycle/$$b.reference; \
	  test -s $$exp || { echo "selfhost-valuecycle: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-valuecycle: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/vc_p.c $(C_OUT)/vc_p.err $(C_OUT)/vc_run.txt $(HOST_OUT)/vc_p; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; cc-fails) rcc=$$((rcc+1));; runs) rx=$$((rx+1));; hangs) rh=$$((rh+1));; esac; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/vc_p.c $$f >/dev/null 2>$(C_OUT)/vc_p.err \
	        || { echo "selfhost-valuecycle: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/vc_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/vc_p.c || { echo "selfhost-valuecycle: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/vc_p $(C_OUT)/vc_p.c $(SYS_HOST) \
	        || { echo "selfhost-valuecycle: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/vc_p > $(C_OUT)/vc_run.txt 2>&1; \
	      cmp -s $(C_OUT)/vc_run.txt $$exp || { echo "selfhost-valuecycle: $$b - OUTPUT"; diff $$exp $(C_OUT)/vc_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/vc_p.c $$f >/dev/null 2>$(C_OUT)/vc_p.err; \
	      test ! -f $(C_OUT)/vc_p.c || { echo "selfhost-valuecycle: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/vc_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-valuecycle: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-valuecycle: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/vc_p.c $(C_OUT)/vc_p.err $(C_OUT)/vc_run.txt $(HOST_OUT)/vc_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-valuecycle: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	if [ $$rr -lt 1 ] || [ $$rcc -lt 1 ] || [ $$rx -lt 1 ] || [ $$rh -lt 1 ]; then echo "selfhost-valuecycle: the reference refuses $$rr, fails cc on $$rcc, runs $$rx and hangs on $$rh - each verdict needs one"; exit 1; fi; \
	echo "selfhost-valuecycle: clean ($$nr run_ fixtures the port builds and runs to its expected output, $$nf refuse_ fixtures it refuses with its pinned line; the reference refuses $$rr, writes C cc refuses for $$rcc, runs $$rx and hangs on $$rh, each pinned)"

# ===== register #244 - an instance held by value in an instance's field =====
#
# `W<T> { g: G<T> }` held as `W<int>` names `G_i32` in a field and mints nothing,
# so both compilers wrote `struct ex_W_i32` around a `struct ex_G_i32` of
# incomplete type, and a body that read `a.w.g.t` was refused `unknown struct`.
# A deliberate divergence: the port registers every instance an instance holds by
# value - in a field, a tuple, an array, an argument - after every other
# registration, and one a body reaches when it reaches it; a program the
# reference builds keeps its C byte for byte, but one where a declared struct or
# enum takes the C name of a held instance: the reference's C quietly writes that
# type in the instance's place, and the port refuses by the type-name rule.
#   .reference  the reference's verdict: `refuses` and its line, `cc-fails` and
#               cc's first error, or `runs` and its output
#   run_*       the port builds clean C89 at -O2 and its run prints .expected;
#               where the reference runs it, the port's C is the reference's
#   refuse_*    the port refuses with the line in .expected and writes no C;
#               where the reference runs it, the row is that declared type
.PHONY: selfhost-heldinst
HELDINST_REF_SECS := 10
HELDINST_FIXTURES := refuse_nested_field_written_through_an_immutable_root refuse_user_enum_named_like_a_held_instance \
                     refuse_user_struct_named_like_a_held_instance run_holder_in_a_plain_enum \
                     run_instance_held_as_an_argument run_instance_held_by_a_generic_holder run_instance_held_in_a_field \
                     run_instance_held_in_a_slice run_instance_held_in_a_tuple run_instance_held_in_a_vec \
                     run_instance_held_in_an_array run_instance_held_named_in_a_signature \
                     run_instance_held_with_a_pointer_back run_instances_held_three_deep \
                     run_instances_held_twenty_four_deep run_module_instance_held_in_a_field \
                     run_nested_field_read_beside_another_held_instance run_nested_field_read_held_by_a_later_holder \
                     run_nested_field_read_in_a_fn_before_main run_nested_field_read_three_deep \
                     run_nested_field_written_through_a_mut_param run_nested_instance_behind_a_pointer \
                     run_nested_instance_minted_by_a_body run_nested_instance_minted_by_a_body_after_another \
                     run_nested_instance_minted_by_a_signature run_nested_instances_of_two_types_minted_by_a_body \
                     run_nested_method_called_in_a_fn run_two_instances_of_one_holder \
                     run_two_parameter_instance_held_in_a_field \
                     run_enum_instance_in_a_generic_held_in_a_field_matched \
                     run_enum_instance_in_a_generic_held_in_a_field_declared \
                     run_option_in_a_generic_held_in_a_field_declared \
                     run_option_in_a_generic_held_in_a_field_built_and_matched \
                     run_option_of_a_held_instance_in_a_generic_held_in_a_field \
                     run_enum_holding_a_held_instance_in_a_generic_held_in_a_field \
                     run_enum_instance_of_an_instance_behind_a_pointer_in_a_generic_read \
                     run_enum_instance_of_an_instance_in_a_generic_held_as_an_argument \
                     run_enum_instance_in_a_generic_held_two_deep_matched \
                     run_enum_instance_in_a_generic_held_two_deep_declared \
                     run_enum_instance_in_a_generic_through_a_held_instance_two_deep \
                     run_two_parameter_enum_in_a_generic_held_in_a_tuple_matched \
                     run_struct_like_enum_in_a_generic_held_in_an_array_matched \
                     run_enum_instance_in_a_generic_held_behind_a_pointer_matched \
                     run_recursive_enum_in_a_generic_held_in_a_generic_field \
                     run_nested_enum_instances_in_a_generic_held_in_a_field_matched \
                     run_enum_instance_two_generics_deep_held_in_a_field_matched \
                     run_two_options_in_a_generic_held_behind_a_pointer \
                     run_enum_instance_in_a_generic_in_a_module_matched \
                     run_two_enum_instances_in_generics_held_in_a_field_matched \
                     run_enum_instance_in_a_generic_held_in_a_field_method_of_the_instance \
                     run_enum_instance_in_a_generic_held_in_a_field_written \
                     run_result_of_an_option_in_a_generic_held_in_a_field_matched \
                     run_enum_instance_in_a_generic_held_two_deep_declared_with_its_payload \
                     run_instance_linking_itself_first_declared \
                     run_instance_linking_itself_first_read \
                     run_instance_with_two_links_first_read \
                     run_instance_linking_itself_first_through_a_programs_enum_read \
                     run_instance_linking_itself_through_an_application_inside_an_application_read \
                     run_ring_of_two_generics_linked_first_read \
                     run_ring_of_two_generics_through_an_enums_payload_read \
                     run_ring_through_an_enums_payload_in_a_generic_holder_read \
                     run_instance_linking_itself_first_held_behind_a_pointer_read \
                     run_instance_linking_itself_first_held_in_a_vec_declared \
                     run_instance_linking_itself_first_through_a_result_held_in_an_array_read \
                     run_instance_linking_only_itself_held_in_a_tuple_declared \
                     run_instance_linking_itself_in_a_tuple_first_read \
                     run_instance_linking_itself_in_an_array_first_read
selfhost-heldinst: $(EXILC_BIN)
	@$(CAPTURE) check heldinst || exit 1; \
	nr=0; nf=0; rr=0; rcc=0; rx=0; rh=0; nb=0; nd=0; fail=0; \
	for b in $(HELDINST_FIXTURES); do \
	  test -f tests/heldinst/$$b.exl || { echo "selfhost-heldinst: MISSING tests/heldinst/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/heldinst/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(HELDINST_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-heldinst: $$b is not in HELDINST_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(HELDINST_FIXTURES); do \
	  f=tests/heldinst/$$b.exl; exp=tests/heldinst/$$b.expected; ref=tests/heldinst/$$b.reference; \
	  test -s $$exp || { echo "selfhost-heldinst: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-heldinst: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/hi_p.c $(C_OUT)/hi_p.err $(C_OUT)/hi_run.txt $(HOST_OUT)/hi_p; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; cc-fails) rcc=$$((rcc+1));; runs) rx=$$((rx+1));; hangs) rh=$$((rh+1));; esac; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/hi_p.c $$f >/dev/null 2>$(C_OUT)/hi_p.err \
	        || { echo "selfhost-heldinst: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/hi_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/hi_p.c || { echo "selfhost-heldinst: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      if [ `head -1 $$ref` = runs ]; then test "c `md5sum < $(C_OUT)/hi_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-heldinst: $$b - the reference builds it and the port's C is not the reference's"; echo "  md5 `md5sum < $(C_OUT)/hi_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=1; continue; }; nb=$$((nb+1)); fi; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/hi_p $(C_OUT)/hi_p.c $(SYS_HOST) \
	        || { echo "selfhost-heldinst: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/hi_p > $(C_OUT)/hi_run.txt 2>&1; \
	      cmp -s $(C_OUT)/hi_run.txt $$exp || { echo "selfhost-heldinst: $$b - OUTPUT"; diff $$exp $(C_OUT)/hi_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/hi_p.c $$f >/dev/null 2>$(C_OUT)/hi_p.err; \
	      test ! -f $(C_OUT)/hi_p.c || { echo "selfhost-heldinst: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      if [ `head -1 $$ref` = runs ]; then nd=$$((nd+1)); fi; \
	      got=`grep -m1 'error:' $(C_OUT)/hi_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-heldinst: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-heldinst: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/hi_p.c $(C_OUT)/hi_p.err $(C_OUT)/hi_run.txt $(HOST_OUT)/hi_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-heldinst: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	if [ $$rr -lt 1 ] || [ $$rcc -lt 1 ] || [ $$rx -lt 1 ]; then echo "selfhost-heldinst: the reference refuses $$rr, fails cc on $$rcc and runs $$rx - each verdict needs one"; exit 1; fi; \
	if [ $$nd -lt 1 ]; then echo "selfhost-heldinst: no refuse_ row the reference runs - the declared type taking a held instance's name went unpinned"; exit 1; fi; \
	echo "selfhost-heldinst: clean ($$nr run_ fixtures the port builds and runs to its expected output, $$nf refuse_ fixtures it refuses with its pinned line; the reference refuses $$rr, writes C cc refuses for $$rcc and runs $$rx - $$nb of those the port's C byte for byte, $$nd a declared type taking a held instance's name the port refuses - each pinned)"

# ===== register #256 - a field read through the deref of a pointer =====
#
# `(*e).f` was folded to `e->f` without asking what `*e` and `e` are, so both
# compilers wrote `pp->x` for `(*pp).x` on a `**S`, `*pp->x` for `(**pp).x`,
# `&s->x` for `(*&s).x`, and `&p->x` - an address - for `(*&p).x` on a `*S`.
# A deliberate divergence: the port folds only where `*e` is the struct itself,
# writes `(e)->f` where `e` is a prefix `*` or `&`, and leaves `*e` that is a
# pointer to the arrow after it: `(*pp)->x`. Where the reference's C is
# accepted and runs right, the port's C is the reference's byte for byte.
#   .reference  the reference's verdict: `refuses` and its line, `cc-fails` and
#               cc's first error, or `runs` and its output
#   run_*       the port builds clean C89 at -O2 and its run prints .expected;
#               where the reference runs it to .expected, the port's C is the
#               reference's; where it runs it to anything else, the C differs
.PHONY: selfhost-derefdot
DEREFDOT_REF_SECS := 10
DEREFDOT_FIXTURES := run_address_of_a_field_through_a_pointer_to_a_pointer \
                     run_element_of_a_field_read_through_a_pointer_to_a_pointer \
                     run_field_of_a_field_read_through_a_pointer_to_a_pointer \
                     run_field_of_a_field_written_through_a_pointer_to_a_pointer \
                     run_field_read_after_two_derefs_of_a_pointer_to_a_pointer \
                     run_field_read_after_two_derefs_of_a_triple_pointer \
                     run_field_read_and_written_through_a_pointer_to_a_pointer \
                     run_field_read_through_a_const_pointer_to_a_pointer run_field_read_through_a_deref_of_a_call \
                     run_field_read_through_a_deref_of_a_cast run_field_read_through_a_deref_of_a_field \
                     run_field_read_through_a_deref_of_a_null_pointer_not_taken \
                     run_field_read_through_a_deref_of_a_pointer run_field_read_through_a_deref_of_an_address \
                     run_field_read_through_a_deref_of_an_element \
                     run_field_read_through_a_deref_of_the_address_of_a_pointer \
                     run_field_read_through_a_local_pointer_to_a_pointer \
                     run_field_read_through_a_pointer_to_a_const_pointer run_field_read_through_a_pointer_to_a_pointer \
                     run_field_read_through_a_pointer_to_a_pointer_in_a_condition \
                     run_field_read_through_a_pointer_to_an_own_pointer run_field_written_after_two_derefs \
                     run_field_written_through_a_pointer_to_a_pointer \
                     run_method_called_through_a_deref_of_a_pointer_to_a_pointer
selfhost-derefdot: $(EXILC_BIN)
	@$(CAPTURE) check derefdot || exit 1; \
	nr=0; rr=0; rcc=0; rx=0; rh=0; nb=0; nw=0; fail=0; \
	for b in $(DEREFDOT_FIXTURES); do \
	  test -f tests/derefdot/$$b.exl || { echo "selfhost-derefdot: MISSING tests/derefdot/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/derefdot/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(DEREFDOT_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-derefdot: $$b is not in DEREFDOT_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(DEREFDOT_FIXTURES); do \
	  f=tests/derefdot/$$b.exl; exp=tests/derefdot/$$b.expected; ref=tests/derefdot/$$b.reference; \
	  test -s $$exp || { echo "selfhost-derefdot: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-derefdot: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/dd_p.c $(C_OUT)/dd_p.err $(C_OUT)/dd_run.txt $(HOST_OUT)/dd_p; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; cc-fails) rcc=$$((rcc+1));; runs) rx=$$((rx+1));; hangs) rh=$$((rh+1));; esac; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/dd_p.c $$f >/dev/null 2>$(C_OUT)/dd_p.err \
	        || { echo "selfhost-derefdot: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/dd_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/dd_p.c || { echo "selfhost-derefdot: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      if [ `head -1 $$ref` = runs ]; then \
	        if tail -n +3 $$ref | cmp -s - $$exp; then \
	          test "c `md5sum < $(C_OUT)/dd_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-derefdot: $$b - the reference runs it right and the port's C is not the reference's"; echo "  md5 `md5sum < $(C_OUT)/dd_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=1; continue; }; nb=$$((nb+1)); \
	        else \
	          test "c `md5sum < $(C_OUT)/dd_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" && { echo "selfhost-derefdot: $$b - the reference runs it wrong and the port's C is the reference's"; fail=1; continue; }; nw=$$((nw+1)); \
	        fi; \
	      fi; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/dd_p $(C_OUT)/dd_p.c $(SYS_HOST) \
	        || { echo "selfhost-derefdot: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/dd_p > $(C_OUT)/dd_run.txt 2>&1; \
	      cmp -s $(C_OUT)/dd_run.txt $$exp || { echo "selfhost-derefdot: $$b - OUTPUT"; diff $$exp $(C_OUT)/dd_run.txt | head -4; fail=1; }; \
	      ;; \
	    *) echo "selfhost-derefdot: $$b has no class prefix (run_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/dd_p.c $(C_OUT)/dd_p.err $(C_OUT)/dd_run.txt $(HOST_OUT)/dd_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ]; then echo "selfhost-derefdot: no run_ fixture"; exit 1; fi; \
	if [ $$rcc -lt 1 ] || [ $$nb -lt 1 ] || [ $$nw -lt 1 ]; then echo "selfhost-derefdot: the reference fails cc on $$rcc, runs right $$nb and runs wrong $$nw - each verdict needs one"; exit 1; fi; \
	echo "selfhost-derefdot: clean ($$nr run_ fixtures the port builds and runs to its expected output; the reference refuses $$rr, writes C cc refuses for $$rcc and runs $$rx - $$nb to the expected output, the port's C byte for byte, and $$nw to another, the port's C its own - each pinned)"

# ===== register #243 - a polymorphic recursion =====
#
# The user's decision: a generic type whose fields name, through any chain of
# fields, a larger instance of itself (`G<T> { p: *G<G<T>> }`) is refused at its
# declaration, with a line naming the type and the instance that grows, whether
# or not an instance of it is formed.  Its instances never end: the reference
# keeps minting them and never answers where one is formed, and writes C where
# none is; the port aborted without a line.  A recursion held entirely by value
# is a value cycle too, and keeps the value-cycle line, as the reference gives it.
# Both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line,
#               `cc-fails` and its C's first cc error (in the C locale), `runs`
#               and its output, or `hangs` and the seconds it was given
#   run_*       the port builds clean C89 at -O2 and its run prints .expected
#   refuse_*    the port refuses with the line in .expected and writes no C
.PHONY: selfhost-polyrec
POLYREC_FIXTURES := refuse_behind_a_pointer_no_instance refuse_behind_a_pointer_instance_in_a_field \
                    refuse_one_level_behind_a_pointer_in_a_field refuse_instance_in_main \
                    refuse_instance_in_a_signature refuse_through_an_enum refuse_through_a_second_type \
                    refuse_mutual_through_a_tuple refuse_through_three_types refuse_enum_and_struct \
                    refuse_pointer_to_the_parameter refuse_array_of_the_parameter refuse_tuple_of_the_parameter \
                    refuse_in_a_fn_pointer refuse_in_an_option refuse_in_a_module refuse_behind_an_alias \
                    refuse_second_parameter_grows refuse_with_an_impl refuse_beside_a_value_cycle \
                    refuse_by_value_takes_the_value_cycle_line refuse_enum_by_value_takes_the_value_cycle_line \
                    refuse_by_value_in_a_tuple_takes_the_value_cycle_line \
                    refuse_by_value_instance_takes_the_value_cycle_line \
                    refuse_by_value_in_a_tuple_instance_takes_the_value_cycle_line \
                    refuse_enum_by_value_instance_takes_the_value_cycle_line \
                    refuse_by_value_through_a_wrapper_instance_takes_the_value_cycle_line \
                    refuse_by_value_instance_in_a_signature_takes_the_value_cycle_line \
                    refuse_by_value_instance_in_a_field_takes_the_value_cycle_line \
                    run_plain_recursion run_swapped_parameters run_concrete_argument run_growth_without_a_way_back \
                    run_nested_twice_without_a_cycle run_alias_without_growth run_module_type_of_the_same_name \
                    run_generic_fn_over_a_list
selfhost-polyrec: $(EXILC_BIN)
	@$(CAPTURE) check polyrec || exit 1; \
	nr=0; nf=0; rr=0; rcc=0; rx=0; rh=0; fail=0; \
	for b in $(POLYREC_FIXTURES); do \
	  test -f tests/polyrec/$$b.exl || { echo "selfhost-polyrec: MISSING tests/polyrec/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/polyrec/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(POLYREC_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-polyrec: $$b is not in POLYREC_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(POLYREC_FIXTURES); do \
	  f=tests/polyrec/$$b.exl; exp=tests/polyrec/$$b.expected; ref=tests/polyrec/$$b.reference; \
	  test -s $$exp || { echo "selfhost-polyrec: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-polyrec: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/pr_p.c $(C_OUT)/pr_p.err $(C_OUT)/pr_run.txt $(HOST_OUT)/pr_p; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; cc-fails) rcc=$$((rcc+1));; runs) rx=$$((rx+1));; hangs) rh=$$((rh+1));; esac; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/pr_p.c $$f >/dev/null 2>$(C_OUT)/pr_p.err \
	        || { echo "selfhost-polyrec: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/pr_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/pr_p.c || { echo "selfhost-polyrec: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/pr_p $(C_OUT)/pr_p.c $(SYS_HOST) \
	        || { echo "selfhost-polyrec: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/pr_p > $(C_OUT)/pr_run.txt 2>&1; \
	      cmp -s $(C_OUT)/pr_run.txt $$exp || { echo "selfhost-polyrec: $$b - OUTPUT"; diff $$exp $(C_OUT)/pr_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/pr_p.c $$f >/dev/null 2>$(C_OUT)/pr_p.err; \
	      test ! -f $(C_OUT)/pr_p.c || { echo "selfhost-polyrec: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/pr_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-polyrec: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-polyrec: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/pr_p.c $(C_OUT)/pr_p.err $(C_OUT)/pr_run.txt $(HOST_OUT)/pr_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-polyrec: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	if [ $$rr -lt 1 ] || [ $$rx -lt 1 ] || [ $$rh -lt 1 ]; then echo "selfhost-polyrec: the reference refuses $$rr, runs $$rx and hangs on $$rh - each verdict needs one"; exit 1; fi; \
	echo "selfhost-polyrec: clean ($$nr run_ fixtures the port builds and runs to its expected output, $$nf refuse_ fixtures it refuses with its pinned line; the reference refuses $$rr, writes C cc refuses for $$rcc, runs $$rx and hangs on $$rh, each pinned)"

# ===== registers #210, #290, #297-#303 - a lambda sees its module's scope and its fn's =====
#
# The user's decisions (2026-10-29, 2026-11-06): a lambda written in a module
# resolves as a named fn in the same place does - the module's enums, fns,
# structs, views, consts and runes, and its privacy, a closure's captures and
# parameters included.  Both compilers lifted it to the root: the reference
# refuses what the module names, or gives a bare name the root's meaning where
# the module has its own (the root's `g`, not the module's), and the port did
# the same.  The port lifts the limit as a deliberate divergence.  A lambda or
# a closure written in a method reads what the method reads (#290): its type's
# private methods, plain or static, from every impl, a trait impl's and a
# trait's default included, and not its module's private fn by its path,
# which the method is refused too; the reference stops on a lambda in a
# method.  A lambda in a trait's default or a generic method is lifted once
# for each module and owner its body is read in (#297, #300): each
# implementor's instance of a default has its own, which reads that
# instance's names and privates; the instances of one generic impl or method
# share one; each is emitted.  A lambda or a closure names no type parameter
# of the fn, the impl or the trait it stands in, `T` or `Self` (the user's
# decision for #299 and #301): its lifted fn has none, as a generic fn's has
# none in both compilers.  A lambda or a closure in a method elaborated only
# for an instance - a generic impl's, a generic method, a trait's default - is
# checked and emitted where an instance reads it (#303), so one in a method
# nothing instantiates is never read, as in the reference; a default's closure
# is synthesised for each implementor, reading its names (#298).  Byte-equal C
# for those the reference runs is pinned in selfhost-xprod.  The rule is a check, not
# a lookup that fails (the user's decision for #302): where a type of the
# parameter's name stands in the module, the name is still the parameter's,
# and the lambda is refused with a line naming it; a closure capturing a value
# whose type names a parameter is refused naming the capture; `Self::Item` is
# refused as `Self` is.  Both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line,
#               `cc-fails` and its C's first cc error (in the C locale), or
#               `runs` and its output
#   run_*       the port builds clean C89 at -O2 and its run prints .expected
#   refuse_*    the port refuses with the line in .expected and writes no C
.PHONY: selfhost-lambdascope
LAMBDASCOPE_FIXTURES := run_module_enum_in_a_lambda run_module_fn_in_a_lambda run_module_struct_in_a_lambda_parameter \
                        run_module_view_in_a_lambda run_closure_with_a_module_struct_parameter \
                        run_closure_capturing_a_module_struct run_bare_const_in_a_module_closure \
                        run_private_fn_by_its_path_in_its_module run_private_fn_of_a_submodule_from_its_closure \
                        run_private_rune_by_its_path_in_its_module run_private_rune_from_a_submodule_closure \
                        run_private_rune_bare_from_a_submodule_closure \
                        run_pub_rune_of_a_private_module_from_its_parent_closure run_module_fn_shadows_the_root_fn \
                        run_root_fn_bare_from_a_module_lambda run_root_const_bare_from_a_module_lambda \
                        run_closure_at_the_root run_named_fn_shadowing_control \
                        run_closure_in_a_module_with_a_module_struct_parameter \
                        run_lambda_in_a_module_with_a_module_struct_parameter \
                        refuse_body_error_beside_a_module_lambda_naming_a_module_type \
                        run_capturing_closure_calls_a_private_fn_by_its_path \
                        run_capturing_closure_reads_a_private_rune_by_its_path \
                        refuse_private_fn_from_a_root_closure refuse_private_rune_from_a_root_closure \
                        run_relative_const_in_a_module_lambda run_relative_const_in_a_module_closure \
                        run_fn_of_a_parents_child_in_a_module_lambda \
                        run_module_lambda_parameter_sized_by_its_modules_constant \
                        run_method_lambda_reaches_its_types_private_method \
                        run_module_method_lambda_reaches_its_types_private_method \
                        run_outside_impl_lambda_reaches_its_types_private_method \
                        run_method_lambda_reaches_its_types_private_static_method \
                        run_outside_impl_lambda_reaches_its_types_private_static_method \
                        run_static_method_lambda_reaches_a_private_static_method \
                        run_nested_lambda_in_a_method_reaches_a_private_method \
                        run_trait_impl_lambda_reaches_its_types_private_method \
                        run_trait_default_lambda_reaches_its_implementors_private_method \
                        run_method_closure_reaches_its_types_private_method \
                        run_module_method_closure_reaches_its_types_private_method \
                        run_outside_impl_closure_reaches_its_types_private_method \
                        run_method_closure_reaches_its_types_private_static_method \
                        run_closure_capturing_self_reaches_a_private_method \
                        run_trait_impl_closure_reaches_its_types_private_method \
                        run_enum_method_closure_reaches_a_private_method \
                        run_outside_impl_enum_closure_reaches_a_private_method \
                        run_generic_impl_closure_reaches_a_private_method \
                        run_outside_impl_closure_reaches_a_private_struct_beside_it \
                        run_trait_default_lambda_for_two_implementors_reaches_their_modules_private_struct \
                        run_trait_default_lambda_for_a_generic_implementor_reaches_a_private_fn \
                        refuse_other_types_method_lambda_calling_a_private_method \
                        refuse_other_types_method_closure_calling_a_private_method \
                        refuse_outside_impl_closure_calling_a_private_fn_of_the_types_module \
                        refuse_trait_default_lambda_for_two_implementors \
                        refuse_trait_default_lambda_then_a_generic_implementor \
                        refuse_trait_default_nested_lambda_then_a_generic_implementor \
                        run_module_enum_closure_reaches_a_private_method \
                        run_outside_impl_lambda_reaches_a_private_fn_beside_it \
                        refuse_outside_impl_lambda_calling_a_private_fn_of_the_types_module \
                        refuse_method_lambda_calling_its_modules_private_fn_by_path \
                        refuse_method_closure_calling_its_modules_private_fn_by_path \
                        refuse_trait_default_lambda_calling_its_implementors_modules_private_fn \
                        refuse_trait_default_lambda_calling_its_traits_modules_private_fn \
                        refuse_trait_default_lambda_calling_a_private_fn_then_a_generic_implementor \
                        refuse_trait_default_lambda_for_types_of_two_other_modules \
                        run_generic_method_lambda_reaches_a_private_method \
                        run_generic_impl_lambda_for_two_instances \
                        refuse_trait_default_lambda_for_a_generic_implementor_alone \
                        run_generic_method_lambda_demands_a_generic_fn \
                        run_generic_method_nested_lambda \
                        refuse_generic_impl_lambda_calling_its_modules_private_fn_by_path \
                        run_trait_default_lambda_reads_a_bare_name_in_each_implementors_module \
                        refuse_trait_default_lambda_bare_name_only_in_the_traits_module \
                        run_trait_default_lambda_parameter_type_in_each_implementors_module \
                        run_trait_default_nested_lambda_reads_a_bare_name_in_each_implementors_module \
                        run_trait_default_lambda_for_a_module_implementor_and_a_generic_one \
                        run_trait_default_lambda_for_a_generic_implementor_in_a_module \
                        refuse_generic_impl_closure_naming_its_type_parameter \
                        run_never_instantiated_generic_impl_closure_naming_its_type_parameter \
                        refuse_generic_impl_lambda_naming_its_type_parameter \
                        refuse_trait_default_lambda_naming_self_for_two_implementors \
                        refuse_trait_default_lambda_naming_self_for_a_generic_implementor \
                        refuse_generic_fn_lambda_naming_its_type_parameter_beside_a_module_type \
                        refuse_generic_fn_lambda_given_the_module_type_its_type_parameter_names \
                        refuse_generic_fn_lambda_sizing_its_type_parameter_beside_a_module_type \
                        refuse_never_called_generic_fn_lambda_naming_its_type_parameter_beside_a_module_type \
                        refuse_generic_fn_lambda_returning_its_type_parameter_beside_a_module_type \
                        refuse_generic_fn_lambda_fn_pointer_parameter_naming_its_type_parameter_beside_a_module_type \
                        refuse_generic_impl_lambda_given_the_module_type_its_type_parameter_names \
                        refuse_generic_impl_lambda_naming_its_type_parameter_beside_a_module_type \
                        refuse_generic_impl_lambda_reading_its_type_parameter_beside_a_module_type \
                        refuse_generic_impl_lambda_for_two_instances_naming_its_type_parameter_beside_a_module_type \
                        refuse_generic_impl_lambda_naming_its_type_parameter_instantiated_with_the_module_type \
                        refuse_generic_impl_lambda_naming_its_type_parameter_beside_a_module_enum \
                        refuse_generic_impl_lambda_naming_its_type_parameter_in_an_application_beside_a_module_type \
                        refuse_generic_method_lambda_naming_its_type_parameter_beside_a_module_type \
                        refuse_generic_impl_generic_method_lambda_naming_the_methods_type_parameter_beside_a_module_type \
                        refuse_generic_trait_impl_lambda_naming_its_type_parameter_beside_a_module_type \
                        refuse_generic_impl_nested_lambda_sizing_its_type_parameter_beside_a_module_type \
                        refuse_generic_fn_closure_given_the_module_type_its_type_parameter_names \
                        refuse_generic_fn_closure_naming_its_type_parameter_beside_a_module_type \
                        refuse_generic_fn_closure_sizing_its_type_parameter_beside_a_module_type \
                        refuse_generic_impl_closure_given_the_module_type_its_type_parameter_names \
                        refuse_generic_impl_closure_naming_its_type_parameter_beside_a_module_type \
                        run_never_instantiated_generic_impl_closure_naming_its_type_parameter_beside_a_module_type \
                        refuse_generic_impl_closure_capturing_self \
                        refuse_generic_impl_closure_capturing_a_pointer_to_its_type_parameter \
                        refuse_generic_impl_closure_capturing_self_beside_a_module_type \
                        refuse_generic_impl_closure_capturing_a_pointer_to_its_type_parameter_beside_a_module_type \
                        refuse_generic_fn_closure_capturing_a_pointer_to_its_type_parameter \
                        refuse_generic_fn_closure_capturing_a_value_of_its_type_parameter \
                        refuse_generic_fn_closure_capturing_a_fn_pointer_naming_its_type_parameter \
                        refuse_generic_fn_closure_capturing_a_tuple_naming_its_type_parameter \
                        refuse_generic_fn_closure_capturing_an_array_naming_its_type_parameter \
                        refuse_generic_fn_lambda_naming_its_type_parameter_beside_an_alias_of_its_name \
                        refuse_generic_fn_closure_capturing_its_type_parameter_beside_an_alias_of_its_name \
                        refuse_generic_impl_lambda_naming_its_type_parameter_before_a_later_error \
                        refuse_trait_default_lambda_naming_a_projection_through_self \
                        refuse_trait_default_lambda_naming_a_projection_through_self_never_called \
                        refuse_trait_impl_closure_naming_a_projection_through_self \
                        run_never_instantiated_generic_impl_lambda_naming_its_type_parameter \
                        refuse_generic_fn_closure_capturing_a_mutable_pointer_to_its_type_parameter \
                        refuse_generic_fn_closure_capturing_an_owning_pointer_to_its_type_parameter \
                        refuse_generic_fn_closure_capturing_a_chip_pointer_to_its_type_parameter \
                        refuse_generic_fn_closure_capturing_a_rune_of_its_type_parameter \
                        run_generic_fn_lambda_calling_a_generic_fn_returning_the_module_type \
                        run_generic_fn_closure_calling_a_generic_fn_returning_the_module_type \
                        run_generic_fn_lambda_calling_a_generic_fn_taking_the_module_type \
                        run_generic_fn_lambda_calling_a_generic_method_returning_the_module_type \
                        run_generic_fn_lambda_calling_a_static_generic_method_returning_the_module_type \
                        run_generic_impl_lambda_calling_a_generic_fn_returning_the_module_type \
                        run_generic_impl_closure_calling_a_generic_fn_returning_the_module_type \
                        run_generic_impl_lambda_calling_a_generic_impls_method_returning_the_module_type \
                        refuse_generic_method_closure_capturing_a_pointer_to_its_type_parameter \
                        refuse_generic_fn_closure_capturing_an_unannotated_local_of_its_type_parameter \
                        refuse_generic_fn_lambda_argument_given_the_module_type_its_type_parameter_names \
                        refuse_module_generic_fn_lambda_naming_its_type_parameter_beside_the_modules_type \
                        refuse_trait_default_lambda_naming_its_implementors_type_parameter_beside_a_module_type \
                        refuse_generic_fn_lambda_casting_to_its_type_parameter_beside_a_module_type \
                        refuse_generic_fn_closure_capturing_an_option_of_a_pointer_to_its_type_parameter \
                        refuse_generic_fn_closure_capturing_a_nested_option_naming_its_type_parameter \
                        refuse_trait_default_closure_naming_its_implementors_type_parameter_beside_a_module_type \
                        refuse_generic_fn_nested_lambda_sizing_its_type_parameter_beside_a_module_type \
                        refuse_generic_impl_lambda_naming_its_type_parameter_twice_and_returning_it_beside_a_module_type \
                        refuse_generic_impl_second_lambda_naming_its_type_parameter_beside_a_module_type \
                        run_generic_fn_lambda_naming_an_alias_of_the_struct_its_type_parameter_is_named_as \
                        run_generic_impl_lambda_naming_an_alias_of_the_struct_its_type_parameter_is_named_as \
                        run_generic_fn_lambda_naming_an_alias_application_whose_parameter_is_named_like_the_fns \
                        refuse_generic_fn_closure_capturing_a_fn_pointer_returning_its_type_parameter \
                        refuse_generic_fn_closure_capturing_a_tuple_whose_second_element_names_its_type_parameter \
                        refuse_generic_fn_lambda_naming_its_type_parameter_beside_a_module_type_before_an_earlier_fns_error \
                        refuse_never_called_generic_fn_unused_lambda_naming_its_type_parameter_beside_a_module_type \
                        refuse_generic_fn_local_of_an_alias_of_a_struct_given_a_pointer_to_its_type_parameter \
                        run_generic_fn_closure_capturing_an_alias_of_the_struct_its_type_parameter_is_named_as \
                        refuse_generic_impl_lambda_with_a_c_keyword_parameter \
                        refuse_generic_impl_closure_with_an_unused_by_ref_capture \
                        run_generic_impl_nested_closures_for_two_instances \
                        refuse_generic_impl_closure_calling_an_unknown_fn \
                        refuse_generic_impl_closure_parameter_of_an_unknown_type \
                        run_generic_method_closure_of_a_plain_type \
                        run_trait_default_closure_for_one_implementor \
                        refuse_trait_default_closure_for_an_implementor_not_reaching_a_private_method \
                        run_trait_default_closure_reads_a_bare_name_in_each_implementors_module \
                        refuse_trait_default_closure_bare_name_only_in_the_traits_module \
                        refuse_trait_default_closure_capturing_self \
                        run_trait_default_closure_for_a_generic_implementor \
                        run_trait_default_nested_closures_in_each_implementors_module \
                        run_trait_default_closure_beside_an_implementor_writing_the_method \
                        refuse_body_error_before_a_trait_default_closure_capturing_self \
                        refuse_generic_fn_closure_capturing_a_cyclic_alias \
                        run_trait_default_closure_never_called_beside_a_fns_closure \
                        refuse_trait_default_closure_capturing_only_self \
                        run_trait_default_closure_for_a_plain_and_a_generic_implementor_in_two_modules \
                        run_trait_default_closure_for_two_generic_implementors_in_two_modules \
                        run_trait_default_closure_for_two_generic_implementors_written_in_the_other_order \
                        run_trait_default_nested_closures_for_a_plain_and_a_generic_implementor \
                        refuse_trait_default_closure_of_a_generic_implementor_calling_another_types_private_method \
                        run_generic_fn_closure_capturing_an_alias_whose_parameter_is_named_as_another_alias \
                        refuse_trait_default_closure_capturing_a_parameter_of_type_self \
                        refuse_trait_default_closure_capturing_a_copy_of_self \
                        refuse_trait_default_closure_capturing_self_for_a_generic_implementor \
                        refuse_free_fn_closure_capturing_a_let_of_type_self \
                        run_module_lambda_calls_its_modules_alias_not_the_roots_fn \
                        run_module_lambda_calls_its_globs_fn_not_the_roots run_child_lambda_calls_its_parents_alias \
                        run_method_lambda_calls_its_modules_alias run_module_lambda_reads_its_modules_constant_alias \
                        run_root_lambda_calls_the_roots_fn_beside_a_glob \
                        run_closure_in_a_method_capturing_a_renamed_sibling \
                        run_lambda_in_a_method_with_a_parameter_named_like_a_renamed_sibling \
                        refuse_lambda_in_a_method_reading_a_renamed_destructured_name \
                        refuse_lambda_in_a_method_body_let_nested_in_its_let \
                        run_lambda_in_a_method_body_siblings_of_two_widths \
                        refuse_lambda_in_a_method_reading_the_first_of_two_renamed_destructured_names
selfhost-lambdascope: $(EXILC_BIN)
	@$(CAPTURE) check lambdascope || exit 1; \
	nr=0; nf=0; rr=0; rcc=0; rx=0; rh=0; fail=0; \
	for b in $(LAMBDASCOPE_FIXTURES); do \
	  test -f tests/lambdascope/$$b.exl || { echo "selfhost-lambdascope: MISSING tests/lambdascope/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/lambdascope/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(LAMBDASCOPE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-lambdascope: $$b is not in LAMBDASCOPE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(LAMBDASCOPE_FIXTURES); do \
	  f=tests/lambdascope/$$b.exl; exp=tests/lambdascope/$$b.expected; ref=tests/lambdascope/$$b.reference; \
	  test -s $$exp || { echo "selfhost-lambdascope: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-lambdascope: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/ls_p.c $(C_OUT)/ls_p.err $(C_OUT)/ls_run.txt $(HOST_OUT)/ls_p; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; cc-fails) rcc=$$((rcc+1));; runs) rx=$$((rx+1));; hangs) rh=$$((rh+1));; esac; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ls_p.c $$f >/dev/null 2>$(C_OUT)/ls_p.err \
	        || { echo "selfhost-lambdascope: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ls_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/ls_p.c || { echo "selfhost-lambdascope: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ls_p $(C_OUT)/ls_p.c $(SYS_HOST) \
	        || { echo "selfhost-lambdascope: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/ls_p > $(C_OUT)/ls_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ls_run.txt $$exp || { echo "selfhost-lambdascope: $$b - OUTPUT"; diff $$exp $(C_OUT)/ls_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ls_p.c $$f >/dev/null 2>$(C_OUT)/ls_p.err; \
	      test ! -f $(C_OUT)/ls_p.c || { echo "selfhost-lambdascope: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ls_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-lambdascope: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-lambdascope: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/ls_p.c $(C_OUT)/ls_p.err $(C_OUT)/ls_run.txt $(HOST_OUT)/ls_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-lambdascope: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	if [ $$rr -lt 1 ] || [ $$rx -lt 1 ]; then echo "selfhost-lambdascope: the reference refuses $$rr and runs $$rx - each verdict needs one"; exit 1; fi; \
	echo "selfhost-lambdascope: clean ($$nr run_ fixtures the port builds and runs to its expected output, $$nf refuse_ fixtures it refuses with its pinned line; the reference refuses $$rr, writes C cc refuses for $$rcc, runs $$rx and hangs on $$rh, each pinned)"

# ===== register #241 - a dot reaches through one pointer =====
#
# `p.m()` and `p.f` reach the type behind ONE pointer - `*S`, `*const S`, `own *S`
# - and a method is looked for on that type and named by it when it is missing
# (`no method 'm' on type 'S'`).  Behind two pointers the receiver is a pointer:
# the reference refuses its shape, before the arguments, and the port walked any
# depth - `pp.get()` on a `**S` was built passing `S**` as `S*`, and `pp.x` was
# written as C cc refuses.  An extern struct has fields and no methods, and its
# fields are not reached through an `own *`.  A field or a local of a type with an
# `Fn` impl is called as `f(x)` by value only.  Parity, pinned in both halves:
#   .reference  the reference's verdict: `runs` and its output, or `refuses` and
#               its first error line
#   run_*       the port's C is the reference's byte for byte, builds clean C89
#               at -O2 and its run prints .expected
#   refuse_*    the port refuses with the reference's own line (.expected) and
#               writes no C
.PHONY: selfhost-onederef
ONEDEREF_FIXTURES := refuse_argument_first_with_a_good_shape refuse_builtin_eq_through_two_ptrs_takes_its_own_type \
                      refuse_closure_through_a_ptr refuse_enum_method_through_two_ptrs \
                      refuse_extern_field_through_an_own_ptr refuse_extern_field_through_two_ptrs \
                      refuse_field_through_two_ptrs refuse_fn_ptr_field_through_two_ptrs \
                      refuse_fn_trait_field_through_a_ptr refuse_fn_trait_field_through_two_ptrs \
                      refuse_fn_trait_local_through_a_ptr refuse_fn_trait_param_through_a_ptr \
                      refuse_method_on_an_extern_struct refuse_method_on_an_extern_struct_through_a_ptr \
                      refuse_method_through_two_ptrs refuse_method_through_two_ptrs_in_a_generic_fn \
                      refuse_module_instance_method_through_two_ptrs refuse_no_field_through_two_ptrs \
                      refuse_no_method_by_value refuse_no_method_on_a_const_self \
                      refuse_no_method_on_a_module_type_through_a_ptr refuse_no_method_on_a_mut_self \
                      refuse_no_method_on_a_vec_through_a_ptr refuse_no_method_on_an_enum_through_a_ptr \
                      refuse_no_method_on_an_instance_through_a_ptr refuse_no_method_through_a_const_ptr \
                      refuse_no_method_through_a_ptr refuse_no_method_through_a_ptr_in_a_generic_fn \
                      refuse_no_method_through_a_ptr_to_an_own_ptr refuse_no_method_through_an_own_ptr \
                      refuse_no_method_through_two_ptrs refuse_shape_before_a_fn_ptr_fields_arguments \
                      refuse_shape_before_the_arguments refuse_trait_default_main_through_a_ptr \
                      refuse_vec_method_through_two_ptrs \
                      run_builtin_eq_through_two_ptrs run_field_of_a_ptr_field_through_a_ptr \
                      run_fn_ptr_field_through_a_ptr run_fn_trait_field_by_value_through_a_ptr run_fn_trait_local_by_value \
                      run_method_and_field_through_each_ptr run_one_deref_then_the_dot
selfhost-onederef: $(EXILC_BIN)
	@$(CAPTURE) check onederef || exit 1; \
	nr=0; nf=0; fail=0; \
	for b in $(ONEDEREF_FIXTURES); do \
	  test -f tests/onederef/$$b.exl || { echo "selfhost-onederef: MISSING tests/onederef/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/onederef/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(ONEDEREF_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-onederef: $$b is not in ONEDEREF_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(ONEDEREF_FIXTURES); do \
	  f=tests/onederef/$$b.exl; exp=tests/onederef/$$b.expected; ref=tests/onederef/$$b.reference; \
	  test -s $$exp || { echo "selfhost-onederef: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-onederef: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/od_p.c $(C_OUT)/od_p.err $(C_OUT)/od_run.txt $(HOST_OUT)/od_p; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/od_p.c $$f >/dev/null 2>$(C_OUT)/od_p.err \
	        || { echo "selfhost-onederef: $$b - the port REFUSED it or crashed: `grep -m1 'error:' $(C_OUT)/od_p.err`"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/od_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-onederef: $$b - the port's C is not the reference's"; echo "  md5 `md5sum < $(C_OUT)/od_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/od_p $(C_OUT)/od_p.c $(SYS_HOST) \
	        || { echo "selfhost-onederef: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/od_p > $(C_OUT)/od_run.txt 2>&1; \
	      cmp -s $(C_OUT)/od_run.txt $$exp || { echo "selfhost-onederef: $$b - OUTPUT"; diff $$exp $(C_OUT)/od_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/od_p.c $$f >/dev/null 2>$(C_OUT)/od_p.err; \
	      test ! -f $(C_OUT)/od_p.c || { echo "selfhost-onederef: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/od_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      if [ "$$want" != "$$rline" ]; then echo "selfhost-onederef: $$b - .expected is not the reference's line"; fail=1; continue; fi; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-onederef: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-onederef: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/od_p.c $(C_OUT)/od_p.err $(C_OUT)/od_run.txt $(HOST_OUT)/od_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-onederef: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-onederef: clean ($$nr run_ fixtures whose C is the reference's byte for byte, built and run to their output, $$nf refuse_ fixtures refused in the reference's own line)"

# ===== registers #250, #275-#277 and #291 - a call is checked as the reference checks it =====
#
# Every call - a fn, bare or by its path, a method, a static method, each of them
# generic or not, a call through a fn pointer (a local's or a parameter's, the
# one an extern const or an extern var holds, a struct's field) and through a
# field whose type implements an Fn* trait - is checked as the reference's
# check_call_args checks it: its arguments elaborated, its privacy and its
# arity - a callable that declares no parameter included - each argument, and
# only then a void result used as a value, refused `'h' returns void, cannot
# use as a value`, a fn named as the call writes it (`b::g`) and a field by its
# type's path (`m::S.cb`).  As a statement the same call
# runs, in every statement position of a block.  The port asked no generic arm
# and no fn pointer for a void result and wrote C that cc refuses, asked the
# others before their arity and their arguments, never counted the arguments of
# a callable that declares none, and refused a void Fn* field call as a
# statement.  Parity, pinned in both halves:
#   .reference  the reference's verdict: `runs` and its output, or `refuses` and
#               its first error line
#   run_*       the port's C is the reference's byte for byte, builds clean C89
#               at -O2 and its run prints .expected
#   refuse_*    the port refuses with the reference's own line (.expected) and
#               writes no C
.PHONY: selfhost-voidvalue
VOIDVALUE_FIXTURES := refuse_fnptr_field_of_a_module_type_by_its_arity \
                      refuse_void_extern_const_fnptr_in_a_let \
                      refuse_void_extern_fnptr_by_its_arity_first \
                      refuse_void_extern_fnptr_as_statements_then_a_later_error \
                      refuse_void_extern_fnptr_in_a_module \
                      refuse_void_extern_fnptr_in_an_operand_statement \
                      refuse_void_extern_var_fnptr_in_a_let \
                      refuse_void_extern_var_fnptr_in_println \
                      refuse_void_extern_var_fnptr_returned \
                      refuse_void_fnptr_field_by_its_arity_first refuse_void_fnptr_field_in_a_let \
                      refuse_void_fnptr_field_in_an_operand_statement \
                      refuse_void_fnptr_field_in_println refuse_void_fnptr_field_of_a_generic_type \
                      refuse_void_fnptr_field_of_a_module_type \
                      refuse_void_fnptr_field_of_a_module_type_in_its_module \
                      refuse_void_fnptr_field_returned refuse_void_fnptr_field_through_a_ptr \
                      refuse_void_fnptr_param_in_a_generic_fn \
                      refuse_void_fnptr_param_in_a_generic_method \
                      refuse_void_fnptr_param_in_a_module refuse_void_fnptr_param_returned \
                      refuse_void_local_fnptr_as_a_match_value \
                      refuse_void_local_fnptr_as_an_argument \
                      refuse_void_local_fnptr_as_an_if_value \
                      refuse_void_local_fnptr_by_its_argument_first \
                      refuse_void_local_fnptr_by_its_arity_first refuse_void_local_fnptr_in_a_let \
                      refuse_void_local_fnptr_in_a_struct_literal \
                      refuse_void_local_fnptr_in_an_operand \
                      refuse_void_local_fnptr_in_an_operand_statement \
                      refuse_void_local_fnptr_in_println run_void_fnptr_field_as_a_statement \
                      run_void_fnptr_param_as_a_statement run_void_fnptr_param_in_a_generic_method \
                      run_void_local_fnptr_as_a_statement \
                      run_void_local_fnptr_in_statement_positions \
                      refuse_void_generic_fn_in_a_let refuse_void_qualified_generic_fn_in_a_let \
                      refuse_void_generic_struct_method_in_a_let \
                      refuse_void_generic_method_in_a_let \
                      refuse_void_generic_static_method_in_a_let refuse_void_generic_fn_in_println \
                      refuse_void_generic_fn_returned refuse_void_generic_fn_in_a_sum \
                      refuse_void_prelude_method_in_a_let \
                      refuse_void_generic_struct_method_before_its_receiver \
                      refuse_void_generic_method_before_its_receiver \
                      run_void_generic_fn_as_a_statement \
                      run_void_generic_struct_method_as_a_statement \
                      run_void_generic_fn_in_match_arms run_void_generic_fn_in_if_branches \
                      refuse_void_fn_by_its_arity_first refuse_void_fn_by_its_argument_first \
                      refuse_void_qualified_fn_by_its_argument_first \
                      refuse_void_method_by_its_arity_first \
                      refuse_void_method_by_its_argument_first \
                      refuse_void_static_method_by_its_arity_first \
                      refuse_void_private_fn_by_its_privacy_first \
                      refuse_void_fn_argument_error_before_its_arity \
                      refuse_method_argument_error_before_its_arity \
                      run_void_fn_trait_field_call_as_a_statement \
                      run_void_fn_trait_field_call_through_a_pointer \
                      run_void_fn_trait_field_call_in_an_if_body \
                      run_void_fn_trait_field_call_as_a_match_arm \
                      run_void_fn_trait_field_of_a_generic_adapter \
                      run_void_fn_trait_field_of_a_concrete_adapter \
                      refuse_void_fn_trait_field_call_as_a_value \
                      refuse_fn_trait_field_call_by_its_arity \
                      refuse_fn_trait_field_call_by_its_argument \
                      refuse_generic_fn_without_parameters_given_one \
                      refuse_generic_method_with_self_alone_given_one \
                      refuse_generic_struct_method_with_self_alone_given_one \
                      refuse_generic_struct_mut_method_with_self_alone_given_one \
                      refuse_generic_static_method_without_parameters_given_one \
                      refuse_void_generic_struct_method_by_its_arity_first \
                      refuse_qualified_generic_fn_by_its_skeleton_name \
                      run_static_method_without_parameters \
                      refuse_void_static_method_by_its_argument_first \
                      refuse_void_generic_fn_by_its_argument_first \
                      refuse_void_generic_struct_method_by_its_argument_first \
                      refuse_void_generic_method_by_its_argument_first \
                      refuse_void_generic_static_method_by_its_argument_first \
                      refuse_void_private_generic_fn_by_its_privacy_first \
                      refuse_void_private_generic_static_method_by_its_privacy_first \
                      run_void_qualified_generic_fn_as_a_statement \
                      run_void_generic_static_method_as_a_statement \
                      run_void_generic_method_as_a_statement \
                      refuse_relative_generic_fn_argument_by_its_written_path \
                      refuse_free_as_a_lambdas_result \
                      refuse_free_as_a_lets_value \
                      refuse_free_as_a_value_before_a_later_error \
                      refuse_free_as_a_value_by_its_argument \
                      refuse_free_as_a_value_by_its_arity \
                      refuse_free_as_a_value_fns_trailing_value \
                      refuse_free_as_a_value_if_branch \
                      refuse_free_as_a_value_match_arm \
                      refuse_free_as_an_argument \
                      refuse_free_as_an_operand \
                      refuse_free_assigned \
                      refuse_free_in_a_condition \
                      refuse_free_in_a_tuple \
                      refuse_free_printed \
                      refuse_free_returned \
                      refuse_free_returned_from_a_generic_instance \
                      refuse_free_returned_from_a_method \
                      refuse_free_returned_from_a_module_fn \
                      refuse_main_returns_a_comparison \
                      refuse_main_returns_an_i8_local \
                      refuse_main_returns_bool \
                      refuse_main_returns_from_a_match_arm \
                      refuse_main_returns_from_a_while \
                      refuse_main_returns_null \
                      refuse_main_returns_option \
                      refuse_main_returns_pointer \
                      refuse_main_returns_str \
                      refuse_main_returns_struct \
                      refuse_main_returns_tuple \
                      refuse_main_returns_u8 \
                      refuse_trait_default_named_main_returns_bool \
                      refuse_try_in_main \
                      refuse_value_returned_from_a_void_fn_before_a_later_error \
                      refuse_value_returned_from_a_void_fn_bool \
                      refuse_value_returned_from_a_void_fn_in_an_if \
                      refuse_value_returned_from_a_void_fn_int \
                      refuse_value_returned_from_a_void_fn_null \
                      refuse_value_returned_from_a_void_fn_option \
                      refuse_value_returned_from_a_void_fn_pointer \
                      refuse_value_returned_from_a_void_fn_str \
                      refuse_value_returned_from_a_void_fn_struct \
                      refuse_value_returned_from_a_void_generic_instance \
                      refuse_value_returned_from_a_void_method \
                      refuse_value_returned_from_a_void_static_method \
                      refuse_value_returned_from_a_void_trait_default \
                      refuse_view_named_main \
                      run_bare_return_from_a_void_fn \
                      run_free_as_a_statement \
                      run_free_as_a_void_fns_trailing_statement \
                      run_free_as_mains_trailing_statement \
                      run_free_deferred \
                      run_free_in_statement_if_branches \
                      run_free_in_statement_match_arms \
                      run_main_bare_return \
                      run_main_returns_a_value_if \
                      run_main_returns_an_int_cast \
                      run_main_returns_its_status \
                      run_main_trailing_call_is_a_statement \
                      run_void_generic_never_instantiated_returning_its_parameter \
                      refuse_prelude_vec_length_given_one \
                      refuse_prelude_vec_with_capacity_given_one \
                      refuse_prelude_vec_with_capacity_given_three \
                      refuse_prelude_vec_as_slice_given_one \
                      refuse_prelude_slice_length_given_one \
                      refuse_prelude_vec_iter_given_one \
                      refuse_prelude_stringbuilder_push_int_given_none \
                      refuse_prelude_stringbuilder_length_given_one \
                      refuse_prelude_stringbuilder_push_int_of_a_bool \
                      refuse_prelude_stringbuilder_with_capacity_given_one \
                      refuse_prelude_str_length_given_two \
                      refuse_prelude_str_eq_given_one \
                      refuse_prelude_stringbuilder_push_int_given_two_as_value
selfhost-voidvalue: $(EXILC_BIN)
	@$(CAPTURE) check voidvalue || exit 1; \
	nr=0; nf=0; fail=0; \
	for b in $(VOIDVALUE_FIXTURES); do \
	  test -f tests/voidvalue/$$b.exl || { echo "selfhost-voidvalue: MISSING tests/voidvalue/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/voidvalue/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(VOIDVALUE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-voidvalue: $$b is not in VOIDVALUE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(VOIDVALUE_FIXTURES); do \
	  f=tests/voidvalue/$$b.exl; exp=tests/voidvalue/$$b.expected; ref=tests/voidvalue/$$b.reference; \
	  test -s $$exp || { echo "selfhost-voidvalue: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-voidvalue: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/vv_p.c $(C_OUT)/vv_p.err $(C_OUT)/vv_run.txt $(HOST_OUT)/vv_p; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/vv_p.c $$f >/dev/null 2>$(C_OUT)/vv_p.err \
	        || { echo "selfhost-voidvalue: $$b - the port REFUSED it or crashed: `grep -m1 'error:' $(C_OUT)/vv_p.err`"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/vv_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-voidvalue: $$b - the port's C is not the reference's"; echo "  md5 `md5sum < $(C_OUT)/vv_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/vv_p $(C_OUT)/vv_p.c $(SYS_HOST) \
	        || { echo "selfhost-voidvalue: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/vv_p > $(C_OUT)/vv_run.txt 2>&1; \
	      cmp -s $(C_OUT)/vv_run.txt $$exp || { echo "selfhost-voidvalue: $$b - OUTPUT"; diff $$exp $(C_OUT)/vv_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/vv_p.c $$f >/dev/null 2>$(C_OUT)/vv_p.err; \
	      test ! -f $(C_OUT)/vv_p.c || { echo "selfhost-voidvalue: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/vv_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      if [ "$$want" != "$$rline" ]; then echo "selfhost-voidvalue: $$b - .expected is not the reference's line"; fail=1; continue; fi; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-voidvalue: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-voidvalue: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/vv_p.c $(C_OUT)/vv_p.err $(C_OUT)/vv_run.txt $(HOST_OUT)/vv_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-voidvalue: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-voidvalue: clean ($$nr run_ fixtures whose C is the reference's byte for byte, built and run to their output, a void call through a fn pointer, a generic arm or a field implementing an Fn* trait as a statement; $$nf refuse_ fixtures refused in the reference's own line, a void result of any call arm used as a value after its arguments, its privacy and its arity, an argument naming its callee as the call writes it, a callable that declares no parameter given one, and a void call through a local's, an extern's or a field's fn pointer used as a value, or its arity or argument first)"

# ===== selfhost-runtime - the runtime file the driver links (#447) =====
#
# A program whose C calls the seam gets the target's runtime file from the
# driver: under $EXILE_RUNTIME when it is set, else in runtime/ of the working
# directory, else in runtime/ beside the binary; none when the C calls no seam,
# when a --link names a file of that name, or under --no-runtime (the --link
# files define the seam). Each case is a command line of tools/runtime_answer.sh;
# its answer is written by hand in tests/runtime/<case>.expected.
RUNTIME_CASES := counting_stub_beside_the_runtime counting_stub_with_no_runtime \
                 no_seam_looks_for_no_runtime runtime_beside_the_binary \
                 runtime_from_the_variable_first \
                 runtime_in_the_working_directory_before_the_binarys runtime_named_by_a_link \
                 runtime_nowhere_through_the_path runtime_variable_without_the_file \
                 seam_runs_without_a_link seam_with_its_runtime_linked

# The same for `--target amiga` (runtime/sys_amiga.c), each binary run under
# vamos - a prerequisite of selfhost-amiga, which needs the cross toolchain.
RUNTIME_AMIGA_CASES := amiga_no_seam_looks_for_no_runtime amiga_runtime_variable_without_the_file \
                       amiga_seam_runs_without_a_link \
                       amiga_seam_with_its_runtime_linked
.PHONY: selfhost-runtime-amiga
selfhost-runtime-amiga: $(EXILC_BIN)
	@if [ ! -x $(AMIGA_GCC) ]; then echo "selfhost-runtime-amiga: MISSING cross toolchain ($(AMIGA_GCC)) - run 'make toolchain'"; exit 1; fi; \
	command -v vamos >/dev/null 2>&1 || { echo "selfhost-runtime-amiga: vamos not on PATH"; exit 1; }; \
	mkdir -p $(C_OUT); \
	test -s tools/runtime_answer.sh || { echo "selfhost-runtime-amiga: MISSING tools/runtime_answer.sh"; exit 1; }; \
	n=0; fail=0; \
	for c in $(RUNTIME_AMIGA_CASES); do \
	  exp=tests/runtime/$$c.expected; \
	  test -s $$exp || { echo "selfhost-runtime-amiga: MISSING/EMPTY $$exp - a case compared against nothing reads as clean"; fail=1; continue; }; \
	  rm -f $(C_OUT)/rta_ans; \
	  EXILE_TOOLCHAIN=$(TOOLCHAIN_PREFIX) sh tools/runtime_answer.sh $(EXILC_BIN) $$c > $(C_OUT)/rta_ans; \
	  n=$$((n+1)); \
	  cmp -s $(C_OUT)/rta_ans $$exp || { echo "selfhost-runtime-amiga: $$c - the driver's answer is not the rule's"; diff $$exp $(C_OUT)/rta_ans | head -6; fail=1; }; \
	done; \
	rm -f $(C_OUT)/rta_ans; \
	test $$n -ge 1 || { echo "selfhost-runtime-amiga: no case walked"; fail=1; }; \
	test $$fail -eq 0 || exit 1; \
	echo "selfhost-runtime-amiga: clean ($$n cases - runtime/sys_amiga.c linked by the driver where the C calls the seam, once beside a --link of it, a named line where the variable holds none, nothing looked for without a seam; each binary run under vamos)"
# The C of a program under every -O the m68k compiler has, run under vamos: whoever
# gives our C to m68k-amigaos-gcc gives it an -O of their own.  Three programs, each a
# fault the compiler of 2026-03 had and the driver, which passes no -O, never showed.
# -fno-inline because the faults need the call to stay one.  The files of a run bear
# its process number, so none of an earlier one is read.  A prerequisite of
# selfhost-amiga, which needs the cross toolchain.
AMIGA_OPT_ROWS   := run_a_parameter_stored_twice run_a_step_after_a_match run_counters_set_back
AMIGA_OPT_LEVELS := -O0 -O1 -O2 -O3 -Os
.PHONY: selfhost-amiga-opt
selfhost-amiga-opt: $(EXILC_BIN)
	@if [ ! -x $(AMIGA_GCC) ]; then echo "selfhost-amiga-opt: MISSING cross toolchain ($(AMIGA_GCC)) - run 'make toolchain'"; exit 1; fi; \
	command -v vamos >/dev/null 2>&1 || { echo "selfhost-amiga-opt: vamos not on PATH"; exit 1; }; \
	mkdir -p $(C_OUT) $(AMIGA_OUT); n=0; fail=0; w=$(C_OUT)/amopt.$$$$; \
	for f in tests/amigaopt/*.exl; do \
	  case " $(AMIGA_OPT_ROWS) " in *" `basename $$f .exl` "*) ;; *) echo "selfhost-amiga-opt: $$f is not in AMIGA_OPT_ROWS - nothing would walk it"; fail=1;; esac; \
	done; \
	for c in $(AMIGA_OPT_ROWS); do \
	  f=tests/amigaopt/$$c.exl; exp=tests/amigaopt/$$c.expected; \
	  test -s $$f && test -s $$exp || { echo "selfhost-amiga-opt: MISSING/EMPTY $$f or $$exp"; fail=1; continue; }; \
	  $(EXILC_BIN) --target c --c-out $$w.$$c.c $$f >/dev/null && test -s $$w.$$c.c || { echo "selfhost-amiga-opt: $$c - no C"; fail=1; continue; }; \
	  for o in $(AMIGA_OPT_LEVELS); do for i in "" -fno-inline; do \
	    $(AMIGA_GCC) $$o $$i -noixemul -w -o $$w.$$c$$o$$i $$w.$$c.c || { echo "selfhost-amiga-opt: $$c $$o $$i does not build"; fail=1; continue; }; \
	    out="`vamos -s 64 $$w.$$c$$o$$i </dev/null 2>&1 | tr -d '\r'`"; n=$$((n+1)); \
	    if [ "$$out" != "`cat $$exp`" ]; then echo "selfhost-amiga-opt: $$c $$o $$i printed [`echo $$out`], and it should [`echo \`cat $$exp\``]"; fail=1; fi; \
	  done; done; \
	done; \
	test $$n -ge 1 || { echo "selfhost-amiga-opt: no program run"; fail=1; }; \
	test $$fail -eq 0 || exit 1; \
	echo "selfhost-amiga-opt: clean ($$n runs - $(words $(AMIGA_OPT_ROWS)) programs under each of $(AMIGA_OPT_LEVELS), with and without -fno-inline, print under vamos what they should)"
.PHONY: selfhost-runtime
selfhost-runtime: $(EXILC_BIN)
	@mkdir -p $(C_OUT); \
	test -s tools/runtime_answer.sh || { echo "selfhost-runtime: MISSING tools/runtime_answer.sh"; exit 1; }; \
	for f in tests/runtime/seam.exl tests/runtime/noseam.exl tests/runtime/counted_stub.c tests/runtime/dummy/sys_host.c; do \
	  test -s $$f || { echo "selfhost-runtime: MISSING/EMPTY $$f"; exit 1; }; \
	done; \
	for e in tests/runtime/*.expected; do \
	  c=`basename $$e .expected`; \
	  case " $(RUNTIME_CASES) $(RUNTIME_AMIGA_CASES) " in *" $$c "*) ;; *) echo "selfhost-runtime: $$c is in neither RUNTIME_CASES nor RUNTIME_AMIGA_CASES - nothing would walk it"; exit 1;; esac; \
	done; \
	n=0; fail=0; \
	for c in $(RUNTIME_CASES); do \
	  exp=tests/runtime/$$c.expected; \
	  test -s $$exp || { echo "selfhost-runtime: MISSING/EMPTY $$exp - a case compared against nothing reads as clean"; fail=1; continue; }; \
	  rm -f $(C_OUT)/rt_ans; \
	  sh tools/runtime_answer.sh $(EXILC_BIN) $$c > $(C_OUT)/rt_ans; \
	  n=$$((n+1)); \
	  cmp -s $(C_OUT)/rt_ans $$exp || { echo "selfhost-runtime: $$c - the driver's answer is not the rule's"; diff $$exp $(C_OUT)/rt_ans | head -6; fail=1; }; \
	done; \
	rm -f $(C_OUT)/rt_ans; \
	test $$n -ge 1 || { echo "selfhost-runtime: no case walked"; fail=1; }; \
	test $$fail -eq 0 || exit 1; \
	echo "selfhost-runtime: clean ($$n cases - where the driver takes the runtime file the seam a program calls is defined in: the variable, the working directory, beside the binary; none without a seam, beside a --link of its name or under --no-runtime)"

# ===== register #168 - one evaluator folds every constant =====
#
# A `const` folds once, by its absolute path, as the reference's `eval_consts`
# folds it: an integer - a cast truncated to its width, the reference's 63 bits
# wide - a bool, or a C expression cc computes for a `size_of` and anything built
# from one; a name in its value is the constant the scope walk finds from its own
# module, declared before it or after.  Its `#define`, the array sizes and the
# repeat counts read that one value, and every refusal is the reference's, in its
# order: every type first, the left operand before the right, a cycle by its
# path, a fit against any declared type.  The port had three evaluators keyed by
# the bare name, which answered 0 for what they did not know.  Parity, pinned in
# both halves:
#   .reference  the reference's verdict: `runs` and its output, or `refuses` and
#               its first error line
#   run_*       the port's C is the reference's byte for byte, builds clean C89
#               at -O2 and its run prints .expected
#   refuse_*    the port refuses with the reference's own line (.expected) and
#               writes no C
.PHONY: selfhost-consteval
CONSTEVAL_FIXTURES := refuse_bool_equals_integer refuse_bool_qualified_in_an_int \
                      refuse_c_short_too_big refuse_c_uchar_too_big refuse_call_is_no_constant \
                      refuse_cast_type_before_a_division_by_zero \
                      refuse_cast_type_before_an_unknown_value refuse_cast_type_before_its_value \
                      refuse_cycle_in_a_module refuse_cycle_in_a_module_beside_a_root_name \
                      refuse_cycle_qualified refuse_cycle_through_paths \
                      refuse_division_by_a_zero_constant \
                      refuse_division_by_constant_arithmetic_at_zero refuse_division_by_zero \
                      refuse_enum_variant_is_no_constant refuse_fit_of_a_cast_sum \
                      refuse_fit_of_a_module_constant refuse_fit_of_the_modules_constant \
                      refuse_fit_qualified refuse_fit_through_a_path \
                      refuse_index_cast_constant_past_an_arrays_end \
                      refuse_index_constant_arithmetic_past_an_arrays_end \
                      refuse_index_constant_past_an_arrays_end \
                      refuse_index_constant_past_an_inner_arrays_end \
                      refuse_index_constant_written_past_an_arrays_end \
                      refuse_index_len_of_the_array \
                      refuse_index_module_constant_past_an_arrays_end \
                      refuse_index_named_constant_past_an_arrays_end \
                      refuse_index_negative_constant refuse_integer_equals_bool \
                      refuse_integer_in_a_bool refuse_left_operand_first refuse_length_of_an_array \
                      refuse_modulo_by_a_modules_zero_constant \
                      refuse_modulo_by_zero refuse_negated_minimum_names_its_value \
                      refuse_negative_c_ulong refuse_negative_cast_to_c_ulong_does_not_fit \
                      refuse_order_of_two_bools refuse_repeat_count_negative_constant \
                      refuse_repeat_count_of_a_bool refuse_repeat_count_unknown_name \
                      refuse_shift_past_63_bits refuse_size_bool_through_a_path refuse_size_cast \
                      refuse_size_division_by_zero refuse_size_enum_variant \
                      refuse_size_in_a_constants_type refuse_size_left_operand_first \
                      refuse_size_logic refuse_size_modulo_by_a_zero_constant \
                      refuse_size_negated_minimum refuse_size_negative_constant refuse_size_sizeof \
                      refuse_size_sizeof_constant_through_a_path refuse_size_unknown_path \
                      refuse_sizeof_array_sized_by_a_constant refuse_sizeof_plus_a_bool \
                      refuse_slice_end_past_an_arrays_end \
                      refuse_slice_inclusive_end_past_an_arrays_end refuse_slice_negative_start \
                      refuse_slice_start_past_its_end \
                      refuse_string_is_no_constant refuse_types_before_values \
                      refuse_unknown_module_path refuse_unknown_path refuse_unknown_qualified \
                      refuse_variant_as_a_constants_value run_division_by_a_nonzero_constant \
                      run_index_cast_truncated_inside_an_array run_index_computed_stays_unchecked \
                      run_index_constants_inside_an_array run_index_len_minus_one \
                      run_index_local_shadowing_a_constant \
                      run_index_module_constant_inside_an_array \
                      run_name_absolute_path \
                      run_name_bool_constant_of_a_module run_name_declared_later \
                      run_name_in_a_later_module run_name_nearer_than_the_roots \
                      run_name_of_a_cast_constant run_name_of_a_parents_child \
                      run_name_of_a_sizeof_constant run_name_private_to_its_module \
                      run_name_relative_path run_name_two_modules_of_one_name \
                      run_repeat_absolute_path run_repeat_absolute_path_at_the_root \
                      run_repeat_bitnot run_repeat_cast_constant run_repeat_childs_constant \
                      run_repeat_count_declared_later run_repeat_count_expression_of_a_constant \
                      run_repeat_count_of_the_modules_constant run_repeat_derived_constant \
                      run_repeat_derived_constant_at_the_root run_repeat_nearer_than_the_roots \
                      run_shift_to_bit_63_wraps_to_zero run_size_absolute_path \
                      run_size_absolute_path_at_the_root run_size_bare_name_of_two_modules \
                      run_size_bitnot run_size_cast_constant run_size_childs_constant \
                      run_size_derived_constant run_size_in_a_signature_absolute_path \
                      run_size_in_a_signature_bitnot run_size_in_a_signature_cast_constant \
                      run_size_in_a_signature_childs_constant \
                      run_size_in_a_signature_derived_constant run_size_nearer_than_the_roots \
                      run_size_relative_derived run_size_relative_path \
                      run_sizeof_and_an_integer_is_a_c_expression run_slice_bounds_inside_an_array \
                      run_value_absolute_path_plus_one \
                      run_value_bare_name_of_two_modules run_value_bitnot_of_a_sizeof \
                      run_value_bool_declared_later run_value_cast_mask run_value_cast_of_a_sizeof \
                      run_value_cast_to_a_c_int_keeps_it run_value_cast_truncates_to_u8 \
                      run_value_cast_truncation run_value_cast_twice run_value_cast_used_in_a_body \
                      run_value_cast_used_in_an_expression run_value_cast_wraps_to_i32 \
                      run_value_cast_wraps_to_i8 run_value_child_constant_beside_a_root_fn \
                      run_value_childs_constant run_value_forward_reference \
                      run_value_later_modules_constant run_value_module_constant_of_its_own \
                      run_value_negated_sizeof run_value_negative_cast \
                      run_value_negative_cast_to_u16 run_value_of_the_modules_constant \
                      run_value_one_name_in_two_modules run_value_qualified_reference \
                      run_value_sizeof_a_module_struct run_value_sizeof_a_pointer \
                      run_value_sizeof_a_pointer_to_a_tuple run_value_sizeof_a_struct \
                      run_value_sizeof_an_array_the_program_holds run_value_sizeof_compared \
                      run_value_sizeof_divided run_value_sizeof_int run_value_sizeof_long \
                      run_value_sizeof_shifted run_value_sizeof_times_a_cast \
                      run_value_sizeof_times_a_literal
selfhost-consteval: $(EXILC_BIN)
	@$(CAPTURE) check consteval || exit 1; \
	nr=0; nf=0; fail=0; \
	for b in $(CONSTEVAL_FIXTURES); do \
	  test -f tests/consteval/$$b.exl || { echo "selfhost-consteval: MISSING tests/consteval/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/consteval/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(CONSTEVAL_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-consteval: $$b is not in CONSTEVAL_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(CONSTEVAL_FIXTURES); do \
	  f=tests/consteval/$$b.exl; exp=tests/consteval/$$b.expected; ref=tests/consteval/$$b.reference; \
	  test -s $$exp || { echo "selfhost-consteval: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-consteval: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/ce_p.c $(C_OUT)/ce_p.err $(C_OUT)/ce_run.txt $(HOST_OUT)/ce_p; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ce_p.c $$f >/dev/null 2>$(C_OUT)/ce_p.err \
	        || { echo "selfhost-consteval: $$b - the port REFUSED it or crashed: `grep -m1 'error:' $(C_OUT)/ce_p.err`"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/ce_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-consteval: $$b - the port's C is not the reference's"; echo "  md5 `md5sum < $(C_OUT)/ce_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ce_p $(C_OUT)/ce_p.c $(SYS_HOST) \
	        || { echo "selfhost-consteval: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/ce_p > $(C_OUT)/ce_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ce_run.txt $$exp || { echo "selfhost-consteval: $$b - OUTPUT"; diff $$exp $(C_OUT)/ce_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ce_p.c $$f >/dev/null 2>$(C_OUT)/ce_p.err; \
	      test ! -f $(C_OUT)/ce_p.c || { echo "selfhost-consteval: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ce_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      if [ "$$want" != "$$rline" ]; then echo "selfhost-consteval: $$b - .expected is not the reference's line"; fail=1; continue; fi; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-consteval: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-consteval: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/ce_p.c $(C_OUT)/ce_p.err $(C_OUT)/ce_run.txt $(HOST_OUT)/ce_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-consteval: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-consteval: clean ($$nr run_ fixtures whose C is the reference's byte for byte, built and run to their output, a constant's value, a size or a repeat count folded as the reference folds it; $$nf refuse_ fixtures refused in the reference's own line, in its order)"

# ===== registers #270 and #283 - a constant where the reference has none yet =====
#
# The reference resolves a struct's fields, an enum's and a view's payloads, an
# extern var's and an extern const's type, an extern struct's fields and a
# trait's signatures before its constants fold, so a constant named in an array
# size there is unknown to it; and it resolves a constant's own types without
# its extern tables, so an `extern type` or an `extern struct` is unknown in a
# constant.  The port reads both as it reads them anywhere else - the user's
# decisions (register #270, #283): a size by the one evaluator, as a local array
# type in the same module reads it - an extern's in its `mod raw`, though its
# type names are read from the root - and a constant of an `extern type` bounded
# as an i32 literal there is.  Pinned in both halves:
#   .reference  the reference's verdict: `runs` and its output, or `refuses` and
#               its first error line
#   div_*       the reference refuses; the port's C builds clean C89 at -O2 and
#               its run prints .expected, which the size it read decides; with a
#               .cdecl, an extern declared and not used, the port's C holds that
#               one line, the declaration sized as it read the size
#   divline_*   both refuse, each in its own line: the port's in .expected - what
#               its reading refuses where the reference knows no constant, or,
#               for an extern no program here can link, the type the port gave
#               it, the size it read written in the line
#   run_*       both run, the port's C the reference's byte for byte - where the
#               reference does read the constant
.PHONY: selfhost-constsite
CONSTSITE_FIXTURES := div_cast_to_an_extern_type div_constant_of_an_extern_type \
                      div_constant_of_an_extern_type_used div_enum_payload_of_a_module \
                      div_enum_payload_sized_by_a_cast_constant \
                      div_enum_payload_sized_by_a_constant_declared_later \
                      div_enum_payload_sized_by_a_derived_constant \
                      div_enum_payload_sized_by_a_root_constant \
                      div_enum_payload_sized_by_an_absolute_path \
                      div_enum_payload_sized_by_an_expression div_enum_struct_variant_field \
                      div_extern_const_declared_by_a_root_constant \
                      div_extern_const_declared_by_its_modules_constant \
                      div_extern_const_declared_by_its_modules_constant_over_the_roots \
                      div_extern_var_declared_by_a_root_constant \
                      div_extern_var_declared_by_its_modules_constant \
                      div_extern_var_declared_by_its_modules_constant_over_the_roots \
                      div_generic_enum_payload div_generic_struct_field_beside_its_parameter \
                      div_negative_constant_of_an_extern_type div_sizeof_an_extern_struct \
                      div_sizeof_an_extern_type div_struct_field_by_a_use_alias \
                      div_struct_field_nested_arrays div_struct_field_never_built \
                      div_struct_field_of_a_module_by_a_relative_path \
                      div_struct_field_of_a_module_by_a_root_constant \
                      div_struct_field_of_a_module_nearer_than_the_roots \
                      div_struct_field_of_a_module_sized_by_its_constant \
                      div_struct_field_of_a_type_alias div_struct_field_pointer_to_an_array \
                      div_struct_field_sized_by_a_cast_constant \
                      div_struct_field_sized_by_a_constant_declared_later \
                      div_struct_field_sized_by_a_derived_constant \
                      div_struct_field_sized_by_a_root_constant \
                      div_struct_field_sized_by_an_absolute_path \
                      div_struct_field_sized_by_an_expression div_struct_field_tuple_element \
                      div_trait_method_return_sized_by_a_constant \
                      div_trait_signature_sized_by_a_constant \
                      div_view_payload_its_modules_constant_over_the_roots \
                      div_view_payload_sized_by_a_root_constant \
                      div_view_payload_sized_by_its_modules_constant \
                      divline_constant_of_an_extern_struct \
                      divline_extern_const_its_modules_constant_over_the_roots \
                      divline_extern_const_sized_by_a_root_constant \
                      divline_extern_const_sized_by_its_modules_constant \
                      divline_extern_struct_field_its_modules_constant_over_the_roots \
                      divline_extern_struct_field_sized_by_a_root_constant \
                      divline_extern_struct_field_sized_by_its_modules_constant \
                      divline_extern_type_constant_past_i32 divline_extern_var_in_a_nested_module \
                      divline_extern_var_its_modules_constant_over_the_roots \
                      divline_extern_var_sized_by_a_cast_constant \
                      divline_extern_var_sized_by_a_constant_declared_later \
                      divline_extern_var_sized_by_a_derived_constant \
                      divline_extern_var_sized_by_a_root_constant \
                      divline_extern_var_sized_by_an_absolute_path \
                      divline_extern_var_sized_by_an_expression \
                      divline_extern_var_sized_by_its_modules_constant \
                      divline_generic_struct_field_of_its_parameter \
                      divline_struct_field_size_mismatch \
                      divline_struct_field_sized_by_a_bool_constant \
                      divline_struct_field_sized_by_a_sizeof_constant \
                      divline_struct_field_sized_zero run_extern_fn_parameter_sized_by_a_constant \
                      run_extern_fn_return_sized_by_a_constant \
                      run_method_signature_sized_by_a_constant run_type_alias_sized_by_a_constant
selfhost-constsite: $(EXILC_BIN)
	@$(CAPTURE) check constsite || exit 1; \
	nd=0; nl=0; nr=0; fail=0; \
	for b in $(CONSTSITE_FIXTURES); do \
	  test -f tests/constsite/$$b.exl || { echo "selfhost-constsite: MISSING tests/constsite/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/constsite/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(CONSTSITE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-constsite: $$b is not in CONSTSITE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for c in tests/constsite/*.cdecl; do \
	  test -f "$$c" || continue; b=`basename $$c .cdecl`; \
	  case "$$b" in div_*) ;; *) echo "selfhost-constsite: $$c - a .cdecl beside a row that writes no C"; exit 1;; esac; \
	  test -f tests/constsite/$$b.exl || { echo "selfhost-constsite: $$c has no row - nothing would read it"; exit 1; }; \
	  test -s $$c && test `wc -l < $$c` -eq 1 || { echo "selfhost-constsite: $$c must hold one line - an empty one matches any C"; exit 1; }; \
	done; \
	ncd=0; \
	for b in $(CONSTSITE_FIXTURES); do \
	  f=tests/constsite/$$b.exl; exp=tests/constsite/$$b.expected; ref=tests/constsite/$$b.reference; \
	  test -s $$exp || { echo "selfhost-constsite: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-constsite: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/cs_p.c $(C_OUT)/cs_p.err $(C_OUT)/cs_run.txt $(HOST_OUT)/cs_p; \
	  case "$$b" in \
	    div_*) \
	      nd=$$((nd+1)); \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-constsite: $$b - a div_ row the reference does not refuse"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/cs_p.c $$f >/dev/null 2>$(C_OUT)/cs_p.err \
	        || { echo "selfhost-constsite: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/cs_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/cs_p.c || { echo "selfhost-constsite: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/cs_p $(C_OUT)/cs_p.c $(SYS_HOST) \
	        || { echo "selfhost-constsite: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/cs_p > $(C_OUT)/cs_run.txt 2>&1; \
	      cmp -s $(C_OUT)/cs_run.txt $$exp || { echo "selfhost-constsite: $$b - OUTPUT"; diff $$exp $(C_OUT)/cs_run.txt | head -4; fail=1; continue; }; \
	      if [ -f tests/constsite/$$b.cdecl ]; then \
	        ncd=$$((ncd+1)); \
	        grep -qxF -f tests/constsite/$$b.cdecl $(C_OUT)/cs_p.c \
	          || { echo "selfhost-constsite: $$b - the port's C does not declare `cat tests/constsite/$$b.cdecl`"; grep '^extern' $(C_OUT)/cs_p.c | head -3; fail=1; continue; }; \
	      fi; \
	      ;; \
	    divline_*) \
	      nl=$$((nl+1)); \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-constsite: $$b - a divline_ row the reference does not refuse"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/cs_p.c $$f >/dev/null 2>$(C_OUT)/cs_p.err; \
	      test ! -f $(C_OUT)/cs_p.c || { echo "selfhost-constsite: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/cs_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      if [ "$$want" = "$$rline" ]; then echo "selfhost-constsite: $$b - .expected is the reference's line: no divergence, a refuse_ row elsewhere"; fail=1; continue; fi; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-constsite: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/cs_p.c $$f >/dev/null 2>$(C_OUT)/cs_p.err \
	        || { echo "selfhost-constsite: $$b - the port REFUSED it or crashed: `grep -m1 'error:' $(C_OUT)/cs_p.err`"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/cs_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-constsite: $$b - the port's C is not the reference's"; echo "  md5 `md5sum < $(C_OUT)/cs_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/cs_p $(C_OUT)/cs_p.c $(SYS_HOST) \
	        || { echo "selfhost-constsite: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/cs_p > $(C_OUT)/cs_run.txt 2>&1; \
	      cmp -s $(C_OUT)/cs_run.txt $$exp || { echo "selfhost-constsite: $$b - OUTPUT"; diff $$exp $(C_OUT)/cs_run.txt | head -4; fail=1; }; \
	      ;; \
	    *) echo "selfhost-constsite: $$b has no class prefix (div_, divline_ or run_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/cs_p.c $(C_OUT)/cs_p.err $(C_OUT)/cs_run.txt $(HOST_OUT)/cs_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nd -lt 1 ] || [ $$nl -lt 1 ] || [ $$nr -lt 1 ] || [ $$ncd -lt 1 ]; then echo "selfhost-constsite: $$nd div_ ($$ncd with a .cdecl), $$nl divline_ and $$nr run_ fixtures - each needs one"; exit 1; fi; \
	echo "selfhost-constsite: clean ($$nd div_ fixtures the reference refuses and the port runs to its output, $$ncd of them declaring an extern its .cdecl pins - a constant in a struct field's, an enum or a view payload's or a trait signature's size, an extern type in a constant; $$nl divline_ fixtures both refuse, the port in its own reading's line - an extern var's, an extern const's and an extern struct field's size read in the extern's module; $$nr run_ fixtures where both read the constant, the port's C the reference's)"

# ===== registers #281 and #289 - where a declaration's names resolve =====
#
# The reference flattens an impl's methods into a module at the type's path, so
# a method written anywhere resolves its names from its type's module.  The
# port resolves them where the impl is written, as a fn written there does - a
# call, a constant's value, a type, a size, and what is private to a module; the
# type's own private methods stay its impls' (the user's decisions, register
# #281).  An impl inside its type's module is the reference's, and so is what
# both read from the impl's module: a trait's signature.  Beside them, what the
# port reads from where without a divergence (register #289): a method's
# signature and a view's parameter and body from their module, and an extern's
# type names from its own (#626).  Both halves of every fixture are pinned:
#   .reference  the reference's verdict: `runs` and its output, `refuses` and its
#               first error line, or `cc-fails` and its C's first cc error
#   div_*       the port's C builds clean C89 at -O2 and its run prints
#               .expected, where the reference refuses or prints another output
#   divline_*   the port refuses with the line in .expected and writes no C,
#               where the reference runs or refuses with another line
#   run_*       both run, the port's C the reference's byte for byte, and its run
#               prints .expected, the reference's output
#   refuse_*    both refuse, the port with the reference's line, and no C
.PHONY: selfhost-declscope
DECLSCOPE_FIXTURES := div_generic_root_impl_value div_module_impl_calls_the_helper_beside_it \
                      div_module_impl_lambda_value div_module_impl_of_a_root_type_value \
                      div_module_impl_private_fn_beside_it_by_its_path \
                      div_module_impl_private_module_beside_it \
                      div_module_impl_private_rune_beside_it_by_its_path \
                      div_module_impl_private_struct_beside_it \
                      div_module_impl_static_method_through_its_private_module \
                      div_root_impl_bare_call_finds_the_roots_fn div_root_impl_relative_call \
                      div_root_impl_relative_module_path div_root_impl_relative_path_value \
                      div_root_impl_static_call_by_a_bare_type div_root_impl_static_method_value \
                      div_root_impl_value_read div_trait_default_in_the_traits_module_size \
                      div_trait_default_in_the_traits_module_value \
                      div_trait_signature_constant_of_the_module \
                      div_trait_signature_constant_read_from_the_impls_module \
                      divline_generic_root_impl_private_struct divline_generic_root_impl_size \
                      divline_module_impl_private_struct_of_the_types_module \
                      divline_module_impl_size divline_root_impl_bare_fn_of_the_types_module \
                      divline_root_impl_constant_only_the_types_module_has \
                      divline_root_impl_enum_variant_of_the_types_module \
                      divline_root_impl_of_an_enum_size \
                      divline_root_impl_private_module_of_the_types_module \
                      divline_root_impl_private_rune_of_the_types_module \
                      divline_root_impl_private_struct_of_the_types_module \
                      divline_root_impl_relative_path_size divline_root_impl_repeat_count \
                      divline_root_impl_signature_type_of_the_types_module \
                      divline_root_impl_size_constant_only_the_types_module_has \
                      divline_root_impl_size_in_the_signature divline_root_impl_static_method_size \
                      divline_root_impl_static_method_through_a_private_module \
                      divline_root_impl_struct_literal_of_the_types_module \
                      divline_root_impl_typed_let divline_root_trait_impl_size \
                      divline_root_trait_signature_constant_read_from_the_impls_module \
                      divline_trait_bound_signature_constant_read_from_the_impls_module \
                      divline_trait_signature_constant_by_its_path \
                      run_extern_var_type_of_its_module \
                      refuse_module_impl_private_fn_of_its_module_by_its_path \
                      refuse_module_impl_private_fn_of_the_types_module \
                      refuse_root_impl_private_fn_of_a_third_module \
                      refuse_root_impl_private_fn_of_the_types_module_by_its_path \
                      refuse_trait_signature_constant_the_impls_module_does_not_see \
                      refuse_trait_signature_type_read_from_the_impls_module \
                      run_generic_method_of_a_module_type_size \
                      run_generic_module_impl_private_struct \
                      run_generic_struct_method_of_a_module_size \
                      run_method_signature_in_a_module_reads_its_constant \
                      run_module_impl_method_size run_module_impl_of_its_type_size \
                      run_root_impl_private_method_of_the_type \
                      run_root_impl_private_static_method_of_the_type \
                      run_trait_signature_type_read_from_the_impls_module \
                      run_view_body_in_a_module_reads_its_constant \
                      run_view_parameter_in_a_module_reads_its_constant \
                      divline_generic_impl_in_a_module_beside_the_modules_alias \
                      divline_generic_method_in_a_module_impl_beside_the_modules_alias \
                      divline_impl_in_a_child_of_the_module_holding_the_alias \
                      divline_trait_impl_in_the_traits_module_for_a_type_of_its_aliases_shape \
                      divline_module_impl_reads_a_literal_of_its_targets_name \
                      divline_static_method_builds_its_alias_targets_shape \
                      refuse_self_named_by_another_name_the_module_aliases \
                      refuse_self_by_value_named_by_another_name_the_module_aliases \
                      refuse_trait_impl_self_named_by_another_name_the_module_aliases \
                      run_impl_in_a_child_beside_an_alias_of_its_own_target \
                      run_modules_own_type_nearer_than_its_parents_alias \
                      div_impl_body_reads_the_modules_alias_of_another_name \
                      divline_module_impl_of_a_root_type_beside_the_modules_alias \
                      divline_module_impl_of_a_root_type_beside_the_modules_glob \
                      divline_trait_impl_in_the_traits_module_beside_its_alias \
                      divline_module_impl_mutating_self_beside_the_modules_alias \
                      divline_child_impl_of_its_parents_type_beside_its_alias \
                      divline_module_impl_of_a_root_enum_beside_the_modules_alias \
                      divline_method_of_a_root_type_on_the_modules_alias \
                      divline_trait_impl_for_a_module_alias_beside_a_root_type \
                      divline_trait_impl_in_a_module_for_its_alias_target_beside_a_root_type \
                      divline_trait_impl_in_a_module_for_its_glob_type_beside_a_root_type \
                      refuse_impl_of_a_root_struct_beside_the_modules_alias_of_an_enum \
                      divline_impl_of_a_root_enum_beside_the_modules_alias_of_a_struct
selfhost-declscope: $(EXILC_BIN)
	@$(CAPTURE) check declscope || exit 1; \
	nd=0; nl=0; nr=0; nf=0; fail=0; \
	for b in $(DECLSCOPE_FIXTURES); do \
	  test -f tests/declscope/$$b.exl || { echo "selfhost-declscope: MISSING tests/declscope/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/declscope/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(DECLSCOPE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-declscope: $$b is not in DECLSCOPE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(DECLSCOPE_FIXTURES); do \
	  f=tests/declscope/$$b.exl; exp=tests/declscope/$$b.expected; ref=tests/declscope/$$b.reference; \
	  test -s $$exp || { echo "selfhost-declscope: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-declscope: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/ds_p.c $(C_OUT)/ds_p.err $(C_OUT)/ds_run.txt $(HOST_OUT)/ds_p; \
	  rv=`head -1 $$ref`; \
	  case "$$b" in \
	    div_*|run_*) \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ds_p.c $$f >/dev/null 2>$(C_OUT)/ds_p.err \
	        || { echo "selfhost-declscope: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ds_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/ds_p.c || { echo "selfhost-declscope: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ds_p $(C_OUT)/ds_p.c $(SYS_HOST) \
	        || { echo "selfhost-declscope: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/ds_p > $(C_OUT)/ds_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ds_run.txt $$exp || { echo "selfhost-declscope: $$b - OUTPUT"; diff $$exp $(C_OUT)/ds_run.txt | head -4; fail=1; continue; }; \
	      case "$$b" in \
	        div_*) \
	          nd=$$((nd+1)); \
	          if [ "$$rv" = runs ] && tail -n +3 $$ref | cmp -s - $$exp; then \
	            echo "selfhost-declscope: $$b - the reference runs to the same output: no divergence, a run_ row"; fail=1; fi;; \
	        run_*) \
	          nr=$$((nr+1)); \
	          test "$$rv" = runs || { echo "selfhost-declscope: $$b - a run_ row the reference does not run"; fail=1; continue; }; \
	          test "c `md5sum < $(C_OUT)/ds_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-declscope: $$b - the port's C is not the reference's"; echo "  md5 `md5sum < $(C_OUT)/ds_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=1; };; \
	      esac; \
	      ;; \
	    divline_*|refuse_*) \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ds_p.c $$f >/dev/null 2>$(C_OUT)/ds_p.err; \
	      test ! -f $(C_OUT)/ds_p.c || { echo "selfhost-declscope: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ds_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-declscope: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; continue; fi; \
	      case "$$b" in \
	        divline_*) \
	          nl=$$((nl+1)); \
	          if [ "$$rv" = refuses ] && [ "$$want" = "$$rline" ]; then \
	            echo "selfhost-declscope: $$b - .expected is the reference's line: no divergence, a refuse_ row"; fail=1; fi;; \
	        refuse_*) \
	          nf=$$((nf+1)); \
	          if [ "$$rv" != refuses ] || [ "$$want" != "$$rline" ]; then \
	            echo "selfhost-declscope: $$b - a refuse_ row whose line is not the reference's"; fail=1; fi;; \
	      esac; \
	      ;; \
	    *) echo "selfhost-declscope: $$b has no class prefix (div_, divline_, run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/ds_p.c $(C_OUT)/ds_p.err $(C_OUT)/ds_run.txt $(HOST_OUT)/ds_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nd -lt 1 ] || [ $$nl -lt 1 ] || [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-declscope: $$nd div_, $$nl divline_, $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-declscope: clean ($$nd div_ fixtures the port runs to its output where the reference refuses or prints another - an impl's names, sizes and privates read where the impl is written; $$nl divline_ fixtures the port refuses in its own line - an impl's header its module reads as another type than the impl's target; $$nr run_ fixtures whose C is the reference's - an impl inside its type's module, a trait's signature, a module's method signature and view, an impl's header both readings take to one type; $$nf refuse_ fixtures both refuse in the reference's line - a self named by another name the module aliases)"

# ===== register #252 - a field write is checked as the reference checks it =====
#
# `t.f = v` reaches a struct by value or through a `*` or an `own *`, an extern
# struct by value or through a `*`; through a `*const` it is refused first, then
# the shape, then the field, then the `mut` of a root that is a local, then the
# value - elaborated on its own, as the reference elaborates it, and held to
# `field 'f': expected X, got Y` unless it is an int literal that fits.  The port
# checked none of it: a write through `*const`, into a field that is not there,
# into an i32 or a `**S`, a `bool` into an `int`, all built; and it seeded the
# value with the field's type, so `p.o = Option::None` was taken where the
# reference cannot infer it.  A field of an extern var is a global's, not asked
# for its `mut`.  A row's `<name>_stub.c` is linked when present.  Parity, pinned
# in both halves:
#   .reference  the reference's verdict: `runs` and its output, or `refuses` and
#               its first error line
#   run_*       the port's C is the reference's byte for byte, builds clean C89
#               at -O2 and its run prints .expected
#   refuse_*    the port refuses with the reference's own line (.expected) and
#               writes no C
.PHONY: selfhost-fieldwrite
FIELDWRITE_FIXTURES := refuse_another_struct_into_a_struct_field refuse_bool_into_a_field_in_an_arm_block \
                       refuse_bool_into_a_module_type_field refuse_bool_into_an_extern_field \
                       refuse_bool_into_an_instance_field refuse_bool_into_an_int_field refuse_const_ptr_before_the_field \
                       refuse_const_ptr_before_the_value refuse_extern_field_through_a_const_ptr \
                       refuse_extern_field_through_an_own_ptr refuse_extern_field_through_two_ptrs refuse_field_before_mut \
                       refuse_field_before_the_value refuse_field_of_an_enum_through_a_ptr refuse_field_of_an_int \
                       refuse_field_of_an_opaque_extern_struct refuse_field_of_an_opaque_extern_var \
                       refuse_field_of_an_option_through_a_ptr refuse_field_through_a_const_ptr \
                       refuse_field_through_a_const_ptr_to_a_ptr refuse_field_through_a_const_self \
                       refuse_field_through_a_ptr_to_an_int_in_a_generic_fn refuse_field_through_two_ptrs \
                       refuse_float_literal_into_an_f32_field refuse_fn_of_another_signature_into_a_fn_ptr_field \
                       refuse_mut_before_the_value refuse_mut_on_a_value_field_through_a_ptr \
                       refuse_mut_on_a_value_parameter refuse_mut_on_an_element refuse_mut_on_an_immutable_value \
                       refuse_negative_literal_into_a_u8_field refuse_none_into_an_option_field \
                       refuse_overflowing_literal_into_a_u8_field refuse_own_ptr_lent_into_a_ptr_field \
                       refuse_str_into_an_int_field refuse_struct_literal_into_another_instance_field \
                       refuse_target_error_first refuse_u32_into_a_u8_field refuse_u8_into_an_int_field \
                       refuse_unknown_field_of_a_field refuse_unknown_field_of_a_module_type \
                       refuse_unknown_field_of_an_element refuse_unknown_field_of_an_extern_struct \
                       refuse_unknown_field_of_an_instance refuse_unknown_field_of_self refuse_unknown_field_through_a_ptr \
                       refuse_unknown_field_through_an_own_ptr refuse_value_error_first \
                       refuse_vec_constructor_into_a_vec_field refuse_vec_internal_field \
                       run_extern_var_field_by_path_and_bare run_field_writes_by_value_and_through_each_ptr \
                       run_generic_fn_over_a_struct_ptr run_values_that_fit_their_field \
                       run_extern_var_element_bare_in_its_module \
                       run_extern_var_element_two_indices_bare_in_its_module \
                       refuse_element_of_a_local_named_like_an_extern
selfhost-fieldwrite: $(EXILC_BIN)
	@$(CAPTURE) check fieldwrite || exit 1; \
	nr=0; nf=0; fail=0; \
	for b in $(FIELDWRITE_FIXTURES); do \
	  test -f tests/fieldwrite/$$b.exl || { echo "selfhost-fieldwrite: MISSING tests/fieldwrite/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/fieldwrite/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(FIELDWRITE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-fieldwrite: $$b is not in FIELDWRITE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(FIELDWRITE_FIXTURES); do \
	  f=tests/fieldwrite/$$b.exl; exp=tests/fieldwrite/$$b.expected; ref=tests/fieldwrite/$$b.reference; \
	  test -s $$exp || { echo "selfhost-fieldwrite: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-fieldwrite: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  stub=; test -f tests/fieldwrite/$${b}_stub.c && stub=tests/fieldwrite/$${b}_stub.c; \
	  rm -f \
	        $(C_OUT)/fw_p.c $(C_OUT)/fw_p.err $(C_OUT)/fw_run.txt $(HOST_OUT)/fw_p; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/fw_p.c $$f >/dev/null 2>$(C_OUT)/fw_p.err \
	        || { echo "selfhost-fieldwrite: $$b - the port REFUSED it or crashed: `grep -m1 'error:' $(C_OUT)/fw_p.err`"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/fw_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-fieldwrite: $$b - the port's C is not the reference's"; echo "  md5 `md5sum < $(C_OUT)/fw_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -I tests/fieldwrite -o $(HOST_OUT)/fw_p $(C_OUT)/fw_p.c $$stub $(SYS_HOST) \
	        || { echo "selfhost-fieldwrite: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/fw_p > $(C_OUT)/fw_run.txt 2>&1; \
	      cmp -s $(C_OUT)/fw_run.txt $$exp || { echo "selfhost-fieldwrite: $$b - OUTPUT"; diff $$exp $(C_OUT)/fw_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/fw_p.c $$f >/dev/null 2>$(C_OUT)/fw_p.err; \
	      test ! -f $(C_OUT)/fw_p.c || { echo "selfhost-fieldwrite: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/fw_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      if [ "$$want" != "$$rline" ]; then echo "selfhost-fieldwrite: $$b - .expected is not the reference's line"; fail=1; continue; fi; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-fieldwrite: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-fieldwrite: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/fw_p.c $(C_OUT)/fw_p.err $(C_OUT)/fw_run.txt $(HOST_OUT)/fw_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-fieldwrite: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-fieldwrite: clean ($$nr run_ fixtures whose C is the reference's byte for byte, built and run to their output, $$nf refuse_ fixtures refused in the reference's own line)"

# ===== register #248 - a generic struct whose first field names its own instance =====
#
# An instance counted as walked once one of its fields was registered, so a first
# field naming the instance itself (`struct Node<T> { next: *Node<T>, val: T }`,
# MinNode's order) re-entered it without end and the port crashed; with the link
# second it built.  The instance is in progress from its first field now, as an
# enum's already was.  The reference accepts every such program, so this is
# parity, pinned in both halves:
#   .reference  the reference's verdict, captured: `runs`, the md5 of its C
#               (`c <md5>`) and its output, or `refuses` and its first error line
#   run_*       the port's C is the reference's byte for byte (its md5 the
#               capture's), builds clean C89 at -O2 and its run prints .expected
#   refuse_*    the port refuses with the reference's own line (.expected) and
#               writes no C
.PHONY: selfhost-firstfield
FIRSTFIELD_FIXTURES := run_self_pointer_first run_two_links_first run_self_pointer_only \
                       run_self_pointer_first_by_a_literal run_self_pointer_first_returned \
                       run_mutual_links_first run_first_link_in_a_generic_fn run_two_instances_of_one_node \
                       run_first_link_in_a_signature_only run_first_link_through_a_wrapper \
                       run_reached_through_another_instance run_reached_through_an_enum_instance \
                       run_two_parameters run_swapped_parameters_first run_identity_alias_first \
                       refuse_option_link_first refuse_option_link_first_by_a_literal \
                       refuse_private_method_on_a_first_link \
                       run_self_pointer_second run_enum_link_first run_named_in_a_plain_struct run_mutual_links_last
selfhost-firstfield: $(EXILC_BIN)
	@$(CAPTURE) check firstfield || exit 1; \
	nr=0; nf=0; fail=0; \
	for b in $(FIRSTFIELD_FIXTURES); do \
	  test -f tests/firstfield/$$b.exl || { echo "selfhost-firstfield: MISSING tests/firstfield/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/firstfield/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(FIRSTFIELD_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-firstfield: $$b is not in FIRSTFIELD_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(FIRSTFIELD_FIXTURES); do \
	  f=tests/firstfield/$$b.exl; exp=tests/firstfield/$$b.expected; ref=tests/firstfield/$$b.reference; \
	  test -s $$exp || { echo "selfhost-firstfield: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-firstfield: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f $(C_OUT)/ff_p.c $(C_OUT)/ff_p.err $(C_OUT)/ff_run.txt $(HOST_OUT)/ff_p; \
	  test `wc -l < $$ref` -ge 2 || { echo "selfhost-firstfield: $$b - the reference's verdict says nothing past its class"; fail=1; continue; }; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ff_p.c $$f >/dev/null 2>$(C_OUT)/ff_p.err \
	        || { echo "selfhost-firstfield: $$b - the port REFUSED it or crashed: `grep -m1 'error:' $(C_OUT)/ff_p.err`"; fail=1; continue; }; \
	      sed -n 2p $$ref | grep -q '^c [0-9a-f]\{32\}$$' || { echo "selfhost-firstfield: $$b - its capture names no md5 of the reference's C"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/ff_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" \
	        || { echo "selfhost-firstfield: $$b - the port's C is not the reference's: md5 `md5sum < $(C_OUT)/ff_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ff_p $(C_OUT)/ff_p.c $(SYS_HOST) \
	        || { echo "selfhost-firstfield: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/ff_p > $(C_OUT)/ff_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ff_run.txt $$exp || { echo "selfhost-firstfield: $$b - OUTPUT"; diff $$exp $(C_OUT)/ff_run.txt | head -4; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ff_p.c $$f >/dev/null 2>$(C_OUT)/ff_p.err; \
	      test ! -f $(C_OUT)/ff_p.c || { echo "selfhost-firstfield: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ff_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      if [ "$$want" != "$$rline" ]; then echo "selfhost-firstfield: $$b - .expected is not the reference's line"; fail=1; continue; fi; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-firstfield: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-firstfield: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/ff_p.c $(C_OUT)/ff_p.err $(C_OUT)/ff_run.txt $(HOST_OUT)/ff_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-firstfield: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-firstfield: clean ($$nr run_ fixtures whose C is the reference's byte for byte, built and run to their output, $$nf refuse_ fixtures refused in the reference's own line)"

# ===== register #234 - a method named `main` =====
#
# The user's decision: a method may not be named `main`.  Both compilers write
# a static method, a trait impl's method or a trait default an impl takes into
# the C as a second `main`, so the reference's C does not build - or, with no
# program `main`, runs the method as the entry.  The port refuses it once every
# check the reference makes has spoken, a call to it among them: no `main` is a
# callee, and those calls take the reference's line in selfhost-port-tc-errors.
# Both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line,
#               `cc-fails` and its C's first cc error (in the C locale), or
#               `runs` and its output
#   refuse_*    the port refuses with the line in .expected and writes no C
.PHONY: selfhost-mainmethod
MAINMETHOD_FIXTURES := refuse_static_method refuse_static_method_in_a_module \
                      refuse_static_method_two_modules_deep refuse_enum_static_method \
                      refuse_generic_struct_static_method \
                      refuse_generic_struct_static_method_with_no_instance refuse_generic_static_method \
                      refuse_trait_impl_method refuse_trait_impl_method_over_a_default \
                      refuse_trait_static_default_taken_by_an_impl refuse_trait_default_taken_by_an_impl \
                      refuse_trait_default_taken_by_two_impls refuse_module_trait_default_taken_by_an_impl \
                      refuse_static_method_in_a_second_impl refuse_static_method_on_a_module_type \
                      refuse_static_method_beside_a_lambda refuse_static_method_holding_a_lambda \
                      refuse_two_static_methods_first_reported refuse_static_method_with_no_root_main \
                      refuse_c_keyword_field_before_a_static_method \
                      refuse_owner_tuple_before_a_static_method \
                      refuse_prelude_name_struct_before_a_static_method \
                      refuse_move_error_before_a_static_method refuse_escape_error_before_a_static_method \
                      refuse_static_method_with_a_bare_return \
                      refuse_trait_default_with_a_bare_return_taken_by_an_impl
selfhost-mainmethod: $(EXILC_BIN)
	@$(CAPTURE) check mainmethod || exit 1; \
	nf=0; rr=0; rc=0; rx=0; fail=0; \
	for b in $(MAINMETHOD_FIXTURES); do \
	  test -f tests/mainmethod/$$b.exl || { echo "selfhost-mainmethod: MISSING tests/mainmethod/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/mainmethod/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(MAINMETHOD_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-mainmethod: $$b is not in MAINMETHOD_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(MAINMETHOD_FIXTURES); do \
	  f=tests/mainmethod/$$b.exl; exp=tests/mainmethod/$$b.expected; ref=tests/mainmethod/$$b.reference; \
	  test -s $$exp || { echo "selfhost-mainmethod: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-mainmethod: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/mm_p.c $(C_OUT)/mm_p.err; \
	  case `head -1 $$ref` in refuses) rr=$$((rr+1));; cc-fails) rc=$$((rc+1));; runs) rx=$$((rx+1));; esac; \
	  case "$$b" in \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/mm_p.c $$f >/dev/null 2>$(C_OUT)/mm_p.err; \
	      test ! -f $(C_OUT)/mm_p.c || { echo "selfhost-mainmethod: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/mm_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-mainmethod: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-mainmethod: $$b has no class prefix (refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/mm_p.c $(C_OUT)/mm_p.err; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nf -lt 1 ]; then echo "selfhost-mainmethod: no refuse_ fixture walked"; exit 1; fi; \
	if [ $$rr -lt 1 ] || [ $$rc -lt 1 ] || [ $$rx -lt 1 ]; then echo "selfhost-mainmethod: the reference refuses $$rr, fails cc on $$rc and runs $$rx - each verdict needs one"; exit 1; fi; \
	echo "selfhost-mainmethod: clean ($$nf refuse_ fixtures the port refuses with its pinned line; the reference refuses $$rr, writes C cc refuses for $$rc and runs $$rx, each pinned)"

# ===== register #239 - a root or a module's rune, named and scoped like a const =====
#
# The user's decision: a rune is named in the C as a const is - `ex_x` at the
# root, `a__x` in `mod a` - and scoped as one: reached bare in its own module and
# below, through its path (`a::x`) from anywhere else.  A rune was a C global
# under its bare name, visible unqualified in every function: two modules' runes
# of one name, or one named like a libc symbol, wrote C cc refuses, and a module
# reached a rune it does not see.  The reference refuses every `rune`, so both
# halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line
#   run_*       the port writes C that builds clean at -O2 -Werror and runs to
#               .expected, and every line of .access - the accesses, each naming
#               the rune it must - is in that C
#   refuse_*    the port refuses with the line in .expected and writes no C
.PHONY: selfhost-runename
RUNENAME_FIXTURES := run_two_modules_one_name run_root_rune_named_like_libc run_module_rune_by_its_path \
                     run_module_register_file_by_its_path run_root_rune_in_a_module \
                     run_module_rune_shadows_the_root_rune run_nested_module_reaches_its_parents_rune \
                     run_module_rune_in_a_generic_fn run_root_rune_in_a_trait_default run_root_rune_in_a_method \
                     run_root_rune_in_a_lambda run_param_shadows_the_root_rune run_root_const_beside_a_module_rune \
                     run_root_rune_named_with_a_c_keyword run_module_rune_named_with_a_c_keyword \
                     run_rune_two_modules_deep_named_with_a_c_keyword \
                     refuse_module_rune_from_another_module refuse_module_rune_from_the_root \
                     refuse_module_rune_from_a_sibling_nested_module refuse_module_register_file_from_the_root \
                     refuse_amp_of_a_module_rune_by_its_path \
                     refuse_path_constant_beside_a_root_rune_of_its_name \
                     run_two_runes_of_one_name_in_a_lambda_body_at_two_widths
selfhost-runename: $(EXILC_BIN)
	@$(CAPTURE) check runename || exit 1; \
	nr=0; nf=0; na=0; rr=0; fail=0; \
	for b in $(RUNENAME_FIXTURES); do \
	  test -f tests/runename/$$b.exl || { echo "selfhost-runename: MISSING tests/runename/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/runename/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(RUNENAME_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-runename: $$b is not in RUNENAME_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(RUNENAME_FIXTURES); do \
	  f=tests/runename/$$b.exl; exp=tests/runename/$$b.expected; ref=tests/runename/$$b.reference; acc=tests/runename/$$b.access; \
	  test -s $$exp || { echo "selfhost-runename: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-runename: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f $(C_OUT)/rn_p.c $(C_OUT)/rn_p.err $(C_OUT)/rn_run.txt $(HOST_OUT)/rn_p; \
	  rr=$$((rr+1)); \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      test -s $$acc || { echo "selfhost-runename: MISSING/EMPTY $$acc - a run_ fixture pins the rune each access names"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/rn_p.c $$f >/dev/null 2>$(C_OUT)/rn_p.err \
	        || { echo "selfhost-runename: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/rn_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/rn_p.c || { echo "selfhost-runename: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/rn_p $(C_OUT)/rn_p.c $(SYS_HOST) \
	        || { echo "selfhost-runename: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/rn_p > $(C_OUT)/rn_run.txt 2>&1; \
	      cmp -s $(C_OUT)/rn_run.txt $$exp || { echo "selfhost-runename: $$b - OUTPUT"; diff $$exp $(C_OUT)/rn_run.txt | head -4; fail=1; continue; }; \
	      while IFS= read -r line; do \
	        na=$$((na+1)); \
	        grep -Fq -- "$$line" $(C_OUT)/rn_p.c || { echo "selfhost-runename: $$b - the C has no '$$line'"; fail=1; }; \
	      done < $$acc; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/rn_p.c $$f >/dev/null 2>$(C_OUT)/rn_p.err; \
	      test ! -f $(C_OUT)/rn_p.c || { echo "selfhost-runename: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/rn_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-runename: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-runename: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/rn_p.c $(C_OUT)/rn_p.err $(C_OUT)/rn_run.txt $(HOST_OUT)/rn_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-runename: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-runename: clean ($$nr run_ fixtures the port builds and runs to its expected output with $$na accesses naming their rune, $$nf refuse_ fixtures it refuses with its pinned line; the reference refuses all $$rr, each pinned)"

# ===== register #240 - a rune's element is a register =====
#
# The user's decision: a rune's element is an integer scalar (u8, u16, u32, i8,
# i16, i32, the C integer kinds) or `addr`, or a fixed array of one of them; any
# other element is refused where it is named - a rune's declaration at the root,
# in a module or in a function (each instance of a generic one), a ward field,
# and a `rune<..>` in a type, where a generic `rune<T>` or `rune<[T; N]>` stays.
# A struct, a `str` or a `Vec` was accepted, and each `.read()` and `.write()` of
# a struct was a C struct copy through a volatile pointer, not one access of the
# element's width.
# The reference refuses every `rune`, so both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line
#   run_*       the port writes C that builds clean at -O2 -Werror and runs to
#               .expected
#   refuse_*    the port refuses with the line in .expected and writes no C
.PHONY: selfhost-runeelem
RUNEELEM_FIXTURES := run_every_integer_width run_every_c_integer_kind run_addr_rune_and_ward_field \
                     run_register_files run_ward_field_of_every_kind run_signatures \
                     run_generic_element_at_a_declaration run_alias_of_a_register \
                     refuse_local_struct refuse_local_str refuse_root_vec refuse_module_struct \
                     refuse_local_bool refuse_local_pointer refuse_local_enum refuse_local_float \
                     refuse_local_tuple refuse_local_fn_pointer refuse_extern_type refuse_alias_of_a_struct \
                     refuse_register_file_of_a_struct refuse_register_file_of_bool \
                     refuse_register_file_of_register_files refuse_ram_rune_of_a_struct \
                     refuse_generic_element_instantiated_with_a_struct \
                     refuse_ward_field_struct refuse_ward_field_str refuse_ward_field_pointer \
                     refuse_param_struct refuse_return_str refuse_param_register_file_of_str \
                     refuse_struct_field_struct refuse_fn_pointer_type_struct \
                     run_generic_register_file_in_a_signature \
                     refuse_generic_register_file_of_register_files refuse_generic_tuple
selfhost-runeelem: $(EXILC_BIN)
	@$(CAPTURE) check runeelem || exit 1; \
	nr=0; nf=0; rr=0; fail=0; \
	for b in $(RUNEELEM_FIXTURES); do \
	  test -f tests/runeelem/$$b.exl || { echo "selfhost-runeelem: MISSING tests/runeelem/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/runeelem/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(RUNEELEM_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-runeelem: $$b is not in RUNEELEM_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(RUNEELEM_FIXTURES); do \
	  f=tests/runeelem/$$b.exl; exp=tests/runeelem/$$b.expected; ref=tests/runeelem/$$b.reference; \
	  test -s $$exp || { echo "selfhost-runeelem: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-runeelem: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f $(C_OUT)/re_p.c $(C_OUT)/re_p.err $(C_OUT)/re_run.txt $(HOST_OUT)/re_p; \
	  rr=$$((rr+1)); \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/re_p.c $$f >/dev/null 2>$(C_OUT)/re_p.err \
	        || { echo "selfhost-runeelem: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/re_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/re_p.c || { echo "selfhost-runeelem: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/re_p $(C_OUT)/re_p.c $(SYS_HOST) \
	        || { echo "selfhost-runeelem: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/re_p > $(C_OUT)/re_run.txt 2>&1; \
	      cmp -s $(C_OUT)/re_run.txt $$exp || { echo "selfhost-runeelem: $$b - OUTPUT"; diff $$exp $(C_OUT)/re_run.txt | head -4; fail=1; continue; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/re_p.c $$f >/dev/null 2>$(C_OUT)/re_p.err; \
	      test ! -f $(C_OUT)/re_p.c || { echo "selfhost-runeelem: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/re_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-runeelem: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-runeelem: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/re_p.c $(C_OUT)/re_p.err $(C_OUT)/re_run.txt $(HOST_OUT)/re_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-runeelem: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-runeelem: clean ($$nr run_ fixtures the port builds and runs to its expected output, $$nf refuse_ fixtures it refuses with its pinned line; the reference refuses all $$rr, each pinned)"

# ===== register #250 - a path is resolved by the reference's scope walk =====
#
# A path `init::last` written in a module names the item under the deepest
# prefix of the module's path that declares one of the kind asked - the module
# itself, then each parent, the root last - so a nearer item shadows an outer
# one, and an item of another kind does not stop the walk - a type is one kind,
# whatever declares it (#626, selfhost-nearest).  A constant's path
# asks for constants, a call's for functions, generic or not, and a fn found
# is private to the module the walk found it in; a path without a payload asks
# for a value the module holds - a constant, a rune, an extern it declares -
# and only then for an enum's variant, never another module's extern (#409).  A
# bare name used as a value asks its scope level by level - a constant, a rune,
# an alias of a constant, the module's own extern - then the functions, and the
# externs by the C name last (#409); a bare call calls through an extern's fn
# pointer only when that walk finds the extern first; and a `Type::method(..)` head is one
# walk with the module functions - a module's `p::Type::method` or a method of
# the type declared at `p::Type`, the nearest prefix winning.  Parity: the
# reference's verdict is pinned in `.reference`, and
#   refuse_*  the port refuses with the reference's own line (in .expected) and
#             writes no C
#   run_*     both write C, the port's the reference's byte for byte, which
#             builds clean C89 at -O2 and runs to .expected, the reference's
#             output
#   div_*     a registered divergence: the reference refuses (its line pinned
#             in .reference), the port's C builds clean C89 at -O2 and runs to
#             .expected - a static method named through a type `pub use`
#             brought in, where no prefix answers (register #162's reading),
#             and a constant `pub use` or `use m::*` brought in, reached by
#             its name before a fn or an extern var of the name, and sizing an
#             array or counting a repeat (register #274's reading;
#             `use wild::consts::*` reads tests/pathwalk/wild), and #409's
#             reads: a module's or the root's constant before an extern const
#             of its name, an enum's variant before another module's extern var
#   divcc_*   #409's bare call of the scope's fn beside an extern holding a fn
#             pointer of its name: the reference refuses (its line pinned), the
#             port writes the C whose md5 is .expected's first line and cc
#             refuses it for a shared defect (#272) in .expected's second line,
#             read under LC_ALL=C at the capture's flags; when cc builds it,
#             #272 closed and the row is a div_ one
# A view's payload is resolved in the view's module, as an enum's payload is
# (register #286): its `run_` rows name a type the module declares beside a
# root type of the name, or that only the module declares.
.PHONY: selfhost-pathwalk
PATHWALK_FIXTURES := refuse_root_const_module_beats_a_nearer_enum div_unit_variant_read_before_another_modules_extern_var_of_its_name \
                     run_variant_returned_beside_a_modules_extern_var_of_its_name \
                     refuse_missing_module_does_not_reach_a_root_const \
                     run_const_in_a_child_module run_const_in_a_grandchild_module run_const_in_a_parents_child \
                     run_const_two_levels_up run_const_nearer_shadows_the_roots \
                     run_const_in_a_parents_child_shadows_the_roots run_const_nearest_of_three \
                     run_const_in_a_child_named_like_its_module run_bool_const_in_a_child_module \
                     run_const_in_a_child_from_a_method run_const_in_a_child_from_a_generic_fn \
                     run_private_const_of_a_child_from_its_parent run_const_in_a_child_in_a_match_guard \
                     run_nearer_const_module_beats_a_root_enum run_const_walk_passes_a_nearer_fn_of_its_name \
                     run_const_absolute_from_a_module \
                     run_fn_in_a_parents_child run_fn_two_levels_up run_fn_nearer_shadows_the_roots \
                     run_fn_in_a_child_named_like_its_module run_fn_in_a_parents_child_from_a_method \
                     run_generic_fn_in_a_parents_child run_generic_fn_nearer_shadows_the_roots \
                     run_plain_fn_nearer_beats_a_root_generic run_generic_fn_nearer_beats_a_root_fn \
                     run_bare_generic_fn_of_an_ancestor run_bare_generic_fn_of_an_ancestor_shadows_the_roots \
                     run_bare_generic_fn_of_an_ancestor_beats_a_root_fn run_bare_fn_of_an_ancestor_beats_a_root_generic \
                     run_bare_fn_of_an_ancestor_shadows_the_roots run_bare_call_walks_past_a_nearer_const \
                     run_qualified_call_walks_past_a_nearer_const \
                     div_static_head_of_a_type_brought_in_by_pub_use div_static_head_of_a_type_brought_in_by_pub_use_from_a_module \
                     div_static_head_of_a_type_a_module_brings_in_by_pub_use \
                     div_const_brought_in_by_pub_use div_const_brought_in_by_pub_use_beats_a_nearer_fn \
                     div_const_brought_in_by_pub_use_beats_an_extern_var div_consts_brought_in_by_use_star \
                     div_const_brought_in_by_pub_use_sizes_an_array div_const_brought_in_by_pub_use_counts_a_repeat \
                     run_bare_const_of_the_root_beats_a_fn_of_the_module \
                     run_bare_const_of_an_ancestor_beats_a_nearer_fn run_bare_root_const_beats_a_nearer_generic_fn \
                     run_bare_const_beats_a_nearer_fn_in_a_let run_bare_const_beats_a_nearer_fn_in_an_operator \
                     run_bare_const_beats_a_nearer_fn_in_a_closure run_bare_root_const_beats_an_extern_var \
                     refuse_bare_root_const_is_no_fn_value div_bare_module_const_read_before_an_extern_const_of_its_name \
                     div_bare_root_const_read_before_an_extern_const_of_its_name \
                     divcc_bare_call_of_a_nearer_fn_before_an_extern_var_fn_pointer \
                     divcc_bare_call_of_a_nearer_fn_before_an_extern_const_fn_pointer \
                     divcc_bare_call_of_a_root_fn_before_an_extern_var_fn_pointer \
                     divcc_bare_call_of_a_root_fn_before_an_extern_var_fn_pointer_declared_first \
                     refuse_bare_call_through_an_extern_var_alone run_bare_call_passes_an_extern_var_of_no_fn_type \
                     run_bare_call_root_fn_after_an_extern_var_of_no_fn_type \
                     run_static_head_module_fn_nearer_than_a_root_type \
                     refuse_static_head_module_fn_nearer_than_a_root_type_by_its_type \
                     run_static_head_module_fn_nearer_than_a_generic_type \
                     run_static_head_walks_past_a_nearer_type_without_the_method \
                     run_static_head_module_fn_nearer_than_a_trait_method \
                     run_static_head_module_fn_nearer_than_a_prelude_type \
                     refuse_static_head_private_module_fn_nearer_than_a_pub_method \
                     run_static_head_relative_module_nearer_than_a_root_type \
                     run_static_head_module_fn_nearer_than_a_private_method \
                     \
                     \
                     run_static_head_nearer_type_beats_a_root_module_fn \
                     run_static_head_type_of_the_module_beats_a_parents_module_fn \
                     run_static_head_root_type_from_a_module run_static_head_nearer_type_beats_a_root_type \
                     run_static_head_type_of_the_module_beats_a_root_module_fn refuse_private_fn_of_a_parents_child \
                     refuse_private_generic_fn_of_a_parents_child \
                     refuse_private_fn_of_a_parents_child_beside_a_pub_root_one \
                     run_view_payload_in_a_nested_module run_view_payload_names_its_modules_enum \
                     run_view_payload_names_its_modules_struct \
                     run_view_payload_points_to_its_modules_struct \
                     run_root_fn_beats_a_glob_alias_of_its_name run_root_fn_beats_a_glob_alias_from_a_module \
                     run_root_fn_value_beats_a_glob_alias run_root_fn_beats_a_glob_alias_beside_another_import \
                     run_module_alias_beats_a_root_fn_declared_before run_module_alias_beats_a_root_struct \
                     run_module_alias_beats_a_root_enum run_module_alias_types_an_annotation_beside_a_root_struct \
                     refuse_module_alias_fn_is_not_seen_from_the_root refuse_module_glob_fn_is_not_seen_from_the_root \
                     refuse_module_alias_struct_is_not_seen_from_the_root \
                     div_const_module_alias_beats_a_root_const div_const_module_alias_sizes_an_array_in_its_module \
                     split_const_module_alias_is_not_seen_from_the_root \
                     run_fn_value_through_a_glob_alias div_root_const_beats_a_glob_alias_of_its_name \
                     refuse_module_alias_fn_is_not_reached_by_its_path \
                     split_const_module_alias_is_not_reached_by_its_path_in_a_size \
                     run_struct_walk_passes_a_module_alias_of_an_enum split_const_module_alias_is_not_assigned_from_the_root \
                     div_static_head_of_a_module_alias_beside_a_root_type \
                     run_generic_struct_through_a_glob_alias run_module_alias_of_a_generic_struct_beats_a_root_one \
                     run_generic_fn_instances_read_their_modules_alias_not_the_callers \
                     run_generic_method_instances_read_their_modules_aliases \
                     run_trait_default_reads_its_modules_alias_not_the_implementors \
                     run_generic_fn_instances_read_their_modules_alias_of_an_enum \
                     run_view_payload_names_its_modules_alias_beside_a_root_type \
                     run_trait_signature_names_its_modules_alias_beside_a_root_type \
                     run_child_alias_of_a_generic_struct_beats_its_parents \
                     run_type_path_does_not_reach_a_modules_alias_of_its_last_segment \
                     run_enum_path_does_not_reach_a_modules_alias_of_its_last_segment \
                     run_module_alias_before_its_target_beats_a_root_fn run_module_alias_before_its_target \
                     run_module_alias_before_its_target_as_a_value run_module_alias_of_a_struct_before_its_target \
                     run_enum_payload_names_a_module_alias_beside_a_root_type \
                     run_array_of_a_module_alias_beside_a_root_type \
                     run_module_alias_of_an_enum_beside_a_root_enum_of_other_variants \
                     run_variant_constructor_through_a_module_alias_of_an_enum \
                     run_generic_fn_signature_names_a_module_alias run_generic_struct_field_names_a_module_alias \
                     run_generic_method_returns_a_module_alias run_trait_default_in_a_module_calls_its_alias \
                     run_for_loop_in_a_module_calls_its_alias run_method_of_a_module_alias_beside_a_root_type \
                     run_module_alias_of_a_two_parameter_generic_struct run_module_alias_of_a_struct_beside_a_root_enum \
                     run_child_reads_its_parents_alias_of_a_struct_beside_a_root_enum \
                     run_module_alias_of_an_enum_types_an_annotation_beside_a_root_enum \
                     run_child_alias_of_an_enum_beats_its_parents_alias_of_a_struct \
                     refuse_pub_use_of_nothing_beside_another_modules_alias \
                     refuse_pub_use_of_an_alias_beside_a_root_type refuse_pub_use_of_an_alias_of_a_type_alias \
                     refuse_derive_eq_through_a_module_alias_field refuse_static_head_of_a_module_alias_of_an_enum \
                     run_module_alias_of_a_generic_enum_beside_a_root_generic_struct \
                     run_module_alias_of_an_enum_beside_a_root_struct refuse_enum_alias_is_no_struct_literal \
                     div_const_module_alias_before_its_target div_const_module_alias_before_its_target_sizes_an_array \
                     split_const_module_alias_assigned_in_its_module \
                     run_free_fn_self_parameter_reads_its_modules_alias refuse_module_own_constant_assigned_in_its_module refuse_fn_alias_assigned_in_its_module \
                     divline_pub_use_of_a_nested_modules_fn_beside_a_root_module_of_its_name \
                     divline_pub_use_of_a_nested_modules_fn_with_no_root_module_of_its_name \
                     divline_pub_use_of_a_nested_modules_struct_beside_a_root_module_of_its_name \
                     divline_pub_use_of_a_nested_modules_generic_fn divline_pub_use_of_a_nested_raw_modules_extern_fn \
                     divline_pub_use_of_a_nested_modules_generic_struct divline_pub_use_of_a_nested_modules_enum \
                     divline_pub_use_of_a_nested_modules_generic_enum divline_pub_use_of_a_nested_modules_type_alias \
                     divline_pub_use_of_a_nested_modules_view split_pub_use_of_a_nested_modules_constant \
                     split_pub_use_of_a_nested_modules_rune split_pub_use_of_a_nested_modules_ward_type \
                     split_pub_use_of_a_nested_modules_ward_instance \
                     split_pub_use_in_a_child_is_not_asked_at_its_parents_module \
                     run_pub_use_of_a_nested_module_by_its_absolute_path run_pub_use_in_a_module_of_a_root_module \
                     run_pub_use_in_a_child_reads_the_root_not_its_parents_module \
                     div_glob_names_its_file_beside_an_inline_module_of_its_name \
                     split_generic_call_of_a_modules_fn_before_an_extern_fn_pointer \
                     run_bare_call_of_a_fn_returning_a_fn_pointer \
                     run_const_expression_reads_by_the_constant_walk_past_a_nearer_extern
selfhost-pathwalk: $(EXILC_BIN)
	@$(CAPTURE) check pathwalk || exit 1; \
	nr=0; nf=0; nd=0; nl=0; ns=0; nc=0; fail=0; \
	for b in $(PATHWALK_FIXTURES); do \
	  test -f tests/pathwalk/$$b.exl || { echo "selfhost-pathwalk: MISSING tests/pathwalk/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/pathwalk/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(PATHWALK_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-pathwalk: $$b is not in PATHWALK_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(PATHWALK_FIXTURES); do \
	  f=tests/pathwalk/$$b.exl; exp=tests/pathwalk/$$b.expected; ref=tests/pathwalk/$$b.reference; \
	  test -s $$exp || { echo "selfhost-pathwalk: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-pathwalk: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/pw_p.c $(C_OUT)/pw_p.err $(C_OUT)/pw_cc.err $(C_OUT)/pw_run.txt $(HOST_OUT)/pw_p; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      test "`head -1 $$ref`" = runs || { echo "selfhost-pathwalk: $$b - a run_ row the reference does not run"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/pw_p.c $$f >/dev/null 2>$(C_OUT)/pw_p.err \
	        || { echo "selfhost-pathwalk: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/pw_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/pw_p.c || { echo "selfhost-pathwalk: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/pw_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-pathwalk: $$b - the port's C is not the reference's"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/pw_p $(C_OUT)/pw_p.c $(SYS_HOST) \
	        || { echo "selfhost-pathwalk: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/pw_p > $(C_OUT)/pw_run.txt 2>&1; \
	      cmp -s $(C_OUT)/pw_run.txt $$exp || { echo "selfhost-pathwalk: $$b - OUTPUT"; diff $$exp $(C_OUT)/pw_run.txt | head -4; fail=1; continue; }; \
	      tail -n +3 $$ref | cmp -s - $$exp || { echo "selfhost-pathwalk: $$b - .expected is not the reference's output"; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-pathwalk: $$b - a refuse_ row the reference does not refuse"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/pw_p.c $$f >/dev/null 2>$(C_OUT)/pw_p.err; \
	      test ! -f $(C_OUT)/pw_p.c || { echo "selfhost-pathwalk: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/pw_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      test "$$want" = "$$rline" || { echo "selfhost-pathwalk: $$b - .expected is not the reference's line"; fail=1; continue; }; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-pathwalk: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    div_*) \
	      nd=$$((nd+1)); rv=`head -1 $$ref`; \
	      test "$$rv" = refuses || test "$$rv" = runs || { echo "selfhost-pathwalk: $$b - a div_ row whose reference neither refuses nor runs: $$rv"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/pw_p.c $$f >/dev/null 2>$(C_OUT)/pw_p.err \
	        || { echo "selfhost-pathwalk: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/pw_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/pw_p.c || { echo "selfhost-pathwalk: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/pw_p $(C_OUT)/pw_p.c $(SYS_HOST) \
	        || { echo "selfhost-pathwalk: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/pw_p > $(C_OUT)/pw_run.txt 2>&1; \
	      cmp -s $(C_OUT)/pw_run.txt $$exp || { echo "selfhost-pathwalk: $$b - OUTPUT"; diff $$exp $(C_OUT)/pw_run.txt | head -4; fail=1; continue; }; \
	      if [ "$$rv" = runs ] && tail -n +3 $$ref | cmp -s - $$exp; then \
	        echo "selfhost-pathwalk: $$b - the reference runs to the same output: no divergence, a run_ row"; fail=1; fi; \
	      ;; \
	    divline_*) \
	      nl=$$((nl+1)); \
	      test "`head -1 $$ref`" = runs || { echo "selfhost-pathwalk: $$b - a divline_ row the reference does not run"; fail=1; continue; }; \
	      test -n "`tail -n +3 $$ref`" || { echo "selfhost-pathwalk: $$b - a divline_ row whose reference prints nothing: its run would go unheld"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/pw_p.c $$f >/dev/null 2>$(C_OUT)/pw_p.err; \
	      test ! -f $(C_OUT)/pw_p.c || { echo "selfhost-pathwalk: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/pw_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-pathwalk: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    split_*) \
	      ns=$$((ns+1)); \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-pathwalk: $$b - a split_ row the reference does not refuse"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/pw_p.c $$f >/dev/null 2>$(C_OUT)/pw_p.err; \
	      test ! -f $(C_OUT)/pw_p.c || { echo "selfhost-pathwalk: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/pw_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      test "$$want" != "$$rline" || { echo "selfhost-pathwalk: $$b - .expected is the reference's line, so the row is a refuse_ one"; fail=1; continue; }; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-pathwalk: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    divcc_*) \
	      nc=$$((nc+1)); \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-pathwalk: $$b - a divcc_ row the reference does not refuse"; fail=1; continue; }; \
	      sed -n 1p $$exp | grep -qx 'c [0-9a-f]\{32\}' || { echo "selfhost-pathwalk: $$b - .expected's first line is no md5 of C: `sed -n 1p $$exp`"; fail=1; continue; }; \
	      test -n "`sed -n 2p $$exp`" || { echo "selfhost-pathwalk: $$b - .expected holds no cc line: the C's refusal would go unheld"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/pw_p.c $$f >/dev/null 2>$(C_OUT)/pw_p.err \
	        || { echo "selfhost-pathwalk: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/pw_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/pw_p.c || { echo "selfhost-pathwalk: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/pw_p.c | cut -c1-32`" = "`sed -n 1p $$exp`" || { echo "selfhost-pathwalk: $$b - the port's C is not the pinned one: c `md5sum < $(C_OUT)/pw_p.c | cut -c1-32`"; fail=1; continue; }; \
	      if LC_ALL=C cc -ansi -pedantic -w -I src -o $(HOST_OUT)/pw_p $(C_OUT)/pw_p.c $(SYS_HOST) 2>$(C_OUT)/pw_cc.err; then \
	        echo "selfhost-pathwalk: $$b - cc builds it now: #272 closed, a div_ row"; fail=1; continue; fi; \
	      got=`grep -m1 'error:' $(C_OUT)/pw_cc.err | sed 's/^.*error: //'`; want=`sed -n 2p $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-pathwalk: $$b - cc's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-pathwalk: $$b has no class prefix (run_, refuse_, div_, divline_, divcc_ or split_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/pw_p.c $(C_OUT)/pw_p.err $(C_OUT)/pw_cc.err $(C_OUT)/pw_run.txt $(HOST_OUT)/pw_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ] || [ $$nd -lt 1 ] || [ $$nl -lt 1 ] || [ $$nc -lt 1 ] || [ $$ns -lt 1 ]; then echo "selfhost-pathwalk: $$nr run_, $$nf refuse_, $$nd div_, $$nl divline_, $$nc divcc_ and $$ns split_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-pathwalk: clean ($$nr run_ fixtures whose C is the reference's byte for byte and runs to its output - a constant and a function, generic or not, bare or by a path, found in the module, a child, a parent's child or two levels up, the nearest of several winning and an item of the other kind passed, a bare value's constant before a fn, a bare call of a fn whose result is a fn pointer, a constant's initializer read by the constant walk past a nearer module's extern, a static method's head walked with the module fns, a prefix's own item before the use alias it declares, a pub use target by its absolute path; $$nf refuse_ fixtures the port refuses with the reference's line - a constant asked before an enum, no root constant for a missing module, an extern's fn pointer called where nothing else answers, a fn private to the module the walk found, a module's alias unseen from the root; $$nd div_ fixtures the port runs to its output where the reference refuses or prints another - a static method through a type a pub use brought in, where no prefix answers, a constant a pub use or a use m::* brought in, before a fn or an extern var of its name and in its module before the root's, a glob's name its file's beside an inline module of the file's name, a module's or the root's constant read before an extern const of its name, an enum's unit variant before another module's extern var of its name; $$nl divline_ fixtures the port refuses in its own line where the reference runs to its output - a pub use target its module answers relative to itself, of each kind it may name; $$nc divcc_ fixtures the reference refuses where the port writes the C its md5 pins, calling the scope's fn before an extern's fn pointer of its name, which cc refuses for a shared defect (#272); $$ns split_ fixtures each side refuses in its own words - a generic call of the scope's fn before an extern's fn pointer, a module's alias of a constant unseen from the root, a relative pub use target of a kind the reference refuses, one only a parent answers)"

# ===== `&&` and `||` decided by their left operand (#340) =====
#
# The right operand runs only when the left one does not decide, whatever the
# right operand hoists: a struct, tuple, enum or array literal, an array repeat,
# a `match`, a value `if`, an `orelse`, each under `&&` and `||`, in a `let` and
# in a `while` condition; and after it: a call on the left, a hoisting operator
# nested on the right, a hoisted form on the left, the operator under `!`, as a
# guard, an argument, a returned value and a lambda's body. Each fixture's answer
# is written by hand from what the
# program does (tests/README.md): the port's C is the answer's byte for byte,
# builds as clean C89 at -O2 under the warnings the compiler's own build keeps,
# and runs to the answer's output.
SHORTCIRCUIT_FIXTURES := run_array_literal_right_of_and_in_a_let \
                         run_array_literal_right_of_and_in_a_while \
                         run_array_literal_right_of_or_in_a_let \
                         run_array_literal_right_of_or_in_a_while \
                         run_array_repeat_right_of_and_in_a_let \
                         run_array_repeat_right_of_and_in_a_while \
                         run_array_repeat_right_of_or_in_a_let \
                         run_array_repeat_right_of_or_in_a_while \
                         run_enum_literal_right_of_and_in_a_let \
                         run_enum_literal_right_of_and_in_a_while \
                         run_enum_literal_right_of_or_in_a_let \
                         run_enum_literal_right_of_or_in_a_while \
                         run_match_right_of_and_in_a_let \
                         run_match_right_of_and_in_a_while \
                         run_match_right_of_or_in_a_let \
                         run_match_right_of_or_in_a_while \
                         run_orelse_right_of_and_in_a_let \
                         run_orelse_right_of_and_in_a_while \
                         run_orelse_right_of_or_in_a_let \
                         run_orelse_right_of_or_in_a_while \
                         run_struct_literal_right_of_and_in_a_let \
                         run_struct_literal_right_of_and_in_a_while \
                         run_struct_literal_right_of_or_in_a_let \
                         run_struct_literal_right_of_or_in_a_while \
                         run_tuple_literal_right_of_and_in_a_let \
                         run_tuple_literal_right_of_and_in_a_while \
                         run_tuple_literal_right_of_or_in_a_let \
                         run_tuple_literal_right_of_or_in_a_while \
                         run_value_if_right_of_and_in_a_let \
                         run_value_if_right_of_and_in_a_while \
                         run_value_if_right_of_or_in_a_let \
                         run_value_if_right_of_or_in_a_while \
                         run_call_on_the_left_runs_before_the_hoisted_right \
                         run_hoisted_form_left_of_and \
                         run_hoisted_right_of_and_in_a_guard \
                         run_hoisted_right_of_and_in_a_lambdas_body \
                         run_hoisted_right_of_and_in_a_return \
                         run_hoisted_right_of_and_in_an_argument \
                         run_hoisted_right_of_and_nested_right_of_and \
                         run_hoisted_right_of_and_nested_right_of_or \
                         run_hoisted_right_of_and_under_not
.PHONY: selfhost-shortcircuit
selfhost-shortcircuit: $(EXILC_BIN)
	@$(CAPTURE) check shortcircuit || exit 1; \
	n=0; fail=0; \
	for b in $(SHORTCIRCUIT_FIXTURES); do \
	  test -f tests/shortcircuit/$$b.exl || { echo "selfhost-shortcircuit: MISSING tests/shortcircuit/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/shortcircuit/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(SHORTCIRCUIT_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-shortcircuit: $$b is not in SHORTCIRCUIT_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(SHORTCIRCUIT_FIXTURES); do \
	  f=tests/shortcircuit/$$b.exl; exp=tests/shortcircuit/$$b.expected; ans=tests/shortcircuit/$$b.reference; \
	  rm -f $(C_OUT)/sc_p.c $(C_OUT)/sc_p.err $(C_OUT)/sc_run.txt $(HOST_OUT)/sc_p; \
	  case "$$b" in run_*) ;; *) echo "selfhost-shortcircuit: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-shortcircuit: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-shortcircuit: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-shortcircuit: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/sc_p.c $$f >/dev/null 2>$(C_OUT)/sc_p.err \
	    || { echo "selfhost-shortcircuit: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/sc_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/sc_p.c || { echo "selfhost-shortcircuit: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/sc_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-shortcircuit: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/sc_p $(C_OUT)/sc_p.c $(SYS_HOST) \
	    || { echo "selfhost-shortcircuit: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/sc_p > $(C_OUT)/sc_run.txt 2>&1; \
	  cmp -s $(C_OUT)/sc_run.txt $$exp || { echo "selfhost-shortcircuit: $$b - OUTPUT"; diff $$exp $(C_OUT)/sc_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-shortcircuit: $$b - .expected is not the answer's output"; fail=1; }; \
	done; \
	rm -f $(C_OUT)/sc_p.c $(C_OUT)/sc_p.err $(C_OUT)/sc_run.txt $(HOST_OUT)/sc_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-shortcircuit: no fixture - the operators would go unheld"; exit 1; fi; \
	echo "selfhost-shortcircuit: clean ($$n fixtures: eight forms the lift pass hoists, as the right operand of && and of ||, in a let and in a while condition, and the operators nested, under !, beside a call or a hoisted form on the left, as a guard, an argument, a return and a lambda body - none runs when the left operand decides)"

# ===== the C groups an expression as the program does (#589) =====
#
# C groups operators of one precedence from the left, so a right operand of its own
# operator's precedence keeps its parentheses. The reference dropped them round a sum
# and a product as "commutative": `4 * (7 / 4)` gave 7, `flag == (x == y)` compared
# the flag with `x`, a float's `a + (b + c)` rounded another sum, and `a + (b - 1)`
# with `a` at the top of its type overflowed on the way, which a C compiler takes
# never to happen. Only `&`, `|`, `^`, `&&` and `||` give one value either way and are
# written without. And `[` binds before a prefix `*` or `&`, so the base of a written
# element that starts with one keeps them too, as a read one's did (#489): `(*d)[i] = v`
# was C that cc refuses. Each fixture's answer is written by hand (tests/README.md): the
# port's C is the answer's byte for byte, builds as clean C89 at -O2 and runs to the
# answer's output - and once more with a `long` of 32 bits, as the Amiga has it, for a
# host whose `long` has 64 shows no overflow.
GROUPING_FIXTURES := run_a_comparison_right_of_an_equality_is_made_first \
                     run_a_difference_or_a_shift_right_of_another_is_taken_first \
                     run_a_float_sum_right_of_another_is_added_first \
                     run_a_quotient_right_of_a_product_is_reckoned_first \
                     run_a_signed_sum_stays_in_the_range_the_program_keeps \
                     run_an_element_behind_a_pointer_is_written_there \
                     run_operators_of_one_value_in_either_grouping_are_written_plainly
.PHONY: selfhost-grouping
selfhost-grouping: $(EXILC_BIN)
	@$(CAPTURE) check grouping || exit 1; \
	n=0; fail=0; \
	for b in $(GROUPING_FIXTURES); do \
	  test -f tests/grouping/$$b.exl || { echo "selfhost-grouping: MISSING tests/grouping/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/grouping/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(GROUPING_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-grouping: $$b is not in GROUPING_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(GROUPING_FIXTURES); do \
	  f=tests/grouping/$$b.exl; exp=tests/grouping/$$b.expected; ans=tests/grouping/$$b.reference; \
	  rm -f $(C_OUT)/gr_p.c $(C_OUT)/gr_p.err $(C_OUT)/gr_run.txt $(HOST_OUT)/gr_p $(C_OUT)/gr_p32.c $(C_OUT)/gr_run32.txt $(HOST_OUT)/gr_p32; \
	  case "$$b" in run_*) ;; *) echo "selfhost-grouping: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-grouping: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-grouping: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-grouping: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/gr_p.c $$f >/dev/null 2>$(C_OUT)/gr_p.err \
	    || { echo "selfhost-grouping: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/gr_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/gr_p.c || { echo "selfhost-grouping: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/gr_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-grouping: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/gr_p $(C_OUT)/gr_p.c $(SYS_HOST) \
	    || { echo "selfhost-grouping: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/gr_p > $(C_OUT)/gr_run.txt 2>&1; \
	  cmp -s $(C_OUT)/gr_run.txt $$exp || { echo "selfhost-grouping: $$b - OUTPUT"; diff $$exp $(C_OUT)/gr_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-grouping: $$b - .expected is not the answer's output"; fail=1; continue; }; \
	  sed -e 's/\<long\>/int/g' -e 's/%ld/%d/g' $(C_OUT)/gr_p.c > $(C_OUT)/gr_p32.c; \
	  if ! grep -q '\<int\>' $(C_OUT)/gr_p32.c || grep -q '\<long\>' $(C_OUT)/gr_p32.c; then echo "selfhost-grouping: $$b - its C with a 32-bit long is not one"; fail=1; continue; fi; \
	  cc -O2 -w -I src -o $(HOST_OUT)/gr_p32 $(C_OUT)/gr_p32.c \
	    || { echo "selfhost-grouping: $$b - the C does not build with a 32-bit long"; fail=1; continue; }; \
	  $(HOST_OUT)/gr_p32 > $(C_OUT)/gr_run32.txt 2>&1; \
	  cmp -s $(C_OUT)/gr_run32.txt $$exp || { echo "selfhost-grouping: $$b - OUTPUT with a 32-bit long"; diff $$exp $(C_OUT)/gr_run32.txt | head -4; fail=1; }; \
	done; \
	rm -f $(C_OUT)/gr_p.c $(C_OUT)/gr_p.err $(C_OUT)/gr_run.txt $(HOST_OUT)/gr_p $(C_OUT)/gr_p32.c $(C_OUT)/gr_run32.txt $(HOST_OUT)/gr_p32; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-grouping: no fixture - the rule would go unheld"; exit 1; fi; \
	echo "selfhost-grouping: clean ($$n fixtures: a quotient, a remainder, a product, a comparison, a float's sum and a signed one, each right of an operator of its own precedence, in every width, in what op= gives and at the edge of a 32-bit long; the operators whose grouping cannot be told keep none; an element written through a pointer to its array)"

# ===== an inclusive `for` ends after the last value of its type (#593) =====
#
# `for i in lo..=hi` was a `<=` tested after the step, and a step past the last value of
# a type wraps, or overflows, back into the range: with an end the compiler does not
# know - a variable, a parameter, a range held in a name - the loop never ended where the
# end was that value. Whether there is another turn is asked before the step there, and
# held in a variable of the loop's; an end known to have a value after it keeps the plain
# loop. Each fixture's answer is written by hand (tests/README.md): the port's C is the
# answer's byte for byte, builds as clean C89 at -O2 and runs to the answer's output -
# and once more with a `long` of 32 bits, as the Amiga has it, for an `int` has a value
# past its last one where a `long` has 64.
LASTTURN_FIXTURES := run_a_generic_function_and_a_method \
                     run_a_known_end_keeps_the_plain_loop \
                     run_a_loop_left_or_continued_at_the_last_value \
                     run_a_range_held_in_a_name \
                     run_an_end_read_at_run_time_is_the_last_value_of_its_type \
                     run_an_unsigned_end_at_32_bits \
                     run_every_value_of_a_type \
                     run_loops_in_loops_an_arm_and_a_defer \
                     run_no_turn_and_one \
                     run_the_counter_given_a_value_in_the_body \
                     run_the_last_value_of_each_of_cs_integers
.PHONY: selfhost-lastturn
selfhost-lastturn: $(EXILC_BIN)
	@$(CAPTURE) check lastturn || exit 1; \
	n=0; fail=0; \
	for b in $(LASTTURN_FIXTURES); do \
	  test -f tests/lastturn/$$b.exl || { echo "selfhost-lastturn: MISSING tests/lastturn/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/lastturn/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(LASTTURN_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-lastturn: $$b is not in LASTTURN_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(LASTTURN_FIXTURES); do \
	  f=tests/lastturn/$$b.exl; exp=tests/lastturn/$$b.expected; ans=tests/lastturn/$$b.reference; \
	  rm -f $(C_OUT)/lt_p.c $(C_OUT)/lt_p.err $(C_OUT)/lt_run.txt $(HOST_OUT)/lt_p $(C_OUT)/lt_p32.c $(C_OUT)/lt_run32.txt $(HOST_OUT)/lt_p32; \
	  case "$$b" in run_*) ;; *) echo "selfhost-lastturn: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-lastturn: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-lastturn: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-lastturn: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/lt_p.c $$f >/dev/null 2>$(C_OUT)/lt_p.err \
	    || { echo "selfhost-lastturn: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/lt_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/lt_p.c || { echo "selfhost-lastturn: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/lt_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-lastturn: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/lt_p $(C_OUT)/lt_p.c $(SYS_HOST) \
	    || { echo "selfhost-lastturn: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/lt_p > $(C_OUT)/lt_run.txt 2>&1; \
	  cmp -s $(C_OUT)/lt_run.txt $$exp || { echo "selfhost-lastturn: $$b - OUTPUT"; diff $$exp $(C_OUT)/lt_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-lastturn: $$b - .expected is not the answer's output"; fail=1; continue; }; \
	  sed -e 's/\<long\>/int/g' -e 's/%ld/%d/g' $(C_OUT)/lt_p.c > $(C_OUT)/lt_p32.c; \
	  if ! grep -q '\<int\>' $(C_OUT)/lt_p32.c || grep -q '\<long\>' $(C_OUT)/lt_p32.c; then echo "selfhost-lastturn: $$b - its C with a 32-bit long is not one"; fail=1; continue; fi; \
	  cc -O2 -w -I src -o $(HOST_OUT)/lt_p32 $(C_OUT)/lt_p32.c \
	    || { echo "selfhost-lastturn: $$b - the C does not build with a 32-bit long"; fail=1; continue; }; \
	  $(HOST_OUT)/lt_p32 > $(C_OUT)/lt_run32.txt 2>&1; \
	  cmp -s $(C_OUT)/lt_run32.txt $$exp || { echo "selfhost-lastturn: $$b - OUTPUT with a 32-bit long"; diff $$exp $(C_OUT)/lt_run32.txt | head -4; fail=1; }; \
	done; \
	rm -f $(C_OUT)/lt_p.c $(C_OUT)/lt_p.err $(C_OUT)/lt_run.txt $(HOST_OUT)/lt_p $(C_OUT)/lt_p32.c $(C_OUT)/lt_run32.txt $(HOST_OUT)/lt_p32; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-lastturn: no fixture - the rule would go unheld"; exit 1; fi; \
	echo "selfhost-lastturn: clean ($$n fixtures: an end read at run time at the last value of every integer type, a whole type walked, no turn and one, a continue, a break, a return and a defer in the last turn, the counter given a value, a range held in a name, loops in loops, a generic function and a method; an end known to have a value after it keeps the plain loop)"

# ===== a struct with no fields has a byte (#499) =====
#
# `struct Done { }` was a C struct with no member, which C89 does not have and which gcc
# gives no bytes: in the union of an enum's variants its -O2 lost what another variant had
# written there, and a box or a Vec of one asked its allocator for nothing. It has one
# member now, which no program can name, and every way of making a value writes it. Each
# fixture's answer is written by hand (tests/README.md): the port's C is the answer's byte
# for byte, builds as clean C89 at -O2 and runs to the answer's output.
EMPTYSTRUCT_FIXTURES := run_a_box_and_a_vec_ask_for_their_bytes \
                        run_a_full_variant_beside_an_empty_payload \
                        run_a_value_in_every_place
.PHONY: selfhost-emptystruct
selfhost-emptystruct: $(EXILC_BIN)
	@$(CAPTURE) check emptystruct || exit 1; \
	n=0; fail=0; \
	for b in $(EMPTYSTRUCT_FIXTURES); do \
	  test -f tests/emptystruct/$$b.exl || { echo "selfhost-emptystruct: MISSING tests/emptystruct/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/emptystruct/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(EMPTYSTRUCT_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-emptystruct: $$b is not in EMPTYSTRUCT_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(EMPTYSTRUCT_FIXTURES); do \
	  f=tests/emptystruct/$$b.exl; exp=tests/emptystruct/$$b.expected; ans=tests/emptystruct/$$b.reference; \
	  rm -f $(C_OUT)/es_p.c $(C_OUT)/es_p.err $(C_OUT)/es_run.txt $(HOST_OUT)/es_p; \
	  case "$$b" in run_*) ;; *) echo "selfhost-emptystruct: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-emptystruct: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-emptystruct: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-emptystruct: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/es_p.c $$f >/dev/null 2>$(C_OUT)/es_p.err \
	    || { echo "selfhost-emptystruct: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/es_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/es_p.c || { echo "selfhost-emptystruct: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/es_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-emptystruct: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/es_p $(C_OUT)/es_p.c $(SYS_HOST) \
	    || { echo "selfhost-emptystruct: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/es_p > $(C_OUT)/es_run.txt 2>&1; \
	  cmp -s $(C_OUT)/es_run.txt $$exp || { echo "selfhost-emptystruct: $$b - OUTPUT"; diff $$exp $(C_OUT)/es_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-emptystruct: $$b - .expected is not the answer's output"; fail=1; }; \
	done; \
	rm -f $(C_OUT)/es_p.c $(C_OUT)/es_p.err $(C_OUT)/es_run.txt $(HOST_OUT)/es_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-emptystruct: no fixture - the rule would go unheld"; exit 1; fi; \
	echo "selfhost-emptystruct: clean ($$n fixtures: a full variant beside an empty payload, a box and a Vec under an allocator that counts, a value of no fields in every place one stands)"

# ===== a name in a module is its nearest declaration's (#626, #627, #638, #641, #421, #361) =====
#
# A type's name was asked by its kind before its place: a struct in every scope outward
# before an enum in any, and a root alias or any module's extern type before either - so
# `size_of(Item)` beside a module's own enum was the size of the root's struct. An impl
# took the root's trait of a name before its module's, and gave the type the other
# trait's defaults. A type parameter, then the nearest declaration that names a type,
# whatever its kind, then the prelude's: that is what a name names, and an alias's body
# is read where the alias stands, with nothing of the place that names it. A trait is
# known to an impl, a bound and a supertrait by its whole path, so `==`, `for` and
# `println` ask the prelude's `Eq`, `Iterator` and `Display` and no other trait of the
# name - and where a type has another trait of the name asked for, the refusal says so
# and names both. With them, a generic fn none of whose arguments say a type parameter is no value,
# for there is no instance of it to be. Each fixture's answer is written by hand
# (tests/README.md):
#   run_*     the port's C is the answer's byte for byte, clean C89 at -O2, run to its output
#   refuse_*  the port writes no C and refuses in the answer's line
NEAREST_FIXTURES := refuse_a_bound_by_a_path_that_names_no_trait \
                    refuse_a_c_keyword_in_a_default_of_a_modules_trait \
                    refuse_a_c_type_by_a_module_that_has_none \
                    refuse_a_c_type_by_the_end_of_a_longer_name \
                    refuse_a_c_type_given_an_argument \
                    refuse_a_c_type_named_option_is_farther_than_the_preludes \
                    refuse_a_c_types_bare_name_given_an_argument \
                    refuse_a_derived_eq_under_a_bound_by_the_programs_own \
                    refuse_a_field_called_by_a_trait_of_a_module_named_fn \
                    refuse_a_field_of_an_extern_struct_read_as_the_roots_type \
                    refuse_a_for_over_a_modules_trait_named_iterator \
                    refuse_a_for_over_an_iterator_whose_trait_the_program_wrote_out \
                    refuse_a_generic_fn_whose_type_names_no_parameter_as_an_argument \
                    refuse_a_generic_fn_whose_type_names_no_parameter_in_a_generic_fns_field \
                    refuse_a_generic_fn_whose_type_names_no_parameter_in_a_let \
                    refuse_a_lambda_of_no_type_in_a_default_of_a_modules_trait \
                    refuse_a_method_of_a_modules_enum_called_on_the_roots_struct \
                    refuse_a_modules_alias_beside_a_root_type_of_its_name \
                    refuse_a_modules_bound_met_only_by_the_preludes_eq \
                    refuse_a_modules_iterator_bound_met_only_by_the_preludes \
                    refuse_a_prelude_trait_by_a_modules_path \
                    refuse_a_programs_own_eq_is_no_equal_sign \
                    refuse_a_roots_bound_met_only_by_a_modules_trait \
                    refuse_a_supertrait_met_only_by_the_preludes \
                    refuse_a_trait_by_a_path_that_leads_to_none \
                    refuse_a_type_compared_beside_another_types_own_eq \
                    refuse_a_type_with_a_trait_of_another_name_compared \
                    refuse_an_alias_of_a_name_only_its_readers_type_parameter_has \
                    refuse_an_alias_of_a_type_only_a_module_has \
                    refuse_an_alias_of_another_type_parameter_of_its_reader \
                    refuse_an_alias_of_self_in_a_traits_own_method \
                    refuse_an_externs_alias_of_a_root_alias_of_a_generic \
                    refuse_an_impl_for_a_modules_alias_beside_a_root_type \
                    refuse_equal_by_a_modules_trait_named_eq \
                    refuse_printed_by_a_display_the_program_wrote_out \
                    refuse_printed_by_a_modules_trait_named_display \
                    refuse_two_defaults_of_one_name_from_a_modules_traits \
                    run_a_bound_by_a_traits_path \
                    run_a_c_declaration_names_the_modules_struct_beside_a_root_alias_of_a_list \
                    run_a_c_type_beside_a_root_alias_of_its_name \
                    run_a_c_type_by_its_bare_name \
                    run_a_closure_captures_types_named_as_a_type_parameter \
                    run_a_closures_bound_beside_a_programs_trait_named_fn1 \
                    run_a_closures_bound_without_parameters_beside_a_modules_trait_named_fn0 \
                    run_a_default_of_a_modules_trait_gives_a_result \
                    run_a_derive_is_of_the_preludes_trait \
                    run_a_field_called_by_a_modules_trait_named_fn \
                    run_a_fns_type_parameter_beside_a_root_alias_of_its_name \
                    run_a_generic_enum_nearer_than_a_generic_struct \
                    run_a_lambda_in_a_default_of_the_modules_trait_beside_a_root_one \
                    run_a_lambda_in_the_nearest_traits_default \
                    run_a_lambda_names_the_modules_type_beside_a_root_alias_of_its_name \
                    run_a_modules_generic_struct_named_slice_has_its_own_fields \
                    run_a_modules_own_type_beside_a_root_alias \
                    run_a_modules_type_named_as_the_preludes \
                    run_a_parents_struct_is_nearer_than_the_roots_enum \
                    run_a_path_leads_to_the_nearest_type \
                    run_a_supertrait_by_its_whole_path \
                    run_a_trait_named_eq_in_the_module_around \
                    run_a_traits_path_is_read_from_the_impls_module \
                    run_a_type_parameter_beside_a_root_alias_of_its_name \
                    run_a_wrapper_named_as_the_c_type_it_wraps \
                    run_an_alias_beside_a_type_parameter_of_the_name_in_its_body \
                    run_an_alias_of_an_alias_beside_a_modules_types_of_both_names \
                    run_an_aliass_arguments_are_read_where_they_are_written \
                    run_an_aliass_body_is_read_where_the_alias_stands \
                    run_an_eq_of_a_modules_type_named_as_the_preludes \
                    run_an_externs_annotation_is_read_where_it_stands \
                    run_an_impl_is_of_the_nearest_type \
                    run_an_impl_takes_the_nearest_trait \
                    run_an_impl_takes_the_nearest_trait_of_no_root_one \
                    run_debug_prints_a_type_with_a_display_of_the_programs_own \
                    run_every_place_a_type_is_written_reads_the_nearest \
                    run_printed_by_the_preludes_display_beside_a_modules_own \
                    run_size_of_the_modules_own_enum_beside_a_root_struct \
                    run_the_one_trait_of_a_name_wherever_it_stands \
                    run_the_preludes_closure_bound_beside_a_root_trait_named_fn1 \
                    run_the_preludes_code_beside_the_roots_use_of_its_names \
                    run_the_preludes_eq_beside_another_modules_trait_named_eq \
                    run_the_preludes_iterators_beside_a_root_trait_named_iterator \
                    run_the_preludes_text_reads_its_own_option \
                    run_the_preludes_trait_beside_a_modules_own \
                    run_two_traits_named_eq_on_one_type
.PHONY: selfhost-nearest
selfhost-nearest: $(EXILC_BIN)
	@$(CAPTURE) check nearest || exit 1; \
	nr=0; nf=0; fail=0; \
	mkdir -p $(C_OUT) $(HOST_OUT); \
	for b in $(NEAREST_FIXTURES); do \
	  test -f tests/nearest/$$b.exl || { echo "selfhost-nearest: MISSING tests/nearest/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/nearest/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(NEAREST_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-nearest: $$b is not in NEAREST_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(NEAREST_FIXTURES); do \
	  f=tests/nearest/$$b.exl; exp=tests/nearest/$$b.expected; ans=tests/nearest/$$b.reference; \
	  rm -f $(C_OUT)/nt_p.c $(C_OUT)/nt_p.err $(C_OUT)/nt_p.out $(HOST_OUT)/nt_p; \
	  test -s $$exp || { echo "selfhost-nearest: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-nearest: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  case "$$b" in \
	  run_*) \
	    test "`head -1 $$ans`" = runs || { echo "selfhost-nearest: $$b - an answer that does not run"; fail=1; continue; }; \
	    $(EXILC_BIN) --target c --c-out $(C_OUT)/nt_p.c $$f >/dev/null 2>$(C_OUT)/nt_p.err \
	      || { echo "selfhost-nearest: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/nt_p.err`"; fail=1; continue; }; \
	    test -s $(C_OUT)/nt_p.c || { echo "selfhost-nearest: $$b - EMPTY emitted C"; fail=1; continue; }; \
	    test "c `md5sum < $(C_OUT)/nt_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-nearest: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	    cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/nt_p $(C_OUT)/nt_p.c $(SYS_HOST) \
	      || { echo "selfhost-nearest: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	    $(HOST_OUT)/nt_p > $(C_OUT)/nt_p.out 2>&1; \
	    cmp -s $(C_OUT)/nt_p.out $$exp || { echo "selfhost-nearest: $$b - OUTPUT"; diff $$exp $(C_OUT)/nt_p.out | head -4; fail=1; continue; }; \
	    tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-nearest: $$b - .expected is not the answer's output"; fail=1; continue; }; \
	    nr=$$((nr+1));; \
	  refuse_*) \
	    test "`head -1 $$ans`" = refuses || { echo "selfhost-nearest: $$b - an answer that does not refuse"; fail=1; continue; }; \
	    if $(EXILC_BIN) --target c --c-out $(C_OUT)/nt_p.c $$f >/dev/null 2>$(C_OUT)/nt_p.err; then echo "selfhost-nearest: $$b - the port ACCEPTED it"; fail=1; continue; fi; \
	    test ! -s $(C_OUT)/nt_p.c || { echo "selfhost-nearest: $$b - the port refused it and wrote C"; fail=1; continue; }; \
	    test "`grep -m1 'error:' $(C_OUT)/nt_p.err`" = "`sed -n 2p $$ans`" || { echo "selfhost-nearest: $$b - refused with another line:"; echo "  want: `sed -n 2p $$ans`"; echo "  got:  `grep -m1 'error:' $(C_OUT)/nt_p.err`"; fail=1; continue; }; \
	    tail -n +2 $$ans | cmp -s - $$exp || { echo "selfhost-nearest: $$b - .expected is not the answer's line"; fail=1; continue; }; \
	    nf=$$((nf+1));; \
	  *) echo "selfhost-nearest: $$b has no class prefix (run_, refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/nt_p.c $(C_OUT)/nt_p.err $(C_OUT)/nt_p.out $(HOST_OUT)/nt_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	test $$nr -ge 46 -a $$nf -ge 37 || { echo "selfhost-nearest: $$nr run_ rows and $$nf refuse_ rows passed - each place a name is read in needs its row"; exit 1; }; \
	echo "selfhost-nearest: clean ($$nr run_ rows: a module's type before a farther one in every place a type is written, before a root alias, a C type and the prelude's, and a type parameter before them all; an alias read where it stands; an impl's trait and its defaults from the impl's module outward, and a trait known by its whole path - and $$nf refuse_ rows: a name that names no type or trait there, and a generic fn that is no value)"

# ===== an integer is shown whole, and the same without libc (#622, #623) =====
#
# A derived Debug wrote every integer as an `i32`, a `@debug` print wrote a `c_ulong` by
# `%d`, and a freestanding build wrote nothing at all for a field of a C type `println`
# does not take, or for a float. Each fixture's answer is written by hand
# (tests/README.md) and asked by tools/shown_answer.sh: what the hosted build prints at
# -O2, the same with a `long` of 32 bits, as the Amiga has it, and the same from the
# freestanding build, whose object asks for `__ex_*` and `sys_*` alone - or the line that
# build is refused with, where a print would show a float.
SHOWN_FIXTURES := refuse_a_float_a_payload_may_show \
                  refuse_a_float_a_struct_shows \
                  run_a_float_no_print_shows \
                  run_a_long_past_ten_digits \
                  run_every_integer_a_derived_debug_writes \
                  run_every_integer_of_a_payload \
                  run_every_integer_of_a_struct
.PHONY: selfhost-shown
selfhost-shown: $(EXILC_BIN)
	@$(CAPTURE) check shown || exit 1; \
	nr=0; nf=0; fail=0; mkdir -p $(C_OUT)/shown; \
	for s in tools/shown_answer.sh runtime/freestanding.c runtime/freestanding.h; do test -s $$s || { echo "selfhost-shown: MISSING/EMPTY $$s"; exit 1; }; done; \
	for b in $(SHOWN_FIXTURES); do \
	  test -f tests/shown/$$b.exl || { echo "selfhost-shown: MISSING tests/shown/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/shown/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(SHOWN_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-shown: $$b is not in SHOWN_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(SHOWN_FIXTURES); do \
	  f=tests/shown/$$b.exl; ans=tests/shown/$$b.reference; \
	  rm -f $(C_OUT)/shown/o.c $(C_OUT)/shown/f.c $(C_OUT)/shown/o $(C_OUT)/shown/n $(C_OUT)/shown/f $(C_OUT)/shown/answer; \
	  test -s $$ans || { echo "selfhost-shown: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  case "$$b" in \
	  run_*) nr=$$((nr+1)); last='freestanding: the same';; \
	  refuse_*) nf=$$((nf+1)); last='freestanding exit 1';; \
	  *) echo "selfhost-shown: $$b has no class prefix (run_, refuse_)"; fail=1; continue;; esac; \
	  { grep -qx runs $$ans && grep -q '^with a 32-bit long:' $$ans && grep -qx "$$last" $$ans; } \
	    || { echo "selfhost-shown: $$b - its answer is not one of its class"; fail=1; continue; }; \
	  if grep -qE '^exit [1-9]|: not clean C89|^not clean C89|: it is not one|: cc fails|: asks libc|: does not link' $$ans; then echo "selfhost-shown: $$b - an answer in which a build or a run fails"; fail=1; continue; fi; \
	  sh tools/shown_answer.sh $(EXILC_BIN) $$f $(C_OUT)/shown > $(C_OUT)/shown/answer 2>&1; \
	  cmp -s $$ans $(C_OUT)/shown/answer || { echo "selfhost-shown: $$b - the port answers otherwise"; diff $$ans $(C_OUT)/shown/answer | head -6; fail=1; }; \
	done; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-shown: a class is empty ($$nr run, $$nf refused) - the rule would go unheld"; exit 1; fi; \
	echo "selfhost-shown: clean ($$nr programs show every integer of a field and of a payload whole, by a @debug print and a derived Debug, with a 32-bit long and without libc too; $$nf refused without libc, where a print would show a float)"

# ===== a float literal is the number of its type nearest to what is written (#590) =====
#
# The port gathered the digits into one f64 and scaled it by a power of ten, which is
# exact for fifteen digits and small exponents only: pi written to twenty digits was
# one step off, the largest f64 came out `inf.0`, and an exponent of twenty digits
# never came out at all. An f32 is read as one, not rounded from an f64. Each fixture's
# answer is written by hand (tests/README.md), the other side of each `==` a quotient
# of whole numbers with no rounding in it: the port's C is the answer's byte for byte,
# builds as clean C89 at -O2 and runs to the answer's output. A literal past the
# largest number of its type is refused, held in src/lex_errors.
.PHONY: selfhost-floatlit
FLOATLIT_FIXTURES := run_a_long_decimal_is_the_nearest_number \
                     run_an_f32_is_rounded_once \
                     run_the_ends_of_each_type
selfhost-floatlit: $(EXILC_BIN)
	@$(CAPTURE) check floatlit || exit 1; \
	n=0; fail=0; \
	for b in $(FLOATLIT_FIXTURES); do \
	  test -f tests/floatlit/$$b.exl || { echo "selfhost-floatlit: MISSING tests/floatlit/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/floatlit/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(FLOATLIT_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-floatlit: $$b is not in FLOATLIT_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(FLOATLIT_FIXTURES); do \
	  f=tests/floatlit/$$b.exl; exp=tests/floatlit/$$b.expected; ans=tests/floatlit/$$b.reference; \
	  rm -f $(C_OUT)/fl_p.c $(C_OUT)/fl_p.err $(C_OUT)/fl_run.txt $(HOST_OUT)/fl_p; \
	  case "$$b" in run_*) ;; *) echo "selfhost-floatlit: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-floatlit: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-floatlit: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-floatlit: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/fl_p.c $$f >/dev/null 2>$(C_OUT)/fl_p.err \
	    || { echo "selfhost-floatlit: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/fl_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/fl_p.c || { echo "selfhost-floatlit: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/fl_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-floatlit: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/fl_p $(C_OUT)/fl_p.c $(SYS_HOST) \
	    || { echo "selfhost-floatlit: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/fl_p > $(C_OUT)/fl_run.txt 2>&1; \
	  cmp -s $(C_OUT)/fl_run.txt $$exp || { echo "selfhost-floatlit: $$b - OUTPUT"; diff $$exp $(C_OUT)/fl_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-floatlit: $$b - .expected is not the answer's output"; fail=1; }; \
	done; \
	rm -f $(C_OUT)/fl_p.c $(C_OUT)/fl_p.err $(C_OUT)/fl_run.txt $(HOST_OUT)/fl_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-floatlit: no fixture - the values would go unheld"; exit 1; fi; \
	echo "selfhost-floatlit: clean ($$n fixtures: decimals of twenty digits and more, the half way between two numbers and a hair to either side of it, an f32 that is not rounded by way of an f64, the largest and the smallest number of each type)"

# ===== `t op= e`, and an assignment runs its place first (506) =====
#
# `t op= e` is `t = t op e` with the place run once: each of the ten operators on
# a variable, a field, an element and a pointee; an index, a field reached
# through a call and a call's pointee run once and before the value; a lambda in
# the value, sibling scopes and the bodies of `with` and `defer`; the target's
# type kept; `>>=` still closing two generic levels. `=` runs its place before
# its value (the user, 2026-12-08), whatever order the C compiler would give the
# two sides of its own `=`: where the value may call, where a block in it assigns
# what the place reads (#585), where the place calls and the value reads what that
# call changes (#587), and where the array the place reads was lent by a range
# that stands in a name (#588). Each fixture's answer is
# written by hand (tests/README.md): the port's C is the answer's byte for
# byte, builds as clean C89 at -O2 under the warnings the compiler's own build
# keeps, and runs to the answer's output. The refusals stand in src/parse_errors
# and src/tc_errors, an owner's field in tests/viewmatrix, a path and what an
# extern var holds in tests/assigntarget.
COMPOUNDASSIGN_FIXTURES := run_add_assign_on_a_variable_a_field_an_element_and_a_pointee \
                           run_assign_at_an_element_a_range_held_in_a_name_lent_runs_the_index_first \
                           run_assign_through_a_pointer_a_block_of_the_value_repoints_runs_the_pointer_first \
                           run_assign_through_a_pointer_the_value_repoints_runs_the_pointer_first \
                           run_bitand_assign_on_a_variable_a_field_an_element_and_a_pointee \
                           run_bitor_assign_on_a_variable_a_field_an_element_and_a_pointee \
                           run_bitxor_assign_on_a_variable_a_field_an_element_and_a_pointee \
                           run_compound_assign_at_a_calling_index_with_a_calm_value_runs_the_index_once \
                           run_compound_assign_at_an_index_the_value_changes_runs_the_place_once \
                           run_compound_assign_at_elements_named_by_locals_holds_nothing \
                           run_compound_assign_in_a_lambdas_arm_reading_its_captures \
                           run_compound_assign_in_sibling_scopes_with_bodies_of_with_and_defer \
                           run_compound_assign_keeps_the_targets_type \
                           run_compound_assign_reads_its_target_before_a_value_that_changes_it \
                           run_compound_assign_whose_target_a_block_of_the_value_assigns_reads_it_first \
                           run_compound_assign_whose_value_holds_a_capturing_lambda \
                           run_compound_assign_whose_value_or_target_no_call_changes_holds_nothing \
                           run_div_assign_on_a_variable_a_field_an_element_and_a_pointee \
                           run_element_at_a_calling_index_runs_its_index_once_before_the_value \
                           run_element_of_a_calling_base_at_a_calling_index_runs_each_once_in_order \
                           run_field_through_a_call_returning_a_pointer_runs_the_call_once_before_the_value \
                           run_mul_assign_on_a_variable_a_field_an_element_and_a_pointee \
                           run_plain_assign_at_a_field_index_the_value_changes_runs_the_index_first \
                           run_plain_assign_at_an_element_of_a_slice_the_value_changes_runs_the_element_first \
                           run_plain_assign_at_an_index_a_block_of_the_value_assigns_runs_the_index_first \
                           run_plain_assign_at_an_index_a_lambda_captures_by_reference_holds_the_index \
                           run_plain_assign_at_an_index_a_method_on_its_struct_changes_runs_the_index_first \
                           run_plain_assign_at_an_index_a_sub_slice_lends_runs_the_index_first \
                           run_plain_assign_at_an_index_computed_or_cast_from_a_local_the_value_changes_runs_the_index_first \
                           run_plain_assign_at_an_index_inside_a_with_over_it_runs_the_index_first \
                           run_plain_assign_at_an_index_its_value_lends_under_a_further_form_runs_the_index_first \
                           run_plain_assign_at_an_index_lent_before_in_a_further_form_runs_the_index_first \
                           run_plain_assign_at_an_index_lent_in_each_expression_form_runs_the_index_first \
                           run_plain_assign_at_an_index_lent_in_each_statement_form_runs_the_index_first \
                           run_plain_assign_at_an_index_lent_in_the_index_of_another_assigned_place_runs_the_index_first \
                           run_plain_assign_at_an_index_lent_through_a_field_or_an_element_runs_the_index_first \
                           run_plain_assign_at_an_index_read_through_a_pointer_runs_the_index_first \
                           run_plain_assign_at_an_index_the_value_changes_through_a_pointer_runs_the_index_first \
                           run_plain_assign_in_a_lambda_body_at_an_index_it_captures_by_reference_runs_the_index_first \
                           run_plain_assign_in_a_lambda_body_at_an_index_it_lends_runs_the_index_first \
                           run_plain_assign_in_a_loop_at_an_index_lent_further_down_runs_the_index_first \
                           run_plain_assign_of_a_comparison_by_a_types_own_eq_runs_the_index_first \
                           run_plain_assign_through_a_pointer_the_value_repoints_wherever_it_is_kept_runs_the_pointer_first \
                           run_plain_assign_through_a_pointer_whose_field_the_value_reads_holds_nothing \
                           run_plain_assign_to_a_field_of_a_deref_the_value_repoints_runs_the_pointer_first \
                           run_plain_assign_to_a_field_through_a_call_runs_the_place_first \
                           run_plain_assign_to_a_nested_place_whose_inner_index_the_value_changes \
                           run_plain_assign_to_an_element_at_a_calling_index_runs_the_place_first \
                           run_plain_assign_to_the_pointee_of_a_call_runs_the_place_first \
                           run_plain_assign_whose_place_calls_beside_a_value_no_call_changes_holds_nothing \
                           run_plain_assign_whose_place_calls_reads_what_the_call_left \
                           run_plain_assign_whose_value_calls_inside_each_form_runs_the_index_first \
                           run_pointee_of_a_call_runs_the_call_once_before_the_value \
                           run_rem_assign_on_a_variable_a_field_an_element_and_a_pointee \
                           run_shl_assign_on_a_variable_a_field_an_element_and_a_pointee \
                           run_shr_assign_after_a_type_closing_two_generic_levels_on_the_same_characters \
                           run_shr_assign_on_a_variable_a_field_an_element_and_a_pointee \
                           run_sub_assign_on_a_variable_a_field_an_element_and_a_pointee
.PHONY: selfhost-compoundassign
selfhost-compoundassign: $(EXILC_BIN)
	@$(CAPTURE) check compoundassign || exit 1; \
	n=0; fail=0; \
	for b in $(COMPOUNDASSIGN_FIXTURES); do \
	  test -f tests/compoundassign/$$b.exl || { echo "selfhost-compoundassign: MISSING tests/compoundassign/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/compoundassign/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(COMPOUNDASSIGN_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-compoundassign: $$b is not in COMPOUNDASSIGN_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(COMPOUNDASSIGN_FIXTURES); do \
	  f=tests/compoundassign/$$b.exl; exp=tests/compoundassign/$$b.expected; ans=tests/compoundassign/$$b.reference; \
	  rm -f $(C_OUT)/ca_p.c $(C_OUT)/ca_p.err $(C_OUT)/ca_run.txt $(HOST_OUT)/ca_p; \
	  case "$$b" in run_*) ;; *) echo "selfhost-compoundassign: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-compoundassign: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-compoundassign: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-compoundassign: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/ca_p.c $$f >/dev/null 2>$(C_OUT)/ca_p.err \
	    || { echo "selfhost-compoundassign: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ca_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/ca_p.c || { echo "selfhost-compoundassign: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/ca_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-compoundassign: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/ca_p $(C_OUT)/ca_p.c $(SYS_HOST) \
	    || { echo "selfhost-compoundassign: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/ca_p > $(C_OUT)/ca_run.txt 2>&1; \
	  cmp -s $(C_OUT)/ca_run.txt $$exp || { echo "selfhost-compoundassign: $$b - OUTPUT"; diff $$exp $(C_OUT)/ca_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-compoundassign: $$b - .expected is not the answer's output"; fail=1; }; \
	done; \
	rm -f $(C_OUT)/ca_p.c $(C_OUT)/ca_p.err $(C_OUT)/ca_run.txt $(HOST_OUT)/ca_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-compoundassign: no fixture - the operators would go unheld"; exit 1; fi; \
	echo "selfhost-compoundassign: clean ($$n fixtures: the ten operators on a variable, a field, an element and a pointee, the place run once and before the value - an index, a field through a call, a call's pointee, a base and its index - a lambda in the value, sibling scopes, with and defer bodies, the target's type, >>= after two generic levels, and = running its place first where both sides call)"

# ===== an `if` ending a block nobody takes the value of is a statement (#503, #505, #504) =====
#
# The last statement of a block whose value is thrown away - the body of a `for`
# over an iterator, the block of an arm of a `match` that is a statement - is an
# `if` / `else`, its branches blocks of statements or one expression each, with
# its `else if` chain and the `if`s of its branches. It is a statement there, as
# it is ending a function with no result: a value one of its branches leaves is
# refused as anywhere a statement stands, and where the block's value is taken
# the refusal for a branch that is not one expression stays (src/tc_errors). The
# bare body of an arm of a statement `match` is read as its block would be: an
# `if` there is a statement too (#505). Whatever else stands last in such a block,
# or is such an arm's bare body, is held to what a statement is held to: a call
# stands, a value nobody takes is refused (#504, src/tc_errors), an owner nobody
# binds too (tests/move); where the value is taken it stays a value. An `if` that
# ends a function with a result is that result, held to the signature as any other
# value there (#572): one of another type is refused, whatever body it ends
# (src/tc_errors), and the rows here give theirs. Each fixture's answer is
# written by hand (tests/README.md): the port's C is the answer's byte for byte,
# builds as clean C89 at -O2 and runs to the answer's output; a row that
# allocates links the ledger of tests/letview, which exits 3 on a block released
# twice or one it never handed out, and ends in `ledger-live 0`.
TAILIF_FIXTURES := run_bare_values_of_a_match_whose_value_is_taken_stay_values \
                   run_else_if_chain_as_the_bare_body_of_a_statement_arm \
                   run_else_if_chain_last_in_a_for_over_an_iterator \
                   run_else_if_with_no_final_else_last_in_a_for_over_an_iterator \
                   run_if_else_ending_a_function_gives_its_result \
                   run_if_else_ending_each_kind_of_body_gives_its_result \
                   run_if_else_inside_a_branch_that_is_one_expression \
                   run_if_else_last_in_a_for_over_a_programs_own_iterator \
                   run_if_else_last_in_a_for_over_a_range \
                   run_if_else_last_in_a_for_over_a_vec_iter \
                   run_if_else_last_in_a_function_with_no_result \
                   run_if_else_last_in_an_arm_block_inside_a_for_over_an_iterator \
                   run_if_else_last_in_an_arm_block_of_a_statement_match \
                   run_if_else_of_int_calls_as_the_bare_body_of_a_statement_arm \
                   run_if_else_of_one_call_each_as_the_bare_body_of_a_statement_arm \
                   run_if_else_of_one_call_each_last_in_a_for_over_an_iterator \
                   run_if_else_of_one_call_each_last_in_a_statement_arm_block \
                   run_if_else_of_statements_as_the_bare_body_of_a_statement_arm \
                   run_if_else_whose_branches_own_strings_last_in_a_for_over_an_iterator \
                   run_if_else_whose_then_branch_is_one_call_last_in_a_for_over_an_iterator \
                   run_if_else_with_jumps_last_in_a_for_over_an_iterator \
                   run_if_with_a_return_as_the_bare_body_of_a_statement_arm \
                   run_if_with_break_and_continue_as_the_bare_body_of_a_statement_arm \
                   run_if_with_no_else_as_the_bare_body_of_a_statement_arm \
                   run_int_call_last_in_a_for_over_an_iterator_is_a_statement \
                   run_int_calls_as_bare_bodies_of_a_statement_arm \
                   run_value_shaped_if_else_as_an_arms_value_stays_a_value
.PHONY: selfhost-tailif
selfhost-tailif: $(EXILC_BIN)
	@$(CAPTURE) check tailif || exit 1; \
	n=0; fail=0; mkdir -p $(C_OUT) $(HOST_OUT); \
	for s in tests/letview/ledger_stub.c tests/letview/ledger_control.c; do test -s $$s || { echo "selfhost-tailif: MISSING/EMPTY $$s"; exit 1; }; done; \
	: > $(HOST_OUT)/ti_ctl; : > $(C_OUT)/ti_ctl.out; \
	cc -ansi -pedantic -Wall -Werror -o $(HOST_OUT)/ti_ctl tests/letview/ledger_control.c tests/letview/ledger_stub.c \
	  || { echo "selfhost-tailif: the ledger control does not build"; exit 1; }; \
	$(HOST_OUT)/ti_ctl > $(C_OUT)/ti_ctl.out 2>&1; rc=$$?; \
	{ [ $$rc -eq 3 ] && grep -q '^second free of a block$$' $(C_OUT)/ti_ctl.out; } \
	  || { echo "selfhost-tailif: the ledger does not see a block released twice, or leaves it readable (rc $$rc) - every row would read clean"; exit 1; }; \
	for b in $(TAILIF_FIXTURES); do \
	  test -f tests/tailif/$$b.exl || { echo "selfhost-tailif: MISSING tests/tailif/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/tailif/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(TAILIF_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-tailif: $$b is not in TAILIF_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(TAILIF_FIXTURES); do \
	  f=tests/tailif/$$b.exl; exp=tests/tailif/$$b.expected; ans=tests/tailif/$$b.reference; \
	  : > $(C_OUT)/ti_p.c; : > $(C_OUT)/ti_p.err; : > $(C_OUT)/ti_p_run.txt; : > $(HOST_OUT)/ti_p; \
	  case "$$b" in run_*) ;; *) echo "selfhost-tailif: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-tailif: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-tailif: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-tailif: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/ti_p.c $$f >/dev/null 2>$(C_OUT)/ti_p.err \
	    || { echo "selfhost-tailif: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ti_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/ti_p.c || { echo "selfhost-tailif: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/ti_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-tailif: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/ti_p $(C_OUT)/ti_p.c tests/letview/ledger_stub.c $(SYS_HOST) \
	    || { echo "selfhost-tailif: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/ti_p > $(C_OUT)/ti_p_run.txt 2>&1; \
	  cmp -s $(C_OUT)/ti_p_run.txt $$exp || { echo "selfhost-tailif: $$b - OUTPUT"; diff $$exp $(C_OUT)/ti_p_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-tailif: $$b - .expected is not the answer's output"; fail=1; }; \
	done; \
	: > $(C_OUT)/ti_p.c; : > $(C_OUT)/ti_p.err; : > $(C_OUT)/ti_p_run.txt; : > $(HOST_OUT)/ti_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-tailif: no fixture - the rule would go unheld"; exit 1; fi; \
	echo "selfhost-tailif: clean ($$n fixtures: an if ending a for over an iterator or a statement arm block, or the bare body of a statement arm, is a statement - blocks of statements, one call a branch, else-if chains, nested branches, jumps and owners; a call there nobody takes stands; an if or a match whose value is taken, a for over a range and a function with no result as before; an if ending a function with a result, a method, a lambda is that result)"

# ===== An assignment over the value a variable holds (#584) =====
#
# A literal is written a part at a time, straight into the place it goes. Given
# to a variable that holds a value already, one whose later part reads that
# variable - by its name, by a call, through an address the function took anywhere
# - or writes it would read the new value's part for the old one's: `q = Pt { x:
# q.y, y: q.x }` gave `y` twice. It is written straight only where every part is
# known to leave the variable alone, and any other is built whole first and
# copied. Each fixture's answer is written by hand (tests/README.md): the port's C
# is the answer's byte for byte, builds as clean C89 at -O2 and runs to the
# answer's output, linked with the ledger of tests/letview, which exits 3 on a
# block released twice or one it never handed out. A global's rows stand in
# tests/assigntarget, a place's in tests/compoundassign.
ASSIGNOVER_FIXTURES := run_box_over_itself_in_a_branch_reads_the_variable \
                       run_enum_over_itself_a_member_reads_the_variable \
                       run_literal_in_a_branch_reads_the_variable_it_is_given_to \
                       run_literal_reads_the_variable_through_its_address \
                       run_literal_that_leaves_the_variable_alone_is_built_in_place \
                       run_struct_over_a_base_a_field_reads_the_variable \
                       run_struct_over_itself_a_later_field_reads_the_variable \
                       run_tuple_and_array_over_themselves_a_later_part_reads_the_variable \
                       run_value_that_writes_the_variable_it_is_given_to
.PHONY: selfhost-assignover
selfhost-assignover: $(EXILC_BIN)
	@$(CAPTURE) check assignover || exit 1; \
	n=0; fail=0; mkdir -p $(C_OUT) $(HOST_OUT); \
	for s in tests/letview/ledger_stub.c tests/letview/ledger_control.c; do test -s $$s || { echo "selfhost-assignover: MISSING/EMPTY $$s"; exit 1; }; done; \
	: > $(HOST_OUT)/ao_ctl; : > $(C_OUT)/ao_ctl.out; \
	cc -ansi -pedantic -Wall -Werror -o $(HOST_OUT)/ao_ctl tests/letview/ledger_control.c tests/letview/ledger_stub.c \
	  || { echo "selfhost-assignover: the ledger control does not build"; exit 1; }; \
	$(HOST_OUT)/ao_ctl > $(C_OUT)/ao_ctl.out 2>&1; rc=$$?; \
	{ [ $$rc -eq 3 ] && grep -q '^second free of a block$$' $(C_OUT)/ao_ctl.out; } \
	  || { echo "selfhost-assignover: the ledger does not see a block released twice (rc $$rc) - every row would read clean"; exit 1; }; \
	for b in $(ASSIGNOVER_FIXTURES); do \
	  test -f tests/assignover/$$b.exl || { echo "selfhost-assignover: MISSING tests/assignover/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/assignover/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(ASSIGNOVER_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-assignover: $$b is not in ASSIGNOVER_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(ASSIGNOVER_FIXTURES); do \
	  f=tests/assignover/$$b.exl; exp=tests/assignover/$$b.expected; ans=tests/assignover/$$b.reference; \
	  : > $(C_OUT)/ao_p.c; : > $(C_OUT)/ao_p.err; : > $(C_OUT)/ao_p_run.txt; : > $(HOST_OUT)/ao_p; \
	  case "$$b" in run_*) ;; *) echo "selfhost-assignover: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-assignover: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-assignover: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-assignover: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/ao_p.c $$f >/dev/null 2>$(C_OUT)/ao_p.err \
	    || { echo "selfhost-assignover: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ao_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/ao_p.c || { echo "selfhost-assignover: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/ao_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-assignover: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/ao_p $(C_OUT)/ao_p.c tests/letview/ledger_stub.c $(SYS_HOST) \
	    || { echo "selfhost-assignover: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/ao_p > $(C_OUT)/ao_p_run.txt 2>&1; \
	  cmp -s $(C_OUT)/ao_p_run.txt $$exp || { echo "selfhost-assignover: $$b - OUTPUT"; diff $$exp $(C_OUT)/ao_p_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-assignover: $$b - .expected is not the answer's output"; fail=1; }; \
	done; \
	: > $(C_OUT)/ao_p.c; : > $(C_OUT)/ao_p.err; : > $(C_OUT)/ao_p_run.txt; : > $(HOST_OUT)/ao_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-assignover: no fixture - the rule would go unheld"; exit 1; fi; \
	echo "selfhost-assignover: clean ($$n fixtures: a struct, a variant, a tuple, an array and a box given to a variable a part of them reads or writes - by its name, by a call, through its address, in a branch, over a base, in what a block assigns or defers - is built whole first; a literal that leaves the variable alone is written straight into it)"

# ===== `let _` as many times as a scope wants (#500, #506) =====
#
# `let _ = e;` may come again in one scope, inside the scope of another and where
# a parameter is named `_`: each is a binding of its own, living to its scope's
# end, and `_` reads the last one before the read. A `_` in `let (...)` is one as
# well, so the pattern may hold it twice and a scope may hold two such `let`s
# (#506). Every other name keeps the
# rules of the scope pass (src/tc_errors). Each fixture's answer is written by
# hand (tests/README.md): the port's C is the answer's byte for byte, builds as
# clean C89 at -O2 and runs to the answer's output; a row that allocates links
# the ledger of tests/letview, which exits 3 on a block released twice or one it
# never handed out, and ends in `ledger-live 0`.
LETWILD_FIXTURES := run_let_tuple_of_two_underscores \
                    run_let_tuple_of_two_underscores_then_underscore_read \
                    run_let_tuple_underscore_beside_let_underscore \
                    run_let_tuple_underscore_twice_in_a_loop_body \
                    run_let_tuple_with_underscore_twice_in_one_scope \
                    run_let_underscore_beside_a_match_arms_wildcard \
                    run_let_underscore_in_a_block_inside_a_second_one \
                    run_let_underscore_in_a_block_inside_another \
                    run_let_underscore_in_sibling_blocks \
                    run_let_underscore_read_by_a_lambda \
                    run_let_underscore_three_owners_in_one_scope \
                    run_let_underscore_twice_in_a_loop_body \
                    run_let_underscore_twice_in_one_block \
                    run_let_underscore_where_a_parameter_is_named_underscore \
                    run_let_underscore_with_a_type
.PHONY: selfhost-letwild
selfhost-letwild: $(EXILC_BIN)
	@$(CAPTURE) check letwild || exit 1; \
	n=0; fail=0; mkdir -p $(C_OUT) $(HOST_OUT); \
	for s in tests/letview/ledger_stub.c tests/letview/ledger_control.c; do test -s $$s || { echo "selfhost-letwild: MISSING/EMPTY $$s"; exit 1; }; done; \
	: > $(HOST_OUT)/lw_ctl; : > $(C_OUT)/lw_ctl.out; \
	cc -ansi -pedantic -Wall -Werror -o $(HOST_OUT)/lw_ctl tests/letview/ledger_control.c tests/letview/ledger_stub.c \
	  || { echo "selfhost-letwild: the ledger control does not build"; exit 1; }; \
	$(HOST_OUT)/lw_ctl > $(C_OUT)/lw_ctl.out 2>&1; rc=$$?; \
	{ [ $$rc -eq 3 ] && grep -q '^second free of a block$$' $(C_OUT)/lw_ctl.out; } \
	  || { echo "selfhost-letwild: the ledger does not see a block released twice, or leaves it readable (rc $$rc) - every row would read clean"; exit 1; }; \
	for b in $(LETWILD_FIXTURES); do \
	  test -f tests/letwild/$$b.exl || { echo "selfhost-letwild: MISSING tests/letwild/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/letwild/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(LETWILD_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-letwild: $$b is not in LETWILD_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(LETWILD_FIXTURES); do \
	  f=tests/letwild/$$b.exl; exp=tests/letwild/$$b.expected; ans=tests/letwild/$$b.reference; \
	  : > $(C_OUT)/lw_p.c; : > $(C_OUT)/lw_p.err; : > $(C_OUT)/lw_p_run.txt; : > $(HOST_OUT)/lw_p; \
	  case "$$b" in run_*) ;; *) echo "selfhost-letwild: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-letwild: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-letwild: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-letwild: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/lw_p.c $$f >/dev/null 2>$(C_OUT)/lw_p.err \
	    || { echo "selfhost-letwild: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/lw_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/lw_p.c || { echo "selfhost-letwild: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/lw_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-letwild: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/lw_p $(C_OUT)/lw_p.c tests/letview/ledger_stub.c $(SYS_HOST) \
	    || { echo "selfhost-letwild: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/lw_p > $(C_OUT)/lw_p_run.txt 2>&1; \
	  cmp -s $(C_OUT)/lw_p_run.txt $$exp || { echo "selfhost-letwild: $$b - OUTPUT"; diff $$exp $(C_OUT)/lw_p_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-letwild: $$b - .expected is not the answer's output"; fail=1; }; \
	done; \
	: > $(C_OUT)/lw_p.c; : > $(C_OUT)/lw_p.err; : > $(C_OUT)/lw_p_run.txt; : > $(HOST_OUT)/lw_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-letwild: no fixture - the rule would go unheld"; exit 1; fi; \
	echo "selfhost-letwild: clean ($$n fixtures: let _ twice and three times in one block, in a block inside another, in a loop body, beside a wildcard arm, over a parameter named _, typed, read by a lambda, each owner released once; _ in let (...) twice in a pattern, in a scope, in a loop body and beside let _)"

# ===== a block no path leaves at its end gives no value and is asked none (#509, #507) =====
#
# A block each path of which ends in `return`, `break` or `continue` - an
# `if` / `else` each branch of which does, a `match` each arm of which does, a
# `loop` no `break` leaves - is never left at its end, so it gives no value and
# none is asked of it: it takes the type asked where the value stands - the end
# of a function with a result, a `let` with a type, the arm or the branch beside
# it that gives one. A branch of a value `if` may be such a block, and a `defer`
# in it - or in an `if`, a loop or an arm inside it - runs on the way out. A `let` with no
# type whose every branch leaves has no type to take and is refused, and a call
# that does not come back is no way out (src/tc_errors). Each fixture's answer is
# written by hand (tests/README.md): the port's C is the answer's byte for byte,
# builds as clean C89 at -O2 and runs to the answer's output; a row that
# allocates links the ledger of tests/letview, which exits 3 on a block released
# twice or one it never handed out, and ends in `ledger-live 0`.
LEAVING_FIXTURES := run_arm_block_ending_in_a_loop_whose_inner_loop_breaks \
                    run_arm_block_ending_in_a_loop_without_break_ends_a_function \
                    run_arm_block_ending_in_a_match_of_returns_ends_a_function \
                    run_arm_block_ending_in_an_else_if_chain_of_returns_ends_a_function \
                    run_arm_block_ending_in_an_if_else_of_returns_ends_a_function \
                    run_arm_blocks_breaking_or_continuing_end_a_loop_body \
                    run_arm_owning_a_vec_returns_from_a_match_ending_a_function \
                    run_branch_owning_a_vec_ends_in_a_loop_without_break \
                    run_continue_and_break_of_a_loop_in_a_defer_stay_its_own \
                    run_defer_in_a_branch_ending_in_an_if_whose_branches_all_return \
                    run_defer_in_a_branch_holding_an_owner \
                    run_defer_in_a_branch_of_an_if_ending_a_function \
                    run_defer_in_a_branch_of_an_if_that_is_an_arm \
                    run_defer_in_a_branch_that_breaks \
                    run_defer_in_a_for_inside_a_branch_that_returns \
                    run_defer_in_a_loop_ending_a_branch \
                    run_defer_in_a_then_that_returns_beside_an_untyped_let \
                    run_defer_in_an_arm_block_inside_a_branch \
                    run_defer_in_an_else_that_returns_runs_on_the_way_out \
                    run_defer_in_an_if_inside_a_branch_that_returns \
                    run_defer_of_a_loop_body_runs_when_a_branch_breaks \
                    run_defer_of_a_loop_body_runs_when_a_branch_continues \
                    run_defer_of_the_function_runs_when_a_branch_returns \
                    run_if_branch_owning_a_vec_returns_beside_a_value \
                    run_if_else_of_returns_ends_a_function \
                    run_if_ending_a_function_one_branch_returning \
                    run_if_values_whose_other_branch_continues_or_breaks \
                    run_let_else_whose_else_ends_in_a_loop_without_break \
                    run_loop_with_its_own_break_in_a_value_in_a_defer \
                    run_loop_without_break_ends_a_function \
                    run_match_ending_a_function_one_arm_a_value_one_returning \
                    run_match_of_returns_ends_a_function_giving_a_bool \
                    run_match_of_returns_ends_a_function_giving_a_result \
                    run_match_of_returns_ends_a_function_giving_a_str \
                    run_return_in_a_lambda_in_a_defer_leaves_the_lambda \
                    run_return_in_a_value_beside_a_defer_runs_the_defer \
                    run_try_beside_a_defer_runs_the_defer \
                    run_typed_let_takes_a_match_of_returns \
                    run_typed_let_takes_a_match_whose_arms_continue_or_break \
                    run_typed_let_takes_a_match_whose_other_arm_returns \
                    run_typed_let_takes_an_if_of_returns \
                    run_typed_let_takes_an_if_whose_branch_returns_after_statements \
                    run_typed_let_takes_an_owner_from_a_match_whose_other_arm_returns \
                    run_untyped_let_takes_a_match_whose_first_arm_returns \
                    run_untyped_let_takes_a_match_whose_other_arm_returns \
                    run_untyped_let_takes_an_if_whose_else_returns \
                    run_untyped_let_takes_an_if_whose_then_returns \
                    run_untyped_let_takes_an_owner_from_an_if_whose_else_returns
.PHONY: selfhost-leaving
selfhost-leaving: $(EXILC_BIN)
	@$(CAPTURE) check leaving || exit 1; \
	n=0; fail=0; mkdir -p $(C_OUT) $(HOST_OUT); \
	for s in tests/letview/ledger_stub.c tests/letview/ledger_control.c; do test -s $$s || { echo "selfhost-leaving: MISSING/EMPTY $$s"; exit 1; }; done; \
	: > $(HOST_OUT)/lv_ctl; : > $(C_OUT)/lv_ctl.out; \
	cc -ansi -pedantic -Wall -Werror -o $(HOST_OUT)/lv_ctl tests/letview/ledger_control.c tests/letview/ledger_stub.c \
	  || { echo "selfhost-leaving: the ledger control does not build"; exit 1; }; \
	$(HOST_OUT)/lv_ctl > $(C_OUT)/lv_ctl.out 2>&1; rc=$$?; \
	{ [ $$rc -eq 3 ] && grep -q '^second free of a block$$' $(C_OUT)/lv_ctl.out; } \
	  || { echo "selfhost-leaving: the ledger does not see a block released twice, or leaves it readable (rc $$rc) - every row would read clean"; exit 1; }; \
	for b in $(LEAVING_FIXTURES); do \
	  test -f tests/leaving/$$b.exl || { echo "selfhost-leaving: MISSING tests/leaving/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/leaving/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(LEAVING_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-leaving: $$b is not in LEAVING_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(LEAVING_FIXTURES); do \
	  f=tests/leaving/$$b.exl; exp=tests/leaving/$$b.expected; ans=tests/leaving/$$b.reference; \
	  : > $(C_OUT)/lv_p.c; : > $(C_OUT)/lv_p.err; : > $(C_OUT)/lv_p_run.txt; : > $(HOST_OUT)/lv_p; \
	  case "$$b" in run_*) ;; *) echo "selfhost-leaving: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-leaving: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-leaving: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-leaving: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/lv_p.c $$f >/dev/null 2>$(C_OUT)/lv_p.err \
	    || { echo "selfhost-leaving: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/lv_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/lv_p.c || { echo "selfhost-leaving: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/lv_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-leaving: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/lv_p $(C_OUT)/lv_p.c tests/letview/ledger_stub.c $(SYS_HOST) \
	    || { echo "selfhost-leaving: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/lv_p > $(C_OUT)/lv_p_run.txt 2>&1; \
	  cmp -s $(C_OUT)/lv_p_run.txt $$exp || { echo "selfhost-leaving: $$b - OUTPUT"; diff $$exp $(C_OUT)/lv_p_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-leaving: $$b - .expected is not the answer's output"; fail=1; }; \
	done; \
	: > $(C_OUT)/lv_p.c; : > $(C_OUT)/lv_p.err; : > $(C_OUT)/lv_p_run.txt; : > $(HOST_OUT)/lv_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-leaving: no fixture - the rule would go unheld"; exit 1; fi; \
	echo "selfhost-leaving: clean ($$n fixtures: a match ending a function with a result, each arm returning, its arm block ending in an if / else, an else-if chain, a match of returns or a loop with no break; a typed let of a match or an if of returns; an untyped let of an if one branch of which returns, each way round, after statements, by continue or break; an if ending a function one branch returning; a let-else ending in a loop; owners in an arm or a branch that returns released once; a defer in a branch that leaves, in a for, an if, a loop or an arm inside it, and the function's or a loop body's defer, run on the way out; a loop with its own break in a value in a defer, a loop's own continue and break as statements of a defer, a return or a try beside a defer running it, a lambda's return in a defer leaving the lambda; and the shapes that built before as they were)"

# ===== `type Item = B;` reads `B` in the impl's module (#502) =====
#
# An associated type an impl inside a module binds by a bare name is that
# module's type - in an inline module, in a module of its own file, in a nested
# one, in two modules each with a type of the name, and through a generic
# function's `I::Item`; by its path and at the
# top level it reads as before, and a bare name of another module's type is
# refused (src/tc_errors). Each fixture's answer is written by hand
# (tests/README.md): the port's C is the answer's byte for byte, builds as clean
# C89 at -O2 and runs to the answer's output.
MODITEM_FIXTURES := run_item_at_the_top_level \
                    run_item_named_bare_in_a_module_of_its_own_file \
                    run_item_named_bare_in_a_nested_module \
                    run_item_named_bare_in_an_inline_module \
                    run_item_named_bare_in_two_modules_each_with_its_own_type \
                    run_item_named_bare_is_the_modules_type \
                    run_item_named_bare_read_through_a_generic_function \
                    run_item_named_by_its_path_in_a_module
.PHONY: selfhost-moditem
selfhost-moditem: $(EXILC_BIN)
	@$(CAPTURE) check moditem || exit 1; \
	n=0; fail=0; mkdir -p $(C_OUT) $(HOST_OUT); \
	for b in $(MODITEM_FIXTURES); do \
	  test -f tests/moditem/$$b.exl || { echo "selfhost-moditem: MISSING tests/moditem/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/moditem/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(MODITEM_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-moditem: $$b is not in MODITEM_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(MODITEM_FIXTURES); do \
	  f=tests/moditem/$$b.exl; exp=tests/moditem/$$b.expected; ans=tests/moditem/$$b.reference; \
	  : > $(C_OUT)/mi_p.c; : > $(C_OUT)/mi_p.err; : > $(C_OUT)/mi_p_run.txt; : > $(HOST_OUT)/mi_p; \
	  case "$$b" in run_*) ;; *) echo "selfhost-moditem: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-moditem: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-moditem: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-moditem: $$b - an answer that does not run"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/mi_p.c $$f >/dev/null 2>$(C_OUT)/mi_p.err \
	    || { echo "selfhost-moditem: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/mi_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/mi_p.c || { echo "selfhost-moditem: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/mi_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-moditem: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/mi_p $(C_OUT)/mi_p.c $(SYS_HOST) \
	    || { echo "selfhost-moditem: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/mi_p > $(C_OUT)/mi_p_run.txt 2>&1; \
	  cmp -s $(C_OUT)/mi_p_run.txt $$exp || { echo "selfhost-moditem: $$b - OUTPUT"; diff $$exp $(C_OUT)/mi_p_run.txt | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-moditem: $$b - .expected is not the answer's output"; fail=1; }; \
	done; \
	: > $(C_OUT)/mi_p.c; : > $(C_OUT)/mi_p.err; : > $(C_OUT)/mi_p_run.txt; : > $(HOST_OUT)/mi_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$n -lt 1 ]; then echo "selfhost-moditem: no fixture - the rule would go unheld"; exit 1; fi; \
	echo "selfhost-moditem: clean ($$n fixtures: a bare Item in an inline module, a file module, a nested module and two modules with one name, the element being the module's own type, read through a generic function; by its path and at the top level as before)"

# ===== a block that stands where a value does is a scope (#74, #341, #431) =====
#
# A match arm's body, a guard and a branch of a value `if` the lift pass gave
# statements - the lowered `&&` and `||` among them - and a `with` body release
# what they declare at their end, once, inside the path that ran them; a jump in
# an arm releases what its loop body declared. The rules that come with it hold
# there too: a `defer` there may not read what the block releases (#83), an owner
# it declares is moved on every branch or none (#411), a view of what a block
# releases does not leave it, as its value or through an assignment (#174, #434),
# and the right operand of `&&` or `||` consumes no owner (#432). Every row links
# the ledger of tests/letview, which exits 3 on a block released twice or one it
# never handed out:
#   run_*     the answer by hand - the run's output, ending in `ledger-live 0` -
#             the port's C the answer's byte for byte, clean C89 at -O2
#   refuse_*  the port writes no C and refuses in the answer's line
BLOCKSCOPE_FIXTURES := refuse_arm_owner_moved_on_one_branch \
                       refuse_defer_in_a_with_body_reads_its_owner \
                       refuse_defer_in_an_arm_reads_the_arms_owner \
                       refuse_owner_consumed_in_a_hoisted_right_of_and \
                       refuse_owner_consumed_in_a_hoisted_right_of_or \
                       refuse_owner_consumed_right_of_and \
                       refuse_owner_consumed_right_of_and_in_an_argument \
                       refuse_owner_consumed_right_of_and_in_an_if_condition \
                       refuse_owner_consumed_right_of_or \
                       refuse_element_of_an_if_blocks_vec_of_views_pushed_outside \
                       refuse_element_of_an_if_blocks_vec_of_views_returned_by_a_call \
                       refuse_view_of_a_temporary_in_a_value_if_branch \
                       refuse_view_of_an_if_blocks_owner_returned_by_a_call \
                       refuse_view_of_a_loop_bodys_owner_assigned_outside \
                       refuse_view_of_an_arm_blocks_owner_assigned_outside \
                       refuse_view_of_an_arm_owner_as_the_arms_value \
                       refuse_view_of_an_if_blocks_owner_assigned_outside \
                       refuse_view_of_an_if_blocks_owner_pushed_into_an_outer_vec \
                       refuse_view_of_an_if_blocks_owner_pushed_through_a_call \
                       refuse_view_of_an_if_blocks_owner_stored_in_an_outer_field \
                       refuse_view_of_an_if_blocks_owner_stored_through_a_call \
                       run_arm_owner_moved_on_both_branches \
                       run_arm_yields_its_own_owner \
                       run_defer_in_a_with_body_consumes_its_owner \
                       run_defer_in_an_arm_consumes_the_arms_owner \
                       run_element_copied_out_of_a_blocks_vec_through_a_call \
                       run_element_of_an_if_blocks_vec_of_outer_views_returned_by_a_call \
                       run_element_read_out_of_a_blocks_vec_pushed_outside \
                       run_hoisted_owner_in_a_guard \
                       run_hoisted_owner_in_a_value_if_branch \
                       run_hoisted_owner_in_an_arm_block \
                       run_hoisted_owner_in_an_arm_value \
                       run_hoisted_owner_right_of_and \
                       run_hoisted_owner_right_of_and_in_a_while_condition \
                       run_hoisted_owner_right_of_or \
                       run_live_owner_released_at_a_let_else_return \
                       run_loop_owner_released_at_a_break_in_an_arm \
                       run_loop_owner_released_at_a_continue_in_an_arm \
                       run_own_let_consumed_right_of_and_beside_a_live_owner \
                       run_own_let_consumed_right_of_or_beside_a_live_owner \
                       run_own_let_in_a_with_body \
                       run_own_let_in_an_arm_statement_block \
                       run_own_let_in_an_arm_value_block \
                       run_owner_borrowed_right_of_and \
                       run_owner_consumed_in_a_hoisted_left_of_and \
                       run_owner_consumed_left_of_or \
                       run_value_read_through_a_view_assigned_outside_an_if_block \
                       run_value_read_through_a_view_of_an_arm_owner \
                       run_view_of_an_arm_owner_read_in_the_arm \
                       run_view_of_an_outer_owner_assigned_in_a_loop_body \
                       run_view_of_an_outer_owner_assigned_in_an_arm_block \
                       run_view_of_an_outer_owner_assigned_in_an_if_block \
                       run_view_of_an_outer_owner_in_a_value_if_branch \
                       run_view_of_an_outer_owner_pushed_into_an_outer_vec \
                       run_view_of_an_outer_owner_pushed_through_a_call \
                       run_view_of_an_outer_owner_returned_by_a_call \
                       run_view_of_an_outer_owner_stored_in_an_outer_field \
                       run_view_of_an_outer_owner_stored_through_a_call
.PHONY: selfhost-blockscope
selfhost-blockscope: $(EXILC_BIN)
	@$(CAPTURE) check blockscope || exit 1; \
	n=0; nr=0; nf=0; fail=0; \
	mkdir -p $(C_OUT) $(HOST_OUT); \
	rm -f $(HOST_OUT)/bs_ctl $(C_OUT)/bs_ctl.out; \
	for s in tests/letview/ledger_stub.c tests/letview/ledger_control.c; do test -s $$s || { echo "selfhost-blockscope: MISSING/EMPTY $$s"; exit 1; }; done; \
	cc -ansi -pedantic -Wall -Werror -o $(HOST_OUT)/bs_ctl tests/letview/ledger_control.c tests/letview/ledger_stub.c \
	  || { echo "selfhost-blockscope: the ledger control does not build"; exit 1; }; \
	$(HOST_OUT)/bs_ctl > $(C_OUT)/bs_ctl.out 2>&1; rc=$$?; \
	{ [ $$rc -eq 3 ] && grep -q '^second free of a block$$' $(C_OUT)/bs_ctl.out; } \
	  || { echo "selfhost-blockscope: the ledger does not see a block released twice, or leaves it readable (rc $$rc) - every row would read clean"; exit 1; }; \
	for b in $(BLOCKSCOPE_FIXTURES); do \
	  test -f tests/blockscope/$$b.exl || { echo "selfhost-blockscope: MISSING tests/blockscope/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/blockscope/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(BLOCKSCOPE_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-blockscope: $$b is not in BLOCKSCOPE_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(BLOCKSCOPE_FIXTURES); do \
	  f=tests/blockscope/$$b.exl; exp=tests/blockscope/$$b.expected; ans=tests/blockscope/$$b.reference; \
	  rm -f $(C_OUT)/bs_p.c $(C_OUT)/bs_p.err $(C_OUT)/bs_p.out $(HOST_OUT)/bs_p; \
	  test -s $$exp || { echo "selfhost-blockscope: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-blockscope: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  case "$$b" in \
	  run_*) \
	    test "`head -1 $$ans`" = runs || { echo "selfhost-blockscope: $$b - an answer that does not run"; fail=1; continue; }; \
	    $(EXILC_BIN) --target c --c-out $(C_OUT)/bs_p.c $$f >/dev/null 2>$(C_OUT)/bs_p.err \
	      || { echo "selfhost-blockscope: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/bs_p.err`"; fail=1; continue; }; \
	    test -s $(C_OUT)/bs_p.c || { echo "selfhost-blockscope: $$b - EMPTY emitted C"; fail=1; continue; }; \
	    test "c `md5sum < $(C_OUT)/bs_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-blockscope: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	    cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/bs_p $(C_OUT)/bs_p.c tests/letview/ledger_stub.c $(SYS_HOST) \
	      || { echo "selfhost-blockscope: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	    $(HOST_OUT)/bs_p > $(C_OUT)/bs_p.out 2>&1; rc=$$?; \
	    if grep -q '^second free of a block$$\|^free of a block never handed out$$' $(C_OUT)/bs_p.out; then echo "selfhost-blockscope: $$b - `grep -m1 'free' $(C_OUT)/bs_p.out` (exit $$rc)"; fail=1; continue; fi; \
	    test "`tail -1 $(C_OUT)/bs_p.out`" = "ledger-live 0" || { echo "selfhost-blockscope: $$b - the ledger ends `tail -1 $(C_OUT)/bs_p.out`, not ledger-live 0"; fail=1; continue; }; \
	    cmp -s $(C_OUT)/bs_p.out $$exp || { echo "selfhost-blockscope: $$b - OUTPUT"; diff $$exp $(C_OUT)/bs_p.out | head -4; fail=1; continue; }; \
	    tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-blockscope: $$b - .expected is not the answer's output"; fail=1; continue; }; \
	    nr=$$((nr+1));; \
	  refuse_*) \
	    test "`head -1 $$ans`" = refuses || { echo "selfhost-blockscope: $$b - an answer that does not refuse"; fail=1; continue; }; \
	    if $(EXILC_BIN) --target c --c-out $(C_OUT)/bs_p.c $$f >/dev/null 2>$(C_OUT)/bs_p.err; then echo "selfhost-blockscope: $$b - the port ACCEPTED it"; fail=1; continue; fi; \
	    test ! -s $(C_OUT)/bs_p.c || { echo "selfhost-blockscope: $$b - the port refused it and wrote C"; fail=1; continue; }; \
	    test "`grep -m1 'error:' $(C_OUT)/bs_p.err`" = "`sed -n 2p $$ans`" || { echo "selfhost-blockscope: $$b - refused with another line:"; echo "  want: `sed -n 2p $$ans`"; echo "  got:  `grep -m1 'error:' $(C_OUT)/bs_p.err`"; fail=1; continue; }; \
	    tail -n +2 $$ans | cmp -s - $$exp || { echo "selfhost-blockscope: $$b - .expected is not the answer's line"; fail=1; continue; }; \
	    nf=$$((nf+1));; \
	  *) echo "selfhost-blockscope: $$b has no class prefix (run_, refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/bs_p.c $(C_OUT)/bs_p.err $(C_OUT)/bs_p.out $(HOST_OUT)/bs_p $(HOST_OUT)/bs_ctl $(C_OUT)/bs_ctl.out; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	test $$nr -ge 37 -a $$nf -ge 21 || { echo "selfhost-blockscope: $$nr run_ rows and $$nf refuse_ rows passed - each context, each jump and each rule needs its row"; exit 1; }; \
	echo "selfhost-blockscope: clean (the ledger sees a block released twice; $$nr run_ rows release each owner once, only on the path that ran - arms, guards, value-if branches, && and ||, with bodies, jumps in arms, a let-else return - and $$nf refuse_ rows keep a defer, a one-branch move, a view and a consume on an operand's right out of them)"

# ===== a borrow is held to the end of what it points at (#532, #539, #541, #543, #551, #562, #566 - #571, #608, #613 - #617) =====
#
# An address or a view is good while what it points at is there: a variable of a
# loop's body until the next turn writes over it - after a `break` none does -,
# what a pattern bound until its arm ends, what a list or a box holds until the
# list or the box is released, at the end of its block or, before the `defer`s
# run, of its function, and what came in by value until the function ends. It is
# refused where it is read after that, or where it goes somewhere the walk does
# not follow - into a list, out by `return` -, and a value left behind and given
# anew is not. Every way counts: a `try` leaves as a `return` does, a loop may
# not turn, a `continue` skips what stands after it, a second name leads where
# the first one does, a base gives the fields a literal does not write. A
# payload read out of a part of an owner is a view of the owner and is not
# handed out by `return`, and a box lent out of a field, an element or a payload
# is on loan from that owner. A callee stores where the pointers lead that it
# was handed, in a struct it was handed by value too; a variable that holds its
# own address is written through it; `(*p).f` is `p.f`, or where `*p` is a
# pointer too, a field of what that one points at; a pointer aimed anew through
# its own address leads there from then on; what `replace` takes out of a place
# is what stood there. What is a copy, or the caller's, or given anew on every
# way, is let go (the rows of #571, refused before), and so is what a
# callee reads out of a struct when its type tells it from the local's address
# beside it (#608). The compiler has 400 MB and a minute for a row: three of
# sixteen loops in one another took 3 GB and more while each level doubled the
# work, and eight of forty calls in one another had no end (#583). Rows that
# allocate link the ledger of tests/letview, which paints a block when it is
# released:
#   run_*     the answer by hand - the run's output, ending in `ledger-live 0`
#             where the row allocates - the port's C the answer's byte for byte,
#             clean C89 at -O2
#   refuse_*  the port writes no C and refuses in the answer's line
BORROWEND_FIXTURES := refuse_address_a_callee_made_of_a_locals_bytes \
                      refuse_address_a_callee_stores_through_a_calls_result \
                      refuse_address_a_callee_wrote_of_bytes_in_a_local \
                      refuse_address_of_a_local_out_of_a_list_used_up \
                      refuse_address_of_a_part_a_callee_wrote \
                      refuse_address_put_into_a_list_a_call_gives \
                      refuse_address_put_into_a_mut_parameter_and_read_in_the_next_turn \
                      refuse_address_put_into_a_parameter_that_came_by_value \
                      refuse_address_put_into_a_parameter_through_another_struct \
                      refuse_address_stored_a_step_beyond_a_pointer \
                      refuse_address_stored_by_a_generic_under_a_struct_by_value \
                      refuse_address_stored_by_a_method_that_takes_itself_by_value \
                      refuse_address_stored_past_a_box_of_a_struct_by_value \
                      refuse_address_stored_through_a_calls_result \
                      refuse_address_stored_through_a_pointer_moved_by_bytes \
                      refuse_address_stored_two_calls_down_under_a_struct_by_value \
                      refuse_address_stored_two_steps_beyond_a_pointer \
                      refuse_address_stored_two_steps_under_a_struct_by_value \
                      refuse_address_stored_under_a_field_of_a_struct_by_value \
                      refuse_address_stored_under_a_field_of_a_variable_by_value \
                      refuse_address_stored_under_a_parameter_handed_on_by_value \
                      refuse_address_stored_under_a_payload_of_an_enum_by_value \
                      refuse_address_stored_under_a_struct_in_a_struct_by_value \
                      refuse_address_stored_under_an_element_of_an_array_by_value \
                      refuse_address_stored_under_an_option_by_value \
                      refuse_address_two_steps_from_a_call_in_a_call \
                      refuse_address_two_steps_from_a_cast \
                      refuse_address_two_steps_from_a_field_by_value \
                      refuse_address_two_steps_from_a_reborrow \
                      refuse_address_two_steps_from_a_second_name \
                      refuse_address_two_steps_from_an_element_by_value \
                      refuse_address_two_steps_from_one_way_of_an_if \
                      refuse_arm_let_of_its_block_by_a_let_as_the_returned_value \
                      refuse_arm_let_of_its_block_cast_as_the_returned_value \
                      refuse_arm_owning_payload_borrowed_past_the_arm \
                      refuse_arm_payload_a_callee_pushed_into_a_list_of_a_field \
                      refuse_arm_payload_a_callee_stored_in_one_of_two \
                      refuse_arm_payload_a_callee_stored_there_or_in_its_own \
                      refuse_arm_payload_a_callee_stored_two_links_down \
                      refuse_arm_payload_a_callee_stored_under_a_field_it_was_given \
                      refuse_arm_payload_a_callee_stored_where_nobody_knows \
                      refuse_arm_payload_a_callees_callee_stored \
                      refuse_arm_payload_a_loops_condition_kept_read_there_next_turn \
                      refuse_arm_payload_as_the_matchs_value \
                      refuse_arm_payload_beside_a_turn_let_kept_by_a_break \
                      refuse_arm_payload_by_a_let_as_the_returned_value \
                      refuse_arm_payload_held_by_a_field \
                      refuse_arm_payload_in_a_list_a_struct_leads_to \
                      refuse_arm_payload_in_a_list_in_an_enum_of_two \
                      refuse_arm_payload_in_a_list_returned \
                      refuse_arm_payload_in_a_loops_body \
                      refuse_arm_payload_in_a_struct_handed_out_and_left_by_a_break \
                      refuse_arm_payload_in_a_struct_handed_to_a_function_pointer \
                      refuse_arm_payload_in_a_struct_of_a_branch_in_the_arm \
                      refuse_arm_payload_in_a_struct_of_the_arm \
                      refuse_arm_payload_in_a_struct_of_the_arm_by_a_call \
                      refuse_arm_payload_in_a_struct_of_the_arm_in_a_list \
                      refuse_arm_payload_kept_by_a_break \
                      refuse_arm_payload_kept_by_a_seal \
                      refuse_arm_payload_of_a_struct_variant \
                      refuse_arm_payload_pushed_into_a_list \
                      refuse_arm_payload_pushed_into_a_list_nobody_here_knows \
                      refuse_arm_payload_pushed_through_a_pointer_a_callee_picked \
                      refuse_arm_payload_pushed_through_a_pointer_a_struct_gives \
                      refuse_arm_payload_read_after_the_arm \
                      refuse_arm_payload_stored_by_a_callee \
                      refuse_arm_payload_stored_by_a_callee_in_a_part \
                      refuse_arm_payload_stored_by_a_guard_that_fails \
                      refuse_arm_payload_stored_by_the_callee_of_a_callee_that_hands_on \
                      refuse_arm_payload_stored_by_the_first_value_of_an_if \
                      refuse_arm_payload_stored_by_the_right_of_an_and \
                      refuse_arm_payload_stored_deep_under_what_was_linked_later \
                      refuse_arm_payload_stored_through_a_field_either_way_leads \
                      refuse_arm_payload_through_a_pointer \
                      refuse_arm_payload_two_links_down_in_a_closed_block \
                      refuse_arm_slice_of_a_payload_array \
                      refuse_base_field_it_gave_returned \
                      refuse_base_given_by_a_call_holds_a_local_text \
                      refuse_base_holds_a_local_text \
                      refuse_base_in_a_new_node \
                      refuse_base_lent_to_a_callee_whose_error_names_a_local_text \
                      refuse_base_past_the_fields_told_apart \
                      refuse_base_picked_by_a_branch \
                      refuse_base_stored_through_the_callers_pointer \
                      refuse_base_through_a_function_that_fills \
                      refuse_block_owner_in_a_struct_of_the_block \
                      refuse_block_owner_in_a_struct_of_the_turn \
                      refuse_block_owner_of_a_turn_through_a_pointer_a_call_gave \
                      refuse_block_owner_stored_through_a_copy_of_an_outer_pointer \
                      refuse_block_owner_stored_through_a_pointer_out_of_an_outer_list \
                      refuse_block_owner_through_a_pointer_a_call_gave \
                      refuse_block_owner_through_a_pointer_to_a_list_or_a_variable \
                      refuse_block_owner_through_a_pointer_to_a_variable_or_a_list \
                      refuse_block_value_that_holds_a_view_of_the_blocks_owner \
                      refuse_box_a_callee_lent_into_a_struct_returned \
                      refuse_box_a_for_walks_past_lent_and_returned \
                      refuse_box_freed_under_a_name_in_brackets \
                      refuse_box_in_a_field_lent_by_a_cast_returned \
                      refuse_box_in_a_field_lent_by_a_reborrow_returned \
                      refuse_box_lent_and_put_into_a_struct_returned \
                      refuse_box_lent_by_a_cast_a_defer_frees \
                      refuse_box_lent_by_a_cast_freed_and_returned \
                      refuse_box_lent_by_a_reborrow_and_freed \
                      refuse_box_lent_into_a_struct_returned \
                      refuse_box_lent_out_of_a_box_in_two_steps_returned \
                      refuse_box_lent_out_of_a_box_returned \
                      refuse_box_lent_out_of_a_box_that_came_as_a_parameter \
                      refuse_box_lent_out_of_a_field_in_a_field_returned \
                      refuse_box_lent_out_of_a_field_in_a_pair_of_a_walk \
                      refuse_box_lent_out_of_a_field_past_its_block \
                      refuse_box_lent_out_of_a_field_put_into_a_list \
                      refuse_box_lent_out_of_a_field_read_in_the_next_turn \
                      refuse_box_lent_out_of_a_field_returned \
                      refuse_box_lent_out_of_a_field_stored_in_a_parameter \
                      refuse_box_lent_out_of_a_generic_struct_returned \
                      refuse_box_lent_out_of_a_let_else_returned \
                      refuse_box_lent_out_of_a_pair_of_a_walk_returned \
                      refuse_box_lent_out_of_a_parameter_by_value_returned \
                      refuse_box_lent_out_of_a_payload_a_callee_gives \
                      refuse_box_lent_out_of_a_payload_read_in_the_next_turn \
                      refuse_box_lent_out_of_a_payload_returned \
                      refuse_box_lent_out_of_an_arrays_element_returned \
                      refuse_box_lent_out_of_an_element_past_the_block \
                      refuse_box_lent_out_of_an_element_returned \
                      refuse_box_lent_out_of_an_elements_field_past_the_block \
                      refuse_box_lent_out_of_an_elements_field_returned \
                      refuse_box_lent_out_of_what_a_for_walks_past \
                      refuse_box_lent_out_through_a_name_returned \
                      refuse_box_lent_through_a_pointer_read_in_the_next_turn \
                      refuse_box_lent_through_the_fields_address_by_a_cast \
                      refuse_box_lent_through_the_fields_address_past_the_block \
                      refuse_box_lent_through_the_fields_address_returned \
                      refuse_box_lent_to_a_callee_that_gives_it_back \
                      refuse_box_lent_to_write_returned \
                      refuse_box_of_a_guarded_arm_lent_and_freed \
                      refuse_box_of_a_let_else_lent_and_freed \
                      refuse_box_of_a_list_by_its_address_past_the_block \
                      refuse_box_of_a_named_payload_lent_and_freed \
                      refuse_box_of_a_nested_pattern_lent_and_freed \
                      refuse_box_of_a_payload_a_callee_lent_returned \
                      refuse_box_of_a_payload_nobody_holds_past_the_arm \
                      refuse_box_out_of_a_pair_of_a_walk_past_the_block \
                      refuse_box_payload_beside_a_plain_one_returned \
                      refuse_box_payload_of_an_enum_with_a_plain_one_returned \
                      refuse_box_that_came_as_a_parameter_lent_and_returned \
                      refuse_condition_reads_a_view_the_body_ends \
                      refuse_context_a_call_built_with_its_fields_crossed \
                      refuse_context_a_call_of_itself_is_given_crossed \
                      refuse_context_built_of_anothers_fields_crossed \
                      refuse_context_built_on_another_and_stored_through \
                      refuse_context_given_a_new_value_with_its_fields_crossed \
                      refuse_context_handed_on_with_its_fields_crossed \
                      refuse_context_that_is_one_of_two \
                      refuse_context_whose_fields_a_callee_crossed \
                      refuse_context_whose_fields_are_crossed_by_a_second_name \
                      refuse_counters_address_in_the_struct_by_value_itself \
                      refuse_counters_address_stored_by_a_method_by_value \
                      refuse_counters_address_stored_under_a_struct_by_value \
                      refuse_counters_address_stored_under_a_variable_by_value \
                      refuse_counters_address_stored_under_an_array_by_value \
                      refuse_defer_of_a_block_reads_a_view_of_the_blocks_owner \
                      refuse_defer_reads_a_copy_of_a_payload \
                      refuse_defer_reads_a_part_through_a_struct_of_the_block \
                      refuse_defer_reads_a_payload_of_a_released_owner \
                      refuse_defer_reads_a_slice_of_what_a_function_pointer_gave \
                      refuse_defer_reads_a_view_a_later_defer_ends \
                      refuse_defer_reads_a_view_a_push_ended \
                      refuse_defer_reads_a_view_of_a_released_owner \
                      refuse_defer_reads_a_view_of_a_value_param \
                      refuse_defer_reads_a_view_of_a_value_param_past_a_return \
                      refuse_defer_reads_a_view_of_one_of_two_the_function_may_return \
                      refuse_defer_reads_a_view_of_the_first_of_two_owners \
                      refuse_defer_reads_a_view_of_the_second_of_two_owners \
                      refuse_defer_reads_a_view_of_what_went_there_on_one_way \
                      refuse_defer_reads_the_address_of_an_element \
                      refuse_defer_reads_the_text_of_a_string \
                      refuse_defer_run_by_a_continue_reads_a_view_of_the_turns_owner \
                      refuse_early_error_beside_an_owning_value \
                      refuse_early_error_borrows_an_arena_of_the_function \
                      refuse_early_error_of_a_callee_that_leaves_by_return \
                      refuse_early_error_of_a_callee_that_leaves_by_try \
                      refuse_early_error_of_a_try_borrows_a_local \
                      refuse_early_error_of_a_try_not_used_borrows_a_local \
                      refuse_early_error_two_calls_deep \
                      refuse_early_none_beside_a_payload_that_borrows \
                      refuse_element_a_callee_wrote_of_a_list_of_addresses \
                      refuse_element_an_inner_loop_reads_in_the_outer_ones_next_turn \
                      refuse_element_as_the_value_of_its_lists_block \
                      refuse_element_field_kept_past_the_block \
                      refuse_element_field_of_a_box_in_a_struct_returned \
                      refuse_element_field_of_a_box_returned \
                      refuse_element_given_by_a_callee_handed_the_slice \
                      refuse_element_given_by_a_callee_kept_past_the_block \
                      refuse_element_held_by_a_field_past_the_block \
                      refuse_element_kept_past_its_lists_block \
                      refuse_element_of_a_payloads_list_out_of_a_struct \
                      refuse_element_of_an_array_a_call_gave_returned \
                      refuse_element_of_an_array_keeps_the_others \
                      refuse_element_of_an_array_through_a_pointer_returned \
                      refuse_element_pushed_into_an_outer_list \
                      refuse_element_returned \
                      refuse_element_slice_of_an_array_a_call_gave_returned \
                      refuse_element_through_a_named_slice_kept_past_the_block \
                      refuse_field_filled_by_a_callee_on_one_way_returned \
                      refuse_field_of_a_context_a_callee_gives \
                      refuse_field_of_a_context_by_value_stored_through_by_a_name \
                      refuse_field_of_a_context_given_another_and_stored_through \
                      refuse_field_of_a_context_given_another_in_a_loop \
                      refuse_field_of_a_context_given_another_on_one_way \
                      refuse_field_of_a_mut_parameter_stored_through_what_a_callee_gives \
                      refuse_field_of_a_part_stored_through_what_a_callee_gives \
                      refuse_field_of_a_payload_stored_through_what_a_callee_gives \
                      refuse_field_of_a_struct_by_value_stored_one_step_away \
                      refuse_field_of_a_struct_by_value_stored_through_names \
                      refuse_field_of_a_struct_by_value_stored_two_steps_away \
                      refuse_field_of_a_struct_in_a_struct_stored_under_another \
                      refuse_field_of_a_variable_by_value_stored_two_steps_away \
                      refuse_field_of_a_whole_or_of_a_part_stored_through_what_a_callee_gives \
                      refuse_field_of_either_of_two_stored_through_what_a_callee_gives \
                      refuse_field_of_one_node_by_value_stored_beyond_another \
                      refuse_field_of_one_struct_by_value_stored_under_another \
                      refuse_field_stored_through_a_cast_by_way_of_bytes \
                      refuse_field_stored_through_a_cast_into_the_middle \
                      refuse_field_stored_through_the_callees_copy_of_the_struct \
                      refuse_field_stored_through_what_a_callee_gives \
                      refuse_field_with_a_lets_address_stored_two_steps_away \
                      refuse_field_with_a_locals_address_read_in_brackets \
                      refuse_field_with_an_element_read_after_a_push \
                      refuse_field_written_through_a_struct_read_out_of_its_own_bytes \
                      refuse_guard_reads_a_view_a_push_ended \
                      refuse_index_of_a_replace_read_out_of_the_turn_before \
                      refuse_index_read_through_a_turn_let \
                      refuse_iterator_of_a_map_read_in_the_turn_after_a_remove \
                      refuse_last_of_many_fields_of_a_context_stored_through \
                      refuse_lets_address_stored_under_a_struct_by_value \
                      refuse_list_picked_by_a_match_holds_a_local \
                      refuse_list_with_an_arm_payload_given_by_the_arm \
                      refuse_local_a_callee_stores_in_what_a_call_gives \
                      refuse_local_in_a_field_by_functions_that_call_each_other \
                      refuse_local_left_in_the_field_a_second_name_does_not_write \
                      refuse_local_pushed_into_a_list_an_extern_function_gives \
                      refuse_local_put_in_an_array_returned \
                      refuse_local_returned_by_functions_that_call_each_other \
                      refuse_local_stored_by_functions_that_call_each_other \
                      refuse_local_stored_through_a_pointer_to_a_name_that_is_gone \
                      refuse_locals_address_a_callee_moved_to_a_field_as_another \
                      refuse_locals_address_a_callee_stores_through_a_box \
                      refuse_locals_address_a_callee_wrote_as_bytes \
                      refuse_locals_address_a_callee_wrote_out_of_a_struct \
                      refuse_locals_address_a_method_moved_to_a_field_as_another \
                      refuse_locals_address_a_step_past_what_was_taken \
                      refuse_locals_address_a_walk_stored_through_bytes \
                      refuse_locals_address_another_callee_made_bytes_of \
                      refuse_locals_address_hidden_as_another_type_and_handed_on \
                      refuse_locals_address_hidden_by_another_callee_and_handed_on \
                      refuse_locals_address_in_a_node_handed_to_a_function_pointer \
                      refuse_locals_address_in_a_struct_read_as_another_before_it_was_filled \
                      refuse_locals_address_kept_as_bytes_and_handed_on_as_its_type \
                      refuse_locals_address_kept_in_a_field_of_another_type \
                      refuse_locals_address_out_of_an_array_handed_over \
                      refuse_locals_address_out_of_calls_forty_deep_returned \
                      refuse_locals_address_put_into_a_field_by_a_replace \
                      refuse_locals_address_put_into_a_list_read_as_another \
                      refuse_locals_address_read_as_a_field_of_another_type \
                      refuse_locals_address_read_as_a_part_that_stands_later \
                      refuse_locals_address_read_as_another_type_two_turns_later \
                      refuse_locals_address_read_out_of_bytes \
                      refuse_locals_address_read_through_bytes_of_a_struct_that_begins_with_one \
                      refuse_locals_address_stored_beyond_a_const_pointer \
                      refuse_locals_address_stored_through_a_box_a_callee_lends \
                      refuse_locals_address_stored_through_a_box_in_a_field_of_a_field \
                      refuse_locals_address_stored_through_a_box_lent_by_a_cast \
                      refuse_locals_address_stored_through_a_box_of_a_parameter \
                      refuse_locals_address_stored_through_a_context_a_call_gives_back \
                      refuse_locals_address_stored_through_a_field_of_bytes \
                      refuse_locals_address_stored_through_a_part_that_stands_later \
                      refuse_locals_address_stored_through_bytes \
                      refuse_locals_address_stored_through_bytes_a_call_down \
                      refuse_locals_address_stored_through_bytes_a_callee_gave \
                      refuse_locals_address_stored_through_bytes_on_one_way \
                      refuse_locals_address_taken_out_and_returned \
                      refuse_locals_address_taken_out_by_a_second_name \
                      refuse_locals_address_taken_out_of_a_variable \
                      refuse_locals_address_taken_where_a_function_pointer_led \
                      refuse_locals_address_through_the_callees_own_list_another_fills_as_another \
                      refuse_locals_address_through_the_callees_own_list_read_as_another \
                      refuse_loop_a_for_may_not_turn \
                      refuse_loop_a_while_may_not_turn \
                      refuse_loop_break_before_the_store \
                      refuse_loop_break_between_two_stores \
                      refuse_loop_continue_between_two_stores \
                      refuse_loop_store_of_the_last_turn \
                      refuse_loop_value_a_match_gives_in_a_later_turn \
                      refuse_loop_value_a_match_gives_in_the_last_turn \
                      refuse_loop_view_ended_by_the_turn_before \
                      refuse_loop_view_of_the_bodys_owner_kept_by_a_break \
                      refuse_loop_view_of_the_bodys_owner_kept_by_a_continue \
                      refuse_method_that_takes_its_context_by_value_and_stores_in_a_parameter \
                      refuse_name_that_moves_to_another_field_in_a_loop \
                      refuse_node_a_box_in_a_struct_by_value_leads_to \
                      refuse_node_an_iterator_by_value_walks_past \
                      refuse_node_built_of_a_struct_by_value_one_step_away \
                      refuse_node_built_of_a_struct_by_value_two_steps_away \
                      refuse_node_in_a_list_a_struct_by_value_owns \
                      refuse_node_in_a_list_by_value \
                      refuse_node_in_a_struct_in_a_payload_by_value \
                      refuse_node_in_a_tuple_by_value \
                      refuse_node_with_a_locals_address_a_callee_wrote \
                      refuse_one_field_of_a_struct_by_value_stored_under_another \
                      refuse_own_address_and_a_callee_given_the_place \
                      refuse_own_address_and_a_callee_that_stores_beyond \
                      refuse_own_address_and_a_copy_of_the_field \
                      refuse_own_address_and_a_copy_of_the_whole \
                      refuse_own_address_and_a_locals_in_the_whole_returned \
                      refuse_own_address_and_a_locals_returned \
                      refuse_own_address_and_a_locals_stored_in_a_parameter \
                      refuse_own_address_and_a_replace \
                      refuse_own_address_and_a_store_by_name \
                      refuse_own_address_and_a_turns_let \
                      refuse_own_address_and_a_write_through_the_field \
                      refuse_own_address_and_an_array_of_it \
                      refuse_own_address_and_the_field_stored_in \
                      refuse_own_address_handed_to_a_callee_that_stores \
                      refuse_own_address_kept_in_a_new_value_by_name \
                      refuse_own_address_kept_in_a_new_value_through_it \
                      refuse_own_address_read_back_and_returned \
                      refuse_own_address_stepped_once_by_a_name \
                      refuse_own_address_stored_through_by_dots \
                      refuse_own_address_stored_through_in_brackets \
                      refuse_own_address_under_a_name \
                      refuse_own_address_under_a_name_handed_on \
                      refuse_own_address_walked_by_a_name \
                      refuse_owner_a_callee_made_of_a_locals_address \
                      refuse_pair_of_a_walk_in_a_variable_returned \
                      refuse_param_given_a_local_in_one_arm \
                      refuse_param_given_a_local_on_one_branch_read_field_by_field \
                      refuse_param_given_a_local_read_field_by_field \
                      refuse_param_given_anew_in_a_loop \
                      refuse_param_given_anew_in_one_arm \
                      refuse_param_given_anew_on_one_branch \
                      refuse_param_kept_past_a_turn \
                      refuse_param_stores_a_local_after_it_was_given_anew_on_one_branch \
                      refuse_parameter_stored_in_beside_a_local_of_the_same_type \
                      refuse_parameter_two_steps_from_a_context_a_call_gives_back \
                      refuse_part_a_callee_lent_returned \
                      refuse_part_as_a_matchs_value_returned \
                      refuse_part_by_a_blocks_value_returned \
                      refuse_part_by_a_literals_base_returned \
                      refuse_part_by_a_second_name_returned \
                      refuse_part_by_a_try_returned \
                      refuse_part_by_an_if_returned \
                      refuse_part_in_a_struct_returned \
                      refuse_part_in_a_tuple_returned \
                      refuse_part_in_an_option_returned \
                      refuse_part_of_a_box_beside_a_freed_shell_returned \
                      refuse_part_of_a_box_taken_in_the_second_arm_returned \
                      refuse_part_of_a_let_returned_from_an_arm \
                      refuse_part_of_a_local_through_a_chip_pointer \
                      refuse_part_of_a_value_param_returned_from_an_arm \
                      refuse_part_of_what_a_box_holds_returned \
                      refuse_part_taken_by_a_let_else_returned \
                      refuse_payload_a_callee_pushed_a_local_into \
                      refuse_payload_a_callee_wrapped_by_a_let_holds_a_local \
                      refuse_payload_a_callee_wrapped_holds_a_local \
                      refuse_payload_a_callee_wrote_out_of_a_struct \
                      refuse_payload_lent_and_freed_in_the_arm \
                      refuse_payload_lent_freed_and_read_in_the_arm \
                      refuse_payload_lent_freed_and_returned \
                      refuse_payload_of_a_parameter_lent_and_returned \
                      refuse_payload_of_a_value_written_in_place_holds_a_local \
                      refuse_pointer_out_of_a_list_an_enum_literal_took \
                      refuse_pointer_to_a_box_or_to_the_struct_beside_it \
                      refuse_pointer_to_a_box_or_to_the_struct_read_in_the_box \
                      refuse_pointer_to_a_box_then_to_the_struct_beside_it \
                      refuse_pointer_to_a_box_then_to_the_struct_in_an_inner_loop \
                      refuse_pointer_to_a_struct_or_to_the_box_beside_it \
                      refuse_ring_of_two_and_a_callee_given_the_other \
                      refuse_ring_of_two_and_a_callee_that_stores_beyond \
                      refuse_ring_of_two_by_dots \
                      refuse_ring_of_two_stored_through_both \
                      refuse_ring_of_two_under_a_name \
                      refuse_second_name_a_callee_kept_in_a_local_stores_a_local \
                      refuse_second_name_a_list_of_locals_stored_by_it_returned \
                      refuse_second_name_a_local_stored_by_it_returned \
                      refuse_second_name_a_local_stored_in_a_value_param_returned \
                      refuse_second_name_by_a_cast_to_another_struct \
                      refuse_second_name_of_one_of_two_stores_a_local \
                      refuse_second_name_of_the_callers_or_of_one_of_two_locals \
                      refuse_second_name_of_what_lies_two_under_the_callers \
                      refuse_second_name_of_what_lies_under_the_callers \
                      refuse_second_name_or_a_locals_a_call_picked_stores_a_local \
                      refuse_second_name_or_a_locals_by_a_value_stores_a_local \
                      refuse_second_name_or_a_locals_in_a_field_stores_a_local \
                      refuse_second_name_or_a_locals_stores_a_local \
                      refuse_second_name_or_a_locals_stores_what_the_callers_caller_keeps \
                      refuse_second_name_pushes_a_local_into_the_callers_list \
                      refuse_second_name_slice_of_the_callers_list_given_a_local \
                      refuse_second_name_stores_a_local_in_a_field \
                      refuse_second_name_stores_a_local_in_the_callers_struct \
                      refuse_second_name_stores_a_local_through_a_callee \
                      refuse_second_name_stores_a_local_whole \
                      refuse_second_name_stores_a_local_whole_in_a_value_param \
                      refuse_second_name_stores_what_the_callers_caller_keeps \
                      refuse_second_of_two_parts_stored_through_what_a_callee_gives \
                      refuse_slice_a_block_gave_read_after_a_push \
                      refuse_slice_a_callee_wrote_of_a_locals_list \
                      refuse_slice_a_match_gave_read_after_a_push \
                      refuse_slice_of_the_first_of_two_lists_read_after_its_push \
                      refuse_slice_of_the_second_of_two_lists_read_after_its_push \
                      refuse_slice_taken_on_one_way_by_a_callee_read_after_a_push \
                      refuse_store_in_a_parameter_that_gave_its_pointer_up \
                      refuse_store_in_brackets_into_a_node_linked_later \
                      refuse_store_in_brackets_into_the_node_after \
                      refuse_store_in_brackets_read_back_in_brackets \
                      refuse_store_through_a_parameter_taken_out_of_a_local \
                      refuse_store_through_a_pointer_a_callee_took_out \
                      refuse_store_through_a_pointer_read_out_of_a_parameter \
                      refuse_store_through_a_pointer_taken_out_in_brackets \
                      refuse_store_through_a_pointer_taken_out_of_a_parameter \
                      refuse_store_through_a_second_name_in_brackets \
                      refuse_store_through_one_of_two_locals_or_the_callers \
                      refuse_store_through_what_an_arm_left \
                      refuse_store_two_steps_from_a_name_of_the_turn \
                      refuse_store_two_steps_past_a_cast \
                      refuse_store_two_steps_past_a_field \
                      refuse_store_two_steps_past_a_name \
                      refuse_store_two_steps_past_a_name_in_brackets \
                      refuse_store_two_steps_past_an_element \
                      refuse_store_two_steps_past_one_of_two_calls \
                      refuse_store_two_steps_past_the_last_of_33 \
                      refuse_struct_a_callee_fills_and_reads \
                      refuse_struct_a_callee_picked_holds_a_local_text \
                      refuse_struct_by_value_handed_on_and_stored_under_itself \
                      refuse_struct_with_a_locals_address_a_callee_wrote \
                      refuse_struct_with_a_locals_address_taken_out_and_returned \
                      refuse_text_a_callee_gives_of_a_payload_nobody_holds \
                      refuse_text_a_callee_wrote_of_a_locals_string \
                      refuse_text_of_a_locals_string_out_of_a_struct \
                      refuse_text_of_a_payload_nobody_holds_as_the_matchs_value \
                      refuse_text_of_a_payload_nobody_holds_in_a_list \
                      refuse_text_of_a_payload_nobody_holds_in_the_next_turn \
                      refuse_turn_address_a_callee_stores_in_a_node_of_the_callers_arena \
                      refuse_turn_address_stored_in_a_node_of_the_callers_arena_by_a_copy \
                      refuse_turn_counter_of_a_for \
                      refuse_turn_element_of_a_for_over_a_list \
                      refuse_turn_element_of_an_array_a_call_gave \
                      refuse_turn_element_of_an_array_of_the_body \
                      refuse_turn_field_of_a_let \
                      refuse_turn_let_a_third_turn_brings_into_reach \
                      refuse_turn_let_an_inner_loop_moved_on_in_the_next_turn \
                      refuse_turn_let_given_back_by_a_callee \
                      refuse_turn_let_handed_to_a_callee_the_walk_does_not_see \
                      refuse_turn_let_handed_to_a_function_pointer_in_a_field \
                      refuse_turn_let_handed_to_a_function_pointer_in_a_let \
                      refuse_turn_let_held_by_a_field \
                      refuse_turn_let_held_by_a_struct_built_in_the_turn \
                      refuse_turn_let_held_by_an_array \
                      refuse_turn_let_held_by_an_option \
                      refuse_turn_let_in_a_node_read_through_a_part_of_it \
                      refuse_turn_let_in_a_struct_given_anew_read_by_its_second_name \
                      refuse_turn_let_in_a_struct_stored_where_a_name_is_gone \
                      refuse_turn_let_in_the_first_of_two_a_call_picked \
                      refuse_turn_let_in_the_first_of_two_a_callee_linked \
                      refuse_turn_let_in_the_last_of_many_structs \
                      refuse_turn_let_in_the_second_of_two_a_call_picked \
                      refuse_turn_let_in_the_second_of_two_a_callee_linked \
                      refuse_turn_let_kept_by_a_break_after_a_turn_kept_it \
                      refuse_turn_let_kept_by_a_break_in_a_struct_of_the_turn \
                      refuse_turn_let_kept_by_a_break_of_an_inner_loop \
                      refuse_turn_let_kept_by_a_continue \
                      refuse_turn_let_kept_by_a_while \
                      refuse_turn_let_let_go_by_what_an_and_may_not_run \
                      refuse_turn_let_of_a_tuple \
                      refuse_turn_let_of_an_if_block_in_the_body \
                      refuse_turn_let_of_an_inner_loop \
                      refuse_turn_let_of_an_inner_loop_in_a_struct_kept_by_a_break \
                      refuse_turn_let_pushed_by_a_callee \
                      refuse_turn_let_pushed_into_a_list \
                      refuse_turn_let_put_by_replace_through_a_pointer_to_a_pointer \
                      refuse_turn_let_read_after_the_loop \
                      refuse_turn_let_read_by_a_callee \
                      refuse_turn_let_read_by_a_copy_through_a_pointer \
                      refuse_turn_let_read_by_a_function_pointer_in_a_field \
                      refuse_turn_let_read_by_a_pointer_aimed_anew_through_its_address \
                      refuse_turn_let_read_in_a_defer \
                      refuse_turn_let_read_in_the_next_turn \
                      refuse_turn_let_read_through_a_pointer_a_call_gave \
                      refuse_turn_let_stored_by_a_callee \
                      refuse_turn_let_stored_by_a_callee_in_the_second_field \
                      refuse_turn_let_stored_by_a_callee_through_a_pointer_to_a_pointer \
                      refuse_turn_let_stored_by_a_copy_of_a_pointer_aimed_anew \
                      refuse_turn_let_stored_by_a_pointer_a_callee_aimed_anew \
                      refuse_turn_let_stored_by_a_pointer_aimed_anew_on_one_way \
                      refuse_turn_let_stored_by_a_pointer_aimed_anew_through_its_address \
                      refuse_turn_let_stored_by_a_pointer_aimed_anew_two_calls_deep \
                      refuse_turn_let_stored_by_a_pointer_replace_aimed_anew \
                      refuse_turn_let_stored_by_a_pointer_that_was_swapped \
                      refuse_turn_let_stored_in_a_field_three_pointers_away \
                      refuse_turn_let_stored_in_a_field_through_a_pointer_to_a_pointer \
                      refuse_turn_let_stored_through_a_part_of_a_node \
                      refuse_turn_let_stored_through_a_pointer_a_call_gave \
                      refuse_turn_let_stored_through_a_pointer_nobody_knows \
                      refuse_turn_let_stored_through_a_second_name \
                      refuse_turn_let_stored_through_the_address_of_a_field_that_is_a_pointer \
                      refuse_turn_let_stored_through_the_address_of_an_element_that_is_a_pointer \
                      refuse_turn_let_stored_through_what_a_break_kept_or_a_name_that_is_gone \
                      refuse_turn_let_stored_whole_through_a_second_name \
                      refuse_turn_let_three_links_down_a_calls_pointer \
                      refuse_turn_let_through_a_pointer_a_break_kept \
                      refuse_turn_let_through_a_pointer_a_later_turn_moved_out \
                      refuse_turn_let_through_a_pointer_an_unseen_callee_gave \
                      refuse_turn_let_through_a_pointer_to_either_of_the_last_two \
                      refuse_turn_let_through_a_pointer_to_far_or_what_a_break_kept \
                      refuse_turn_let_through_a_pointer_to_near_or_far \
                      refuse_turn_let_through_the_first_of_two_calls_pointers \
                      refuse_turn_let_through_the_second_of_two_calls_pointers \
                      refuse_turn_let_two_links_down_a_second_name \
                      refuse_turn_owner_borrowed_and_kept_by_a_break \
                      refuse_turn_owners_text_pushed_into_an_outer_list \
                      refuse_turn_slice_of_an_array_of_the_body \
                      refuse_turn_slice_of_an_array_written_in_place \
                      refuse_turn_struct_kept_by_a_break_and_given_anew_whole \
                      refuse_turn_struct_written_in_place \
                      refuse_turns_address_a_callee_stores_through_a_box \
                      refuse_turns_address_put_into_a_builders_list \
                      refuse_turns_address_stored_through_a_context_a_call_gives_back \
                      refuse_turns_address_stored_through_a_list_by_value \
                      refuse_turns_address_stored_through_a_slice_by_value \
                      refuse_turns_address_stored_through_an_iterator_by_value \
                      refuse_turns_address_stored_two_steps_from_a_struct_by_value \
                      refuse_two_contexts_by_value_stored_through_different_fields \
                      refuse_value_param_address_pushed_into_the_callers_list \
                      refuse_value_param_address_returned \
                      refuse_value_param_address_stored_in_the_callers_struct \
                      refuse_value_param_element_returned_in_a_struct \
                      refuse_value_param_field_address_returned \
                      refuse_value_param_text_returned \
                      refuse_value_param_view_returned \
                      refuse_value_param_view_returned_by_a_let \
                      refuse_value_param_whose_field_leads_to_a_local \
                      refuse_whole_stored_through_what_a_callee_gives \
                      run_a_callers_address_read_through_a_pointer_to_a_pointer_returned \
                      run_a_far_address_bound_through_a_pointer_to_a_pointer \
                      run_a_far_address_read_through_a_pointer_to_a_pointer \
                      run_a_pointer_aimed_anew_through_its_address_leaves_its_old_target_alone \
                      run_address_a_callee_stores_through_a_box_lent_by_a_cast \
                      run_address_of_an_element_of_an_arms_list_used_after_the_arm \
                      run_address_out_of_a_list_used_up \
                      run_address_stored_through_a_calls_result \
                      run_address_stored_under_a_struct_by_value_in_a_local \
                      run_address_two_steps_from_a_call_in_a_call \
                      run_arm_element_of_a_list_the_scrutinee_owns_kept_past_it \
                      run_arm_gives_the_address_of_an_outer_variable \
                      run_arm_let_of_its_block_read_after_the_match \
                      run_arm_name_of_a_with_kept_past_it \
                      run_arm_payload_copied_out \
                      run_arm_payload_in_a_struct_of_the_arm_read_in_it \
                      run_arm_payload_put_into_a_list_and_a_struct_read_in_the_arm \
                      run_arm_payload_read_in_its_arm \
                      run_arm_payload_stored_by_a_callee_and_read_in_the_arm \
                      run_arm_payload_taken_out_by_a_let_else \
                      run_base_field_written_over \
                      run_base_lent_to_a_callee_whose_error_names_a_field \
                      run_block_keeps_what_is_not_its_owners \
                      run_block_whose_view_goes_with_a_way_out \
                      run_box_in_an_option_taken_out_by_a_callee \
                      run_box_lent_out_of_a_box_of_a_parameter \
                      run_box_lent_out_of_a_field \
                      run_box_lent_out_of_a_field_and_the_name_given_another \
                      run_box_lent_out_of_a_field_and_written_through \
                      run_box_lent_out_of_a_field_before_its_owner_goes \
                      run_box_lent_out_of_a_field_in_every_turn \
                      run_box_lent_out_of_a_field_of_a_parameter \
                      run_box_lent_out_of_a_field_to_a_callee \
                      run_box_lent_out_of_a_let_else_of_a_parameter \
                      run_box_lent_out_of_a_pair_of_a_walk \
                      run_box_lent_out_of_a_payload_and_read_in_the_arm \
                      run_box_lent_out_of_a_payload_of_a_parameter \
                      run_box_lent_out_of_a_payload_past_the_arm \
                      run_box_lent_out_of_an_array_of_a_parameter \
                      run_box_lent_out_of_an_element_of_a_parameter \
                      run_box_lent_out_of_an_owner_of_the_turn \
                      run_box_lent_out_of_one_parameter_into_another \
                      run_box_lent_out_of_what_a_for_walks_past_of_a_parameter \
                      run_box_lent_out_of_what_is_returned \
                      run_box_lent_through_the_fields_address_of_a_parameter \
                      run_box_of_a_pattern_lent_while_another_is_freed \
                      run_box_taken_out_of_a_field_and_returned \
                      run_box_with_a_turns_address_freed_unread \
                      run_callee_given_a_name_that_took_a_step \
                      run_callee_given_a_place_in_brackets \
                      run_callee_given_a_place_through_a_name_in_brackets \
                      run_callee_given_a_place_through_a_second_name_in_brackets \
                      run_callee_given_a_pointer_two_steps_in_brackets \
                      run_callee_given_the_address_of_the_whole \
                      run_callee_given_the_place_of_a_field \
                      run_callee_given_the_pointer_in_a_field \
                      run_callee_given_the_pointer_in_a_field_of_a_name \
                      run_callee_given_the_pointer_of_the_third_node \
                      run_callee_that_stores_beyond_the_pointer_in_a_field \
                      run_callee_that_stores_in_every_node_of_a_walk \
                      run_callee_that_stores_one_step_beyond \
                      run_callee_that_stores_one_step_beyond_a_name \
                      run_calls_forty_deep_in_brackets \
                      run_calls_forty_deep_in_one_another \
                      run_calls_forty_deep_through_a_cast \
                      run_calls_forty_deep_through_a_field \
                      run_calls_forty_deep_through_an_element \
                      run_calls_through_a_field_forty_deep_in_one_another \
                      run_calls_through_a_pointer_forty_deep_in_one_another \
                      run_child_linked_under_a_struct_that_leads_nowhere_yet \
                      run_context_a_call_built \
                      run_context_a_call_of_itself_is_given \
                      run_context_built_on_another \
                      run_context_by_value_handed_on \
                      run_context_by_value_in_a_variable \
                      run_context_by_value_that_leads_nowhere \
                      run_context_by_value_with_a_parameter_that_is_only_read \
                      run_context_of_locals_a_call_gives_back \
                      run_context_that_is_one_of_two_of_locals \
                      run_copy_of_a_number_read_through_a_view \
                      run_copy_of_a_number_taken_by_get \
                      run_copy_of_a_struct_of_numbers \
                      run_defer_of_a_block_reads_a_view_of_a_value_param \
                      run_defer_reads_a_view_of_an_owner_it_consumes \
                      run_defer_reads_a_view_of_an_owner_that_lives_on \
                      run_defer_reads_a_view_of_what_a_block_returns \
                      run_defer_reads_a_view_of_what_the_function_returns \
                      run_defer_reads_a_view_of_what_went_into_what_is_returned \
                      run_defer_reads_through_a_view_of_the_callers \
                      run_defer_reads_what_was_copied_before \
                      run_early_error_borrows_what_outlives_the_function \
                      run_early_error_read_where_its_path_lives \
                      run_early_the_other_payload_borrows_the_local \
                      run_element_of_a_field_given_by_its_address \
                      run_element_of_what_the_caller_holds_returned \
                      run_element_read_while_its_list_lives \
                      run_element_stored_where_the_caller_holds_its_list \
                      run_element_that_stands_first_read_by_a_cast \
                      run_field_a_callee_reads_in_brackets \
                      run_field_a_callee_reads_of_a_pointer_in_brackets \
                      run_field_beside_a_box_by_the_boxs_address \
                      run_field_beside_a_box_handed_to_a_callee \
                      run_field_beside_a_box_lent_through_a_pointer \
                      run_field_beside_the_one_stored_in_either_of_two \
                      run_field_beside_the_one_stored_through_what_a_callee_gives \
                      run_field_of_a_struct_by_value_stored_in_a_local \
                      run_field_of_an_outer_struct_kept_by_another_in_a_block \
                      run_last_of_many_fields_of_a_context_stored_through \
                      run_list_a_builder_gives_up_beside_a_list_of_texts \
                      run_list_a_builder_gives_up_beside_a_locals_address \
                      run_list_a_callee_wrote_beside_addresses_of_locals \
                      run_list_in_a_context_by_value_and_one_beside_it \
                      run_list_in_a_context_by_value_beside_an_allocator \
                      run_list_in_a_struct_by_value_that_owns_another \
                      run_list_of_an_arm_holds_an_outer_pointer \
                      run_list_of_strings_a_builder_gives_up \
                      run_list_that_holds_a_local_beside_a_blocks_owner \
                      run_list_two_steps_from_a_context_by_value \
                      run_local_a_callee_stored_beside_the_callers \
                      run_local_a_callee_stored_in_a_box_of_this_functions \
                      run_local_stored_in_beside_a_parameter_of_the_same_type \
                      run_local_stored_in_beside_a_parameter_that_is_only_read \
                      run_local_stored_in_two_steps_from_a_context_by_value \
                      run_locals_address_in_a_node_of_the_callers_arena \
                      run_locals_address_taken_out_of_a_field_and_read \
                      run_loop_every_way_out_stores \
                      run_loop_of_a_defer_at_two_ways_out \
                      run_method_that_takes_its_context_by_value \
                      run_node_beside_an_address_stored_through_what_a_callee_gives \
                      run_node_beside_the_one_a_callee_filled \
                      run_node_in_a_list_by_value \
                      run_node_linked_while_it_holds_a_turns_address \
                      run_number_a_callee_read_through_a_locals_address \
                      run_number_a_function_pointer_was_given_the_address_of \
                      run_number_of_a_pair_beside_a_view \
                      run_number_read_through_a_loan_returned \
                      run_number_stored_through_a_struct_by_value \
                      run_one_field_of_what_a_mut_parameter_points_at \
                      run_one_of_two_linked_to_what_holds_a_turns_address \
                      run_other_field_of_a_struct_a_callee_fills_first \
                      run_other_field_of_a_struct_a_callee_stored_deep_under \
                      run_own_address_and_a_callee_that_stores \
                      run_own_address_and_a_callee_that_stores_beyond \
                      run_param_given_anew_on_every_way \
                      run_parameter_a_step_past_what_was_taken \
                      run_parameter_in_a_node_handed_to_a_function_pointer \
                      run_parameter_left_in_a_variable_by_a_replace \
                      run_parameter_stored_under_another_through_a_struct_by_value \
                      run_parameter_taken_out_of_a_struct_beside_a_locals_address \
                      run_parameters_address_stored_in_a_local_through_a_struct_by_value \
                      run_part_copied_and_returned \
                      run_part_of_a_box_whose_shell_was_freed_returned \
                      run_part_of_a_variable_matched_whole_returned \
                      run_part_of_what_the_caller_holds_handed_back \
                      run_part_taken_out_with_replace_returned \
                      run_part_that_owns_nothing_returned \
                      run_part_that_stands_first_read_by_a_cast \
                      run_payload_beside_one_that_borrows_a_local \
                      run_payload_box_given_to_a_list_and_read_past_the_arm \
                      run_payload_lent_to_a_callee_in_the_arm \
                      run_payload_text_of_an_extern_vars_element_past_the_arm \
                      run_payload_text_of_an_extern_vars_field_past_the_arm \
                      run_payload_text_of_what_an_extern_var_points_at_past_the_arm \
                      run_plain_payload_beside_a_box_returned \
                      run_plain_payload_of_an_enum_with_a_box_returned \
                      run_pointer_a_callee_gives_out_of_a_struct \
                      run_pointer_a_callee_gives_out_of_one_of_two_structs \
                      run_pointer_an_arm_gives_and_nobody_takes \
                      run_pointer_beside_a_box_in_a_struct \
                      run_pointer_handed_inwards_through_sixteen_loops \
                      run_pointer_out_of_a_struct_given_a_turn_let_later \
                      run_pointer_to_a_box_or_to_nothing \
                      run_pointer_to_nothing_or_to_a_box \
                      run_pointer_to_what_leads_to_a_turn_let \
                      run_replace_through_a_field_by_dots \
                      run_replace_through_a_field_in_brackets \
                      run_replace_through_a_name_in_brackets \
                      run_replace_through_a_second_name_in_brackets \
                      run_replace_through_the_address_of_a_field \
                      run_ring_of_two_and_a_callee_that_stores \
                      run_ring_of_two_and_a_callee_that_stores_beyond \
                      run_second_name_in_brackets_given_anew \
                      run_second_name_of_a_local_and_of_the_callers \
                      run_second_name_reads_and_writes_as_the_name_does \
                      run_sixteen_loops_with_a_break_and_a_continue_each \
                      run_sixteen_loops_with_a_defer_each \
                      run_slice_beside_a_context_by_value \
                      run_slice_of_a_payload_the_caller_holds_returned \
                      run_store_in_an_inner_arm_that_leaves \
                      run_store_in_every_node_of_a_walk \
                      run_store_through_a_field_in_brackets \
                      run_store_through_a_name_that_took_a_step \
                      run_store_through_what_a_struct_leads_to_and_the_struct_read \
                      run_store_through_what_is_two_under_a_mut_parameter \
                      run_store_through_what_is_under_a_mut_parameter \
                      run_store_two_steps_in_brackets \
                      run_string_a_builder_gives_up_beside_a_locals_address \
                      run_struct_a_callee_empties \
                      run_struct_a_callee_fills_anew_handed_on \
                      run_struct_a_callee_fills_beside_another \
                      run_struct_another_a_callee_stored_in_led_to \
                      run_struct_by_value_and_what_went_under_it_read_back \
                      run_struct_by_value_that_is_only_read \
                      run_struct_given_anew_in_a_turn_lasts_as_it_did \
                      run_struct_handed_to_a_function_pointer_holds_what_lasts \
                      run_struct_in_a_struct_linked_to_what_holds_a_turns_address \
                      run_swap_of_two_fields \
                      run_swap_through_a_field_in_brackets \
                      run_swap_through_a_second_name_in_brackets \
                      run_text_beside_a_box_that_holds_a_locals_address \
                      run_text_of_a_payload_a_let_else_holds \
                      run_text_of_a_payload_a_variable_holds_past_the_arm \
                      run_text_of_a_payload_nobody_holds_in_the_arm \
                      run_text_of_a_payload_the_caller_holds_returned \
                      run_text_out_of_a_pair_in_a_variable_past_its_arm \
                      run_text_out_of_a_pair_of_a_walk_of_a_parameter \
                      run_text_out_of_a_pair_of_a_walk_past_the_loop \
                      run_turn_address_compared_after_the_loop \
                      run_turn_borrow_given_anew_after_the_loop \
                      run_turn_field_filled_by_a_callee_first_of_all \
                      run_turn_field_given_anew_after_the_loop \
                      run_turn_fields_beside_the_kept_one \
                      run_turn_let_forgotten_before_the_turn_ends \
                      run_turn_let_in_a_list_of_the_same_turn \
                      run_turn_let_in_a_struct_of_the_turn_kept_by_a_break \
                      run_turn_let_in_one_of_many_structs \
                      run_turn_let_kept_by_a_break \
                      run_turn_let_kept_by_a_break_in_an_arm \
                      run_turn_let_or_an_outer_variable_kept_by_a_break \
                      run_turn_let_read_in_its_turn \
                      run_turn_outer_let_read_in_an_inner_loop \
                      run_turn_struct_a_branch_made_used_in_its_turn \
                      run_turn_struct_kept_by_a_break_and_given_anew_whole \
                      run_turn_value_copied_out \
                      run_turn_variable_from_before_the_loop \
                      run_turn_what_leads_to_the_past_handed_on \
                      run_types_are_asked_of_the_fields_a_claim_names \
                      run_types_hold_for_the_parameter_that_was_not_cast \
                      run_value_of_a_match_whose_arm_ends_a_view \
                      run_value_param_beside_what_leads_to_a_local \
                      run_value_param_gives_back_what_is_the_callers \
                      run_view_kept_in_one_arm_the_other_returns \
                      run_view_kept_on_a_branch_that_returns \
                      run_view_made_anew_in_the_arms \
                      run_view_read_where_the_other_way_frees_its_owner \
                      run_what_a_break_kept_handed_on_by_an_arm \
                      run_what_a_callee_wrote_beside_a_locals_address
.PHONY: selfhost-borrowend
selfhost-borrowend: $(EXILC_BIN)
	@$(CAPTURE) check borrowend || exit 1; \
	nr=0; nf=0; fail=0; \
	mkdir -p $(C_OUT) $(HOST_OUT); \
	rm -f $(HOST_OUT)/be_ctl $(C_OUT)/be_ctl.out; \
	for s in tests/letview/ledger_stub.c tests/letview/ledger_control.c; do test -s $$s || { echo "selfhost-borrowend: MISSING/EMPTY $$s"; exit 1; }; done; \
	cc -ansi -pedantic -Wall -Werror -o $(HOST_OUT)/be_ctl tests/letview/ledger_control.c tests/letview/ledger_stub.c \
	  || { echo "selfhost-borrowend: the ledger control does not build"; exit 1; }; \
	$(HOST_OUT)/be_ctl > $(C_OUT)/be_ctl.out 2>&1; rc=$$?; \
	{ [ $$rc -eq 3 ] && grep -q '^second free of a block$$' $(C_OUT)/be_ctl.out; } \
	  || { echo "selfhost-borrowend: the ledger does not see a block released twice, or leaves it readable (rc $$rc) - every row would read clean"; exit 1; }; \
	for b in $(BORROWEND_FIXTURES); do \
	  test -f tests/borrowend/$$b.exl || { echo "selfhost-borrowend: MISSING tests/borrowend/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/borrowend/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(BORROWEND_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-borrowend: $$b is not in BORROWEND_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(BORROWEND_FIXTURES); do \
	  f=tests/borrowend/$$b.exl; exp=tests/borrowend/$$b.expected; ans=tests/borrowend/$$b.reference; \
	  rm -f $(C_OUT)/be_p.c $(C_OUT)/be_p.err $(C_OUT)/be_p.out $(HOST_OUT)/be_p; \
	  test -s $$exp || { echo "selfhost-borrowend: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-borrowend: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  case "$$b" in \
	  run_*) \
	    test "`head -1 $$ans`" = runs || { echo "selfhost-borrowend: $$b - an answer that does not run"; fail=1; continue; }; \
	    ( ulimit -v 400000; ulimit -t 60; exec $(EXILC_BIN) --target c --c-out $(C_OUT)/be_p.c $$f >/dev/null 2>$(C_OUT)/be_p.err ) \
	      || { echo "selfhost-borrowend: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/be_p.err`"; fail=1; continue; }; \
	    test -s $(C_OUT)/be_p.c || { echo "selfhost-borrowend: $$b - EMPTY emitted C"; fail=1; continue; }; \
	    test "c `md5sum < $(C_OUT)/be_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-borrowend: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	    cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/be_p $(C_OUT)/be_p.c tests/letview/ledger_stub.c $(SYS_HOST) \
	      || { echo "selfhost-borrowend: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	    $(HOST_OUT)/be_p > $(C_OUT)/be_p.out 2>&1; rc=$$?; \
	    if grep -q '^second free of a block$$\|^free of a block never handed out$$' $(C_OUT)/be_p.out; then echo "selfhost-borrowend: $$b - `grep -m1 'free' $(C_OUT)/be_p.out` (exit $$rc)"; fail=1; continue; fi; \
	    if grep -q make_c_allocator $$f && test "`tail -1 $(C_OUT)/be_p.out`" != "ledger-live 0"; then echo "selfhost-borrowend: $$b - the ledger ends `tail -1 $(C_OUT)/be_p.out`, not ledger-live 0"; fail=1; continue; fi; \
	    cmp -s $(C_OUT)/be_p.out $$exp || { echo "selfhost-borrowend: $$b - OUTPUT"; diff $$exp $(C_OUT)/be_p.out | head -4; fail=1; continue; }; \
	    tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-borrowend: $$b - .expected is not the answer's output"; fail=1; continue; }; \
	    nr=$$((nr+1));; \
	  refuse_*) \
	    test "`head -1 $$ans`" = refuses || { echo "selfhost-borrowend: $$b - an answer that does not refuse"; fail=1; continue; }; \
	    if ( ulimit -v 400000; ulimit -t 60; exec $(EXILC_BIN) --target c --c-out $(C_OUT)/be_p.c $$f >/dev/null 2>$(C_OUT)/be_p.err ); then echo "selfhost-borrowend: $$b - the port ACCEPTED it"; fail=1; continue; fi; \
	    test ! -s $(C_OUT)/be_p.c || { echo "selfhost-borrowend: $$b - the port refused it and wrote C"; fail=1; continue; }; \
	    test "`grep -m1 'error:' $(C_OUT)/be_p.err`" = "`sed -n 2p $$ans`" || { echo "selfhost-borrowend: $$b - refused with another line:"; echo "  want: `sed -n 2p $$ans`"; echo "  got:  `grep -m1 'error:' $(C_OUT)/be_p.err`"; fail=1; continue; }; \
	    tail -n +2 $$ans | cmp -s - $$exp || { echo "selfhost-borrowend: $$b - .expected is not the answer's line"; fail=1; continue; }; \
	    nf=$$((nf+1));; \
	  *) echo "selfhost-borrowend: $$b has no class prefix (run_, refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/be_p.c $(C_OUT)/be_p.err $(C_OUT)/be_p.out $(HOST_OUT)/be_p $(HOST_OUT)/be_ctl $(C_OUT)/be_ctl.out; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	test $$nr -ge 247 -a $$nf -ge 541 || { echo "selfhost-borrowend: $$nr run_ rows and $$nf refuse_ rows passed - each way out, each way to a place and each rule needs its row"; exit 1; }; \
	echo "selfhost-borrowend: clean (the ledger sees a block released twice and a read after it; $$nf refuse_ rows keep an address or a view from being read past the turn, the arm, the block, the owner or the function it points into - by a name, a field, an array, a list, a box lent, a callee, a struct by value, a second name, its own address, a replace, a branch, a loop, a try, a base, a defer, a guard, a condition - and $$nr run_ rows build what is read in time, copied, taken out, given anew or the caller's)"

# ===== the end of a text has a byte of its own (#530, #531) =====
#
# `String::build` writes the end of the text after what the builder holds: the
# builder keeps a byte for it, so one filled to the brim writes nothing past its
# block, and a `String` remembers what its block took and gives that back. The rows
# bring allocators of their own - one that hands out blocks side by side, one that
# prints each size, one that sets a mark behind every block - so no ledger is
# linked. Each answer is written by hand (tests/README.md): the port's C is the
# answer's byte for byte, builds as clean C89 at -O2 and runs to its output.
BUILDER_FIXTURES := run_a_builder_one_short_of_full_keeps_the_block_beside_it \
                    run_a_built_text_freed_by_hand_gives_its_block_back_whole \
                    run_a_built_text_gives_its_block_back_whole \
                    run_a_full_builder_built_keeps_the_block_beside_it \
                    run_a_text_made_from_a_text_gives_its_block_back_whole \
                    run_every_length_in_every_room
.PHONY: selfhost-builder
selfhost-builder: $(EXILC_BIN)
	@$(CAPTURE) check builder || exit 1; \
	n=0; fail=0; mkdir -p $(C_OUT) $(HOST_OUT); \
	for b in $(BUILDER_FIXTURES); do \
	  test -f tests/builder/$$b.exl || { echo "selfhost-builder: MISSING tests/builder/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/builder/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(BUILDER_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-builder: $$b is not in BUILDER_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(BUILDER_FIXTURES); do \
	  f=tests/builder/$$b.exl; exp=tests/builder/$$b.expected; ans=tests/builder/$$b.reference; \
	  rm -f $(C_OUT)/bd_p.c $(C_OUT)/bd_p.err $(C_OUT)/bd_p.out $(HOST_OUT)/bd_p; \
	  case "$$b" in run_*) ;; *) echo "selfhost-builder: $$b has no class prefix (run_)"; fail=1; continue;; esac; \
	  test -s $$exp || { echo "selfhost-builder: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-builder: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  test "`head -1 $$ans`" = runs || { echo "selfhost-builder: $$b - an answer that does not run"; fail=1; continue; }; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/bd_p.c $$f >/dev/null 2>$(C_OUT)/bd_p.err \
	    || { echo "selfhost-builder: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/bd_p.err`"; fail=1; continue; }; \
	  test -s $(C_OUT)/bd_p.c || { echo "selfhost-builder: $$b - EMPTY emitted C"; fail=1; continue; }; \
	  test "c `md5sum < $(C_OUT)/bd_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-builder: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	  cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/bd_p $(C_OUT)/bd_p.c $(SYS_HOST) \
	    || { echo "selfhost-builder: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	  $(HOST_OUT)/bd_p > $(C_OUT)/bd_p.out 2>&1; \
	  cmp -s $(C_OUT)/bd_p.out $$exp || { echo "selfhost-builder: $$b - OUTPUT"; diff $$exp $(C_OUT)/bd_p.out | head -4; fail=1; continue; }; \
	  tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-builder: $$b - .expected is not the answer's output"; fail=1; continue; }; \
	  n=$$((n+1)); \
	done; \
	rm -f $(C_OUT)/bd_p.c $(C_OUT)/bd_p.err $(C_OUT)/bd_p.out $(HOST_OUT)/bd_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	test $$n -ge 6 || { echo "selfhost-builder: $$n rows passed - each size and each way a text is made needs its row"; exit 1; }; \
	echo "selfhost-builder: clean ($$n rows: a builder filled to the brim, by bytes and by pieces, built beside another block; every length from 0 to 47 in every room from 0 to 47; the size given back is the size taken for a text built short, full, grown, freed by hand, made from a text or empty)"

# ===== `[e; n]` is n copies of one value (#433) =====
#
# The element runs once: one that is no constant and no variable is computed into
# a temporary the fill loop copies - a call, as an argument, nested, in a loop, in
# a branch of a value `if`, with one slot, under a cast or a negation - and an
# aggregate is built once, as it was. An element that owns memory, or whose type
# holds an owner in a variant's payload - an `Option`, a `Result`, a struct with
# such a field, an enum with an owning struct payload, an array of them, as a
# call, a variable, a literal or a generic's instance - would be one owner in
# every slot and is refused; a tuple that holds one keeps its own line, and a
# variant with no payload stays a table of empty slots, nested too. A repeat of
# no slots has no size. Each answer is written by hand:
#   run_*     the port's C the answer's byte for byte, clean C89 at -O2, its run
#             the answer's output
#   refuse_*  the port writes no C and refuses in the answer's line
ARRAYREPEAT_FIXTURES := refuse_array_of_option_owners_element \
                        refuse_enum_holding_a_struct_owner_call_element \
                        refuse_option_owner_call_element \
                        refuse_option_owner_in_a_generic_repeat \
                        refuse_option_owner_literal_element \
                        refuse_option_owner_variable_element \
                        refuse_owning_call_element \
                        refuse_owning_variable_element \
                        refuse_repeat_of_no_slots \
                        refuse_result_owner_call_element \
                        refuse_struct_holding_an_option_owner_call_element \
                        refuse_tuple_holding_an_option_owner_element \
                        run_aggregate_element_runs_once \
                        run_call_element_runs_once \
                        run_call_element_runs_once_as_an_argument \
                        run_call_element_runs_once_each_time_in_a_loop \
                        run_call_element_runs_once_in_a_value_if_branch \
                        run_call_element_runs_once_nested \
                        run_call_element_runs_once_with_one_slot \
                        run_cast_of_a_call_element_runs_once \
                        run_constant_and_variable_elements \
                        run_negation_of_a_call_element_runs_once \
                        run_nested_table_of_empty_variants_takes_an_owner_later \
                        run_table_of_empty_variants_takes_an_owner_later
.PHONY: selfhost-arrayrepeat
selfhost-arrayrepeat: $(EXILC_BIN)
	@$(CAPTURE) check arrayrepeat || exit 1; \
	n=0; nr=0; nf=0; fail=0; \
	mkdir -p $(C_OUT) $(HOST_OUT); \
	for b in $(ARRAYREPEAT_FIXTURES); do \
	  test -f tests/arrayrepeat/$$b.exl || { echo "selfhost-arrayrepeat: MISSING tests/arrayrepeat/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/arrayrepeat/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(ARRAYREPEAT_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-arrayrepeat: $$b is not in ARRAYREPEAT_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(ARRAYREPEAT_FIXTURES); do \
	  f=tests/arrayrepeat/$$b.exl; exp=tests/arrayrepeat/$$b.expected; ans=tests/arrayrepeat/$$b.reference; \
	  rm -f $(C_OUT)/ar_p.c $(C_OUT)/ar_p.err $(C_OUT)/ar_p.out $(HOST_OUT)/ar_p; \
	  test -s $$exp || { echo "selfhost-arrayrepeat: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-arrayrepeat: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  case "$$b" in \
	  run_*) \
	    test "`head -1 $$ans`" = runs || { echo "selfhost-arrayrepeat: $$b - an answer that does not run"; fail=1; continue; }; \
	    $(EXILC_BIN) --target c --c-out $(C_OUT)/ar_p.c $$f >/dev/null 2>$(C_OUT)/ar_p.err \
	      || { echo "selfhost-arrayrepeat: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ar_p.err`"; fail=1; continue; }; \
	    test -s $(C_OUT)/ar_p.c || { echo "selfhost-arrayrepeat: $$b - EMPTY emitted C"; fail=1; continue; }; \
	    test "c `md5sum < $(C_OUT)/ar_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-arrayrepeat: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	    cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/ar_p $(C_OUT)/ar_p.c $(SYS_HOST) \
	      || { echo "selfhost-arrayrepeat: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	    $(HOST_OUT)/ar_p > $(C_OUT)/ar_p.out 2>&1; \
	    cmp -s $(C_OUT)/ar_p.out $$exp || { echo "selfhost-arrayrepeat: $$b - OUTPUT"; diff $$exp $(C_OUT)/ar_p.out | head -4; fail=1; continue; }; \
	    tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-arrayrepeat: $$b - .expected is not the answer's output"; fail=1; continue; }; \
	    nr=$$((nr+1));; \
	  refuse_*) \
	    test "`head -1 $$ans`" = refuses || { echo "selfhost-arrayrepeat: $$b - an answer that does not refuse"; fail=1; continue; }; \
	    if $(EXILC_BIN) --target c --c-out $(C_OUT)/ar_p.c $$f >/dev/null 2>$(C_OUT)/ar_p.err; then echo "selfhost-arrayrepeat: $$b - the port ACCEPTED it"; fail=1; continue; fi; \
	    test ! -s $(C_OUT)/ar_p.c || { echo "selfhost-arrayrepeat: $$b - the port refused it and wrote C"; fail=1; continue; }; \
	    test "`grep -m1 'error:' $(C_OUT)/ar_p.err`" = "`sed -n 2p $$ans`" || { echo "selfhost-arrayrepeat: $$b - refused with another line:"; echo "  want: `sed -n 2p $$ans`"; echo "  got:  `grep -m1 'error:' $(C_OUT)/ar_p.err`"; fail=1; continue; }; \
	    tail -n +2 $$ans | cmp -s - $$exp || { echo "selfhost-arrayrepeat: $$b - .expected is not the answer's line"; fail=1; continue; }; \
	    nf=$$((nf+1));; \
	  *) echo "selfhost-arrayrepeat: $$b has no class prefix (run_, refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/ar_p.c $(C_OUT)/ar_p.err $(C_OUT)/ar_p.out $(HOST_OUT)/ar_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	test $$nr -ge 12 -a $$nf -ge 12 ||{ echo "selfhost-arrayrepeat: $$nr run_ rows and $$nf refuse_ rows passed - each place of a repeat and each type that holds an owner needs its row"; exit 1; }; \
	echo "selfhost-arrayrepeat: clean ($$nr run_ rows run the element once and keep a table of empty slots, $$nf refuse_ rows keep an element that owns or holds an owner in a payload or a tuple, and a repeat of no slots, out)"

# ===== A value read out of what something else owns is a view (#314) =====
#
# Round A of #128's family: a `for` element and an accessor's result are views,
# read by what the callee's body returns, and a view moved into a parameter or a
# push is refused. A matrix of seven scrutinees - a by-value local, a field and
# an element of one, a call's result (owners' sources), `Vec::get`'s result, a
# `for` element, `*p` (views) - taken apart in eight scopes - a function body,
# `if`, `while`, `for`, a match arm, `with` (a let-else), a value `if`'s branch
# and a guard (a match arm) - its binding read, moved into a parameter, pushed,
# returned; and the rule's edges: a producing iterator, `map` and `take`, a trait
# method through a bound, an accessor in another module, the `for` face of #314,
# a value that is an owner on one branch and a view on the other, a tree freed
# through its own boxes, a view's scalars pushed, one name a view in one arm and
# an owner in another, a variable named as the binding of the arm that gives it
# (#438), a binding that holds a function and is only called (#465). Each answer
# is written by hand, the ledger's count of live blocks in it - a view is released
# by nobody, and what holds it releases no payload yet (#128), so a leak is part
# of an answer until round C:
#   run_*     the port's C the answer's byte for byte, clean C89 at -O2, its run
#             under the ledger the answer's output, no block released twice
#   refuse_*  the port writes no C and refuses in the answer's line
VIEWMATRIX_FIXTURES := refuse_arm_binding_named_as_a_letelse_binding_reads_its_own_moves_the_variable \
                       refuse_arm_binding_named_as_a_live_letelse_binding_arm_moves_its_variable \
                       refuse_arm_binding_named_as_a_moved_let_moved_in_a_loop \
                       refuse_arm_binding_named_as_a_moved_let_moved_twice \
                       refuse_arm_binding_written_as_a_name_the_compiler_mints \
                       refuse_arm_copies_the_variable_returns_the_copy_after_a_read \
                       refuse_arm_copies_the_variable_then_reads_its_binding \
                       refuse_arm_hands_its_binding_on_after_the_variable_moved \
                       refuse_arm_hands_the_variable_on_by_a_value_match \
                       refuse_arm_moves_its_binding_then_the_variable \
                       refuse_arm_moves_the_variable_by_a_method \
                       refuse_arm_moves_the_variable_in_one_branch \
                       refuse_arm_moves_the_variable_into_a_literal \
                       refuse_arm_moves_the_variable_then_moves_its_binding \
                       refuse_arm_moves_the_variable_then_reads_its_binding \
                       refuse_arm_nested_pattern_moves_the_variable \
                       refuse_arm_on_a_binding_moves_the_outer_variable \
                       refuse_arm_on_a_parameter_moves_it_then_reads \
                       refuse_arm_on_the_letelse_variable_moves_its_binding_of_the_same_name \
                       refuse_arm_owner_named_as_a_field_letelse_view_the_other_branch_keeps_it \
                       refuse_arm_struct_variant_moves_the_variable \
                       refuse_arm_takes_the_variable_apart_again_and_moves \
                       refuse_assign_a_field_then_reads_an_arm_binding_of_it \
                       refuse_assign_a_module_global_does_not_give_back_a_moved_local_of_its_name \
                       refuse_assign_an_element_then_reads_an_arm_binding_of_it \
                       refuse_assign_ends_the_bindings_of_its_variable \
                       refuse_assign_in_a_guard_of_what_is_matched \
                       refuse_assign_in_a_loop_then_reads_the_binding \
                       refuse_assign_in_an_arm_of_what_is_matched_then_reads_its_binding \
                       refuse_bound_c_void_vec_built_by_a_call_to_a_generic \
                       refuse_bound_closure_hands_its_element_on \
                       refuse_bound_collect_of_views \
                       refuse_bound_deref_to_param \
                       refuse_bound_for_element_to_param \
                       refuse_bound_get_orelse_to_param \
                       refuse_bound_slice_element_pushed \
                       refuse_bound_view_call_pushed \
                       refuse_bound_view_call_stored_in_a_field \
                       refuse_bound_view_call_to_param \
                       refuse_bound_view_method_to_param \
                       refuse_box_of_a_calls_allocator_never_freed \
                       refuse_box_option_catch_all_after_none_keeps_the_box \
                       refuse_box_option_some_arm_keeps_the_box \
                       refuse_box_read_after_a_news_allocators_call_took_it \
                       refuse_call_of_an_arm_fn_pointer_named_as_a_let_with_two_arguments \
                       refuse_call_takes_a_field_of_a_local \
                       refuse_call_takes_a_field_through_a_pointer \
                       refuse_call_takes_a_variable_in_an_outer_loop \
                       refuse_call_takes_a_variable_used_up \
                       refuse_call_takes_an_arm_binding_on_a_field \
                       refuse_call_takes_an_element \
                       refuse_collect_views_of_a_vec_of_owning_enums \
                       refuse_deref_arm_param \
                       refuse_deref_arm_push \
                       refuse_deref_arm_return \
                       refuse_deref_fn_param \
                       refuse_deref_fn_push \
                       refuse_deref_fn_return \
                       refuse_deref_for_param \
                       refuse_deref_for_push \
                       refuse_deref_for_return \
                       refuse_deref_guard_param \
                       refuse_deref_guard_push \
                       refuse_deref_guard_return \
                       refuse_deref_if_param \
                       refuse_deref_if_push \
                       refuse_deref_if_return \
                       refuse_deref_valueif_param \
                       refuse_deref_valueif_push \
                       refuse_deref_valueif_return \
                       refuse_deref_while_param \
                       refuse_deref_while_push \
                       refuse_deref_while_return \
                       refuse_deref_with_param \
                       refuse_deref_with_push \
                       refuse_deref_with_return \
                       refuse_element_arm_moves_the_array_then_reads \
                       refuse_element_arm_param \
                       refuse_element_arm_push \
                       refuse_element_arm_return \
                       refuse_element_fn_param \
                       refuse_element_fn_push \
                       refuse_element_fn_return \
                       refuse_element_for_param \
                       refuse_element_for_push \
                       refuse_element_for_return \
                       refuse_element_guard_param \
                       refuse_element_guard_push \
                       refuse_element_guard_return \
                       refuse_element_if_param \
                       refuse_element_if_push \
                       refuse_element_if_return \
                       refuse_element_valueif_param \
                       refuse_element_valueif_push \
                       refuse_element_valueif_return \
                       refuse_element_while_param \
                       refuse_element_while_push \
                       refuse_element_while_return \
                       refuse_element_with_param \
                       refuse_element_with_push \
                       refuse_element_with_return \
                       refuse_enum_binding_of_a_binding_moved_then_root_again \
                       refuse_enum_copied_twice \
                       refuse_enum_foreign_tail_then_its_variable_again \
                       refuse_enum_letelse_binding_moved_then_taken_again \
                       refuse_enum_letelse_then_match_moving_then_binding_read \
                       refuse_enum_letelse_then_variable_moved_binding_read \
                       refuse_enum_match_value_arm_block_then_again \
                       refuse_enum_match_value_arm_if_then_again \
                       refuse_enum_match_value_as_an_argument_then_again \
                       refuse_enum_match_value_assigned_then_again \
                       refuse_enum_match_value_hands_binding_then_again \
                       refuse_enum_match_value_in_a_literal_then_again \
                       refuse_enum_match_value_pushed_then_again \
                       refuse_enum_moved_out_of_a_field \
                       refuse_enum_option_two_letelse_one_moved_other_read \
                       refuse_enum_owner_only_in_an_enum_copied_twice \
                       refuse_enum_same_name_from_two_variables_the_other_branch_keeps_it \
                       refuse_enum_second_letelse_after_one_of_several_moved \
                       refuse_enum_struct_holding_one_copied_twice \
                       refuse_enum_two_letelse_one_moved_other_read \
                       refuse_enum_view_arm_binding_of_a_for_element_to_param \
                       refuse_enum_view_call_to_param \
                       refuse_enum_view_deref_to_param \
                       refuse_enum_view_for_element_to_param \
                       refuse_enum_view_get_orelse_to_param \
                       refuse_enum_view_letelse_binding_on_a_field_to_param \
                       refuse_enum_view_slice_element_pushed \
                       refuse_field_arm_moves_the_struct_then_reads \
                       refuse_field_arm_param \
                       refuse_field_arm_push \
                       refuse_field_arm_return \
                       refuse_field_fn_param \
                       refuse_field_fn_push \
                       refuse_field_fn_return \
                       refuse_field_for_param \
                       refuse_field_for_push \
                       refuse_field_for_return \
                       refuse_field_guard_param \
                       refuse_field_guard_push \
                       refuse_field_guard_return \
                       refuse_field_if_param \
                       refuse_field_if_push \
                       refuse_field_if_return \
                       refuse_field_letelse_struct_moved_then_read \
                       refuse_field_valueif_param \
                       refuse_field_valueif_push \
                       refuse_field_valueif_return \
                       refuse_field_while_param \
                       refuse_field_while_push \
                       refuse_field_while_return \
                       refuse_field_with_param \
                       refuse_field_with_push \
                       refuse_field_with_return \
                       refuse_fn_replace \
                       refuse_for_arm_param \
                       refuse_for_arm_push \
                       refuse_for_continue_path_replaces_the_variable_binding_read_after_the_loop \
                       refuse_for_each_of_no_turn_leaves_the_variable_it_assigns_moved \
                       refuse_for_fn_param \
                       refuse_for_fn_push \
                       refuse_for_for_param \
                       refuse_for_for_push \
                       refuse_for_guard_param \
                       refuse_for_guard_push \
                       refuse_for_if_param \
                       refuse_for_if_push \
                       refuse_for_of_no_turn_leaves_the_variable_it_assigns_moved \
                       refuse_for_reads_a_binding_then_replaces_its_variable \
                       refuse_for_valueif_param \
                       refuse_for_valueif_push \
                       refuse_for_vec_in_a_defer_in_a_loop_takes_the_element \
                       refuse_for_vec_in_a_defer_takes_a_temporary \
                       refuse_for_vec_in_a_defer_takes_a_variable \
                       refuse_for_vec_moves_the_element_in_one_branch \
                       refuse_for_vec_of_ints_used_after \
                       refuse_for_vec_takes_a_field_of_a_local \
                       refuse_for_vec_takes_a_field_through_a_pointer \
                       refuse_for_vec_takes_a_variable_in_an_outer_loop \
                       refuse_for_vec_takes_a_variable_used_up \
                       refuse_for_vec_takes_an_arm_binding_on_a_field \
                       refuse_for_vec_takes_an_element \
                       refuse_for_while_param \
                       refuse_for_while_push \
                       refuse_for_with_param \
                       refuse_for_with_push \
                       refuse_free_of_what_its_allocators_call_took \
                       refuse_get_arm_param \
                       refuse_get_arm_push \
                       refuse_get_fn_param \
                       refuse_get_fn_push \
                       refuse_get_for_param \
                       refuse_get_for_push \
                       refuse_get_guard_param \
                       refuse_get_guard_push \
                       refuse_get_if_param \
                       refuse_get_if_push \
                       refuse_get_valueif_param \
                       refuse_get_valueif_push \
                       refuse_get_while_param \
                       refuse_get_while_push \
                       refuse_get_with_param \
                       refuse_get_with_push \
                       refuse_guard_and_the_next_arm_move_one_owner \
                       refuse_guard_moves_a_box_out_of_a_temporary_a_later_arm_binds_the_whole \
                       refuse_guard_moves_a_box_out_of_a_variable_a_later_arm_binds_the_whole \
                       refuse_guard_moves_a_box_out_of_a_variable_a_later_wildcard \
                       refuse_guard_moves_a_renamed_let \
                       refuse_guard_moves_a_temporarys_binding_a_later_arm_binds_it_again \
                       refuse_guard_moves_a_temporarys_binding_a_later_arm_of_another_variant \
                       refuse_guard_moves_an_outer_owner_then_what_is_matched \
                       refuse_guard_moves_an_owner_arm_not_reached \
                       refuse_guard_moves_an_owner_by_a_method \
                       refuse_guard_moves_an_owner_false_on_the_run \
                       refuse_guard_moves_an_owner_into_a_closure \
                       refuse_guard_moves_an_owner_read_after \
                       refuse_guard_moves_an_owner_true_on_the_run \
                       refuse_guard_moves_an_owner_used_after \
                       refuse_guard_moves_another_owner_a_later_arm_moves_its_binding \
                       refuse_guard_moves_its_binding_a_catch_all_after_binds_nothing \
                       refuse_guard_moves_its_binding_a_catch_all_moves_the_whole \
                       refuse_guard_moves_its_binding_a_later_arm_binds_it_again \
                       refuse_guard_moves_its_binding_a_later_arm_of_another_variant \
                       refuse_guard_moves_its_binding_a_later_arm_uses_an_int_binding \
                       refuse_guard_moves_its_binding_a_later_value_arm_binds_it_again \
                       refuse_guard_moves_its_binding_into_a_closure \
                       refuse_guard_moves_on_a_catch_all_after_arms_that_move \
                       refuse_guard_moves_the_element_of_a_taking_loop \
                       refuse_guard_moves_the_variable_a_later_arm_binds_from_it \
                       refuse_guard_moves_the_variable_by_a_method \
                       refuse_guard_moves_the_variable_false_its_arm_reads_the_binding \
                       refuse_guard_moves_the_variable_its_arm_reads_the_binding \
                       refuse_guard_moves_what_is_matched_then_an_outer_owner \
                       refuse_guard_on_a_catch_all_moves_a_loop_local_its_arm_breaks \
                       refuse_guard_on_a_catch_all_moves_a_loop_local_its_arm_continues \
                       refuse_guard_on_a_catch_all_moves_a_parameter_a_later_arm_returns \
                       refuse_guard_on_a_catch_all_moves_a_parameter_its_arm_returns \
                       refuse_guard_on_a_catch_all_moves_a_parameter_its_arm_tries \
                       refuse_guard_on_a_catch_all_moves_after_an_arm_that_moves_its_arm_returns \
                       refuse_guard_on_a_refutable_pattern_moves_a_later_arm_returns \
                       refuse_guard_on_a_refutable_pattern_moves_its_arm_returns \
                       refuse_guard_reads_its_arm_moves_the_box_the_catch_all_keeps_it \
                       refuse_guard_takes_a_box_apart_a_later_arm_frees_the_tree \
                       refuse_guard_takes_a_box_apart_its_arm_frees_the_root \
                       refuse_inner_arm_moves_its_binding_outer_binding_read \
                       refuse_inner_arm_same_name_moves_its_binding_outer_variable_moved_outer_binding_read \
                       refuse_inner_arm_same_name_moves_its_variable_the_other_arms_keep_it \
                       refuse_inner_arm_same_name_moves_the_outer_variable_the_other_arms_keep_it \
                       refuse_inner_arm_same_name_reads_outer_variable_moved_outer_binding_read \
                       refuse_letelse_in_a_block_of_an_arm_of_its_bindings_name \
                       refuse_letelse_in_an_arm_of_its_bindings_name \
                       refuse_letelse_of_a_box_target_binding_moved_on \
                       refuse_letelse_of_a_box_target_second_binding_moved_on \
                       refuse_letelse_of_several_on_a_field_moves_one \
                       refuse_letelse_of_several_on_a_field_moves_one_not_first \
                       refuse_letelse_of_two_box_targets_the_second_moved_on \
                       refuse_loop_break_path_moves_the_variable_binding_read_after_the_loop \
                       refuse_loop_break_path_replaces_the_variable_binding_read_after_the_loop \
                       refuse_loop_breaks_before_it_assigns_the_variable_it_found_moved \
                       refuse_loop_continue_path_replaces_the_variable_binding_read_after_the_loop \
                       refuse_loop_in_an_arm_reads_its_binding_then_replaces_the_field \
                       refuse_loop_in_an_arm_reads_its_binding_then_replaces_the_variable \
                       refuse_loop_moves_a_binding_out_of_a_binding_then_assigns_the_variable \
                       refuse_loop_of_no_turn_leaves_the_variable_it_assigns_moved \
                       refuse_loop_reads_a_binding_an_inner_loops_break_path_replaces_the_variable \
                       refuse_loop_reads_a_binding_an_inner_loops_continue_path_replaces_the_variable \
                       refuse_loop_reads_a_binding_in_its_condition_then_replaces_its_variable \
                       refuse_loop_reads_a_binding_its_continue_path_moves_and_assigns_the_variable \
                       refuse_loop_reads_a_binding_its_continue_path_replaces_the_variable \
                       refuse_loop_reads_a_binding_then_assigns_its_variable \
                       refuse_loop_reads_a_binding_then_moves_and_assigns_its_variable \
                       refuse_loop_reads_a_binding_then_replaces_its_variable \
                       refuse_loop_second_break_path_replaces_the_variable_binding_read_after_the_loop \
                       refuse_loop_while_true_breaks_that_disagree \
                       refuse_loop_while_true_keeps_then_moves_refused_at_the_break_that_moves \
                       refuse_loop_while_true_third_break_moves_what_the_first_two_keep \
                       refuse_new_reads_in_a_field_what_its_allocators_call_took \
                       refuse_or_pattern_binds_a_name_a_let_takes_before_it \
                       refuse_owner_let_after_an_arm_binding_of_its_name_starts_as_null \
                       refuse_owning_enum_field_through_a_pointer_to_a_consuming_fn \
                       refuse_pattern_binds_twice_a_name_a_let_takes_before_it \
                       refuse_push_an_owning_enum_field_reached_through_a_pointer \
                       refuse_replace_a_field_then_reads_an_arm_binding_of_it \
                       refuse_replace_a_field_through_a_binding_of_a_let_else \
                       refuse_replace_an_element_then_reads_an_arm_binding_of_it \
                       refuse_replace_ends_the_bindings_of_its_variable \
                       refuse_replace_in_a_guard_of_what_is_matched \
                       refuse_replace_in_a_guard_takes_an_owner_from_outside \
                       refuse_replace_in_a_loop_takes_an_owner_from_outside \
                       refuse_replace_in_an_arm_of_what_is_matched_then_reads_its_binding \
                       refuse_replace_moves_what_its_pointer_reaches \
                       refuse_replace_not_through_a_pointer \
                       refuse_replace_result_discarded \
                       refuse_replace_takes_its_own_variable \
                       refuse_replace_through_a_binding_of_a_let_else \
                       refuse_replace_through_a_const_pointer \
                       refuse_replace_through_a_for_element \
                       refuse_replace_through_a_got_view \
                       refuse_replace_through_an_arm_binding \
                       refuse_replace_through_an_arm_binding_on_a_field \
                       refuse_replace_with_a_value_of_another_type \
                       refuse_replace_with_one_argument \
                       refuse_replace_with_three_arguments \
                       refuse_temporarys_arm_binding_named_as_a_live_letelse_binding_moved \
                       refuse_two_guards_move_one_owner \
                       refuse_value_arm_binding_named_as_a_live_letelse_binding_moves_its_variable \
                       refuse_value_arm_binding_named_as_a_parameter_handed_on_then_used_twice \
                       refuse_var_arm_param_the_other_arm_keeps_it \
                       refuse_var_arm_push_the_other_arm_keeps_it \
                       refuse_var_for_param \
                       refuse_var_for_push \
                       refuse_var_guard_param \
                       refuse_var_guard_push \
                       refuse_var_if_param_the_other_branch_keeps_it \
                       refuse_var_if_push_the_other_branch_keeps_it \
                       refuse_var_valueif_param_the_other_branch_keeps_it \
                       refuse_var_valueif_push_the_other_branch_keeps_it \
                       refuse_var_while_param \
                       refuse_var_while_push \
                       refuse_vec_into_items_called_by_a_program \
                       refuse_vec_into_items_named_by_a_program \
                       run_a_derived_clone_of_what_may_hold_a_string \
                       run_a_string_cloned_where_nothing_else_makes_one \
                       run_an_owner_lent_to_its_own_type_or_by_a_cast_stays_the_callers \
                       run_arm_binding_a_payload_returns_before_moving_it \
                       run_arm_binding_moved_named_as_a_letelse_binding_read_twice \
                       run_arm_binding_named_as_a_later_letelse_binding \
                       run_arm_binding_named_as_a_let_in_scope_each_moved_once \
                       run_arm_binding_named_as_a_let_of_a_closed_block \
                       run_arm_binding_named_as_a_letelse_binding_another_is_taken_from \
                       run_arm_binding_named_as_a_letelse_binding_of_a_closed_block_moved \
                       run_arm_binding_named_as_a_letelse_binding_of_a_closed_block_variable_moved \
                       run_arm_binding_named_as_a_live_letelse_binding_moved \
                       run_arm_binding_named_as_a_live_letelse_binding_only_reads \
                       run_arm_binding_named_as_a_moved_let \
                       run_arm_binding_named_as_a_parameter_each_moved_once \
                       run_arm_binding_named_as_a_tuple_name \
                       run_arm_binding_shadows_an_owner_in_scope_arm_returns \
                       run_arm_binding_shadows_an_owner_in_scope_arm_returns_moving_its_variable \
                       run_arm_binding_shadows_an_owner_in_scope_arm_tries \
                       run_arm_binding_shadows_an_owner_in_scope_loop_arm_breaks \
                       run_arm_binding_shadows_an_owner_in_scope_loop_arm_continues \
                       run_arm_moves_both_siblings \
                       run_arm_moves_the_matched_enum_whole_then_breaks \
                       run_arm_moves_the_matched_enum_whole_then_returns \
                       run_arm_moves_the_variable_binding_unused \
                       run_arm_other_arm_moves_the_variable \
                       run_arm_owner_named_as_a_field_letelse_view_of_another_block \
                       run_arm_reads_in_a_loop_then_the_variable_moved_after \
                       run_arm_reads_its_binding_then_moves_the_variable \
                       run_arm_returns_a_value_reading_its_binding \
                       run_arm_returns_its_binding_from_inside_an_if \
                       run_arm_returns_its_binding_its_variable_not_released_after \
                       run_assign_a_module_global_keeps_the_bindings_of_a_local_of_its_name \
                       run_assign_after_moving_the_binding_on \
                       run_assign_in_a_guard_an_owner_not_matched \
                       run_assign_in_a_loop_after_moving_the_variable \
                       run_assign_in_a_loop_after_reading_the_binding \
                       run_assign_in_a_loop_in_an_arm_after_reading_its_binding \
                       run_assign_to_a_field_of_an_owner_the_value_borrows_lends_it_first \
                       run_bound_accessor_in_another_module \
                       run_bound_enumerate_pairs_a_view \
                       run_bound_filter_closure_reads_its_element \
                       run_bound_fold_closure_reads_its_element \
                       run_bound_for_one_pass_then_read \
                       run_bound_map_building_closure \
                       run_bound_map_closure_reads_its_element \
                       run_bound_map_of_owners_through_the_prelude \
                       run_bound_name_bound_as_view_and_as_owner \
                       run_bound_owner_on_one_branch_view_on_the_other \
                       run_bound_producing_iterator \
                       run_bound_struct_around_a_view_returned \
                       run_bound_take_passes_views_on \
                       run_bound_trait_accessor_through_a_bound \
                       run_bound_tree_freed_through_its_own_boxes \
                       run_bound_view_scalars_pushed \
                       run_box_option_guarded_none_arm_then_a_catch_all \
                       run_box_option_letelse_whose_else_returns \
                       run_box_option_match_statement_whose_none_arm_reads_nothing \
                       run_box_option_match_whose_none_arm_builds_a_default \
                       run_box_option_orelse_default_built_in_place \
                       run_branch_moves_and_assigns_the_variable_of_a_letelse_view \
                       run_call_arm_param \
                       run_call_arm_push \
                       run_call_arm_read \
                       run_call_arm_return \
                       run_call_fn_param \
                       run_call_fn_push \
                       run_call_fn_read \
                       run_call_fn_return \
                       run_call_for_param \
                       run_call_for_push \
                       run_call_for_read \
                       run_call_for_return \
                       run_call_guard_param \
                       run_call_guard_push \
                       run_call_guard_read \
                       run_call_guard_return \
                       run_call_if_param \
                       run_call_if_push \
                       run_call_if_read \
                       run_call_if_return \
                       run_call_in_a_defer_takes_a_variable \
                       run_call_of_a_builtin_named_as_a_renamed_let \
                       run_call_of_a_for_element_that_is_a_fn_pointer \
                       run_call_of_a_function_named_as_a_for_variable \
                       run_call_of_a_function_named_as_a_renamed_arm_binding \
                       run_call_of_a_function_named_as_a_renamed_let_of_an_int \
                       run_call_of_a_let_closure_after_an_arm_binding_of_its_name \
                       run_call_of_a_let_fn_pointer_after_an_arm_binding_of_its_name \
                       run_call_of_a_let_fn_pointer_named_as_a_let_of_a_closed_block \
                       run_call_of_an_arm_fn_pointer \
                       run_call_of_an_arm_fn_pointer_a_method_reads_out_of_its_field \
                       run_call_of_an_arm_fn_pointer_in_its_guard_alone \
                       run_call_of_an_arm_fn_pointer_named_as_a_function_of_c \
                       run_call_of_len_named_as_a_renamed_arm_binding \
                       run_call_of_len_named_as_a_renamed_let \
                       run_call_valueif_param \
                       run_call_valueif_push \
                       run_call_valueif_read \
                       run_call_valueif_return \
                       run_call_while_param \
                       run_call_while_push \
                       run_call_while_read \
                       run_call_while_return \
                       run_call_with_param \
                       run_call_with_push \
                       run_call_with_read \
                       run_call_with_return \
                       run_compound_assign_on_a_field_of_an_owner \
                       run_compound_assign_on_an_owners_field_in_a_loop_that_moves_it_out \
                       run_deref_arm_read \
                       run_deref_fn_read \
                       run_deref_for_read \
                       run_deref_guard_read \
                       run_deref_if_read \
                       run_deref_valueif_read \
                       run_deref_while_read \
                       run_deref_with_read \
                       run_element_arm_read \
                       run_element_fn_read \
                       run_element_for_read \
                       run_element_guard_read \
                       run_element_if_read \
                       run_element_valueif_read \
                       run_element_while_read \
                       run_element_with_read \
                       run_enum_binding_of_a_parameter_returned \
                       run_enum_hand_written_letelse_block_read_twice \
                       run_enum_letelse_binding_moved_once \
                       run_enum_letelse_on_a_call_owns \
                       run_enum_letelse_on_two_elements \
                       run_enum_letelse_twice_on_a_variable \
                       run_enum_none_table_read \
                       run_enum_same_name_from_two_variables \
                       run_enum_several_one_used_up_by_a_match_other_read \
                       run_enum_two_payloads_one_moved_other_read \
                       run_enum_two_payloads_read_twice_on_one_variable \
                       run_enum_variable_assigned_after_binding_moved \
                       run_enum_variable_made_inside_the_loop \
                       run_enum_view_deref_read \
                       run_enum_view_for_element_read \
                       run_enum_view_letelse_binding_on_a_field_read \
                       run_field_arm_read \
                       run_field_arm_reads_then_struct_moved \
                       run_field_fn_read \
                       run_field_for_read \
                       run_field_guard_read \
                       run_field_if_read \
                       run_field_letelse_of_several_only_read \
                       run_field_letelse_read_twice \
                       run_field_valueif_read \
                       run_field_while_read \
                       run_field_with_read \
                       run_for_arm_read \
                       run_for_arm_return \
                       run_for_fn_read \
                       run_for_fn_return \
                       run_for_for_read \
                       run_for_for_return \
                       run_for_guard_read \
                       run_for_guard_return \
                       run_for_if_read \
                       run_for_if_return \
                       run_for_valueif_read \
                       run_for_valueif_return \
                       run_for_vec_beside_a_struct_named_as_the_preludes \
                       run_for_vec_body_tries \
                       run_for_vec_continues \
                       run_for_vec_in_a_for_vec_breaks \
                       run_for_vec_iter_keeps_the_vector \
                       run_for_vec_of_ints_breaks \
                       run_for_vec_releases_before_its_defers \
                       run_for_vec_takes_a_call_result_runs_out \
                       run_for_vec_takes_a_parameter_returns \
                       run_for_vec_takes_a_variable_breaks \
                       run_for_vec_takes_an_empty_vector \
                       run_for_while_read \
                       run_for_while_return \
                       run_for_with_read \
                       run_for_with_return \
                       run_free_asks_its_allocators_call_once \
                       run_get_arm_read \
                       run_get_arm_return \
                       run_get_fn_read \
                       run_get_fn_return \
                       run_get_for_read \
                       run_get_for_return \
                       run_get_guard_read \
                       run_get_guard_return \
                       run_get_if_read \
                       run_get_if_return \
                       run_get_valueif_read \
                       run_get_valueif_return \
                       run_get_while_read \
                       run_get_while_return \
                       run_get_with_read \
                       run_get_with_return \
                       run_guard_copies_an_int_binding_and_an_int \
                       run_guard_hands_an_owner_to_a_pointer \
                       run_guard_makes_an_enum_owner_and_moves_it_whole \
                       run_guard_makes_an_enum_owner_and_moves_its_binding \
                       run_guard_moves_a_binding_of_a_let_else_made_in_it \
                       run_guard_moves_an_owner_and_puts_one_back \
                       run_guard_moves_an_owner_it_makes \
                       run_guard_reads_an_owner \
                       run_guard_reads_an_owner_its_arm_returns \
                       run_guard_reads_its_arm_moves_the_box \
                       run_guard_reads_its_binding_a_later_arm_moves_it \
                       run_inner_arm_same_name_moves_its_variable_outer_binding_read_after \
                       run_inner_arm_same_name_moves_the_outer_variable_reads_its_own \
                       run_letelse_binding_as_the_tail_value \
                       run_letelse_binding_kept_on_the_return_path_taken \
                       run_letelse_binding_moved_on_the_return_path_taken \
                       run_letelse_binding_returned \
                       run_letelse_on_a_letelse_binding_of_a_box \
                       run_letelse_on_a_parameter_moves_its_binding \
                       run_letelse_on_a_view_and_an_arm_binding_of_its_name \
                       run_letelse_on_the_field_of_a_letelse_binding_of_a_call \
                       run_letelse_view_read_at_the_end_of_a_function_of_no_value \
                       run_letelse_view_read_in_a_loop \
                       run_letelse_view_read_in_main \
                       run_letelse_view_read_in_the_returned_value \
                       run_letelse_view_read_into_a_let_then_returned \
                       run_loop_arm_breaks_reading_its_binding \
                       run_loop_break_path_replaces_the_variable_after_reading_the_binding \
                       run_loop_continue_path_replaces_the_variable_after_reading_the_binding \
                       run_loop_moves_and_assigns_the_variable_of_a_letelse_view \
                       run_loop_moves_and_assigns_the_variable_of_a_letelse_view_used_after \
                       run_loop_return_path_replaces_the_variable_binding_read_after_the_loop \
                       run_loop_while_true_assigns_a_vector_it_found_moved \
                       run_loop_while_true_breaks_in_a_branch_after_moving \
                       run_loop_while_true_continues_then_moves_and_breaks \
                       run_loop_while_true_inside_a_loop_moves_a_vector_of_the_outer_body \
                       run_loop_while_true_inside_a_loop_moves_the_outer_vector \
                       run_loop_while_true_inside_a_while_true_moves_the_vector_both_break \
                       run_loop_while_true_moves_a_vector_and_breaks \
                       run_loop_without_a_false_condition_assigns_the_variable_it_found_moved \
                       run_match_arm_reads_its_binding_the_variable_released_after \
                       run_new_and_free_ask_their_allocator_before_a_block_beside_it \
                       run_new_asks_an_index_and_a_block_for_its_allocator_once \
                       run_new_asks_its_allocators_call_once \
                       run_new_hands_an_owner_to_its_allocators_call \
                       run_new_in_a_condition_asks_its_allocator_there \
                       run_replace_a_field_after_reading_an_arm_binding_of_it \
                       run_replace_a_field_through_a_struct_pointer \
                       run_replace_a_variable_whole \
                       run_replace_an_array_element \
                       run_replace_an_element_after_reading_an_arm_binding_of_it \
                       run_replace_an_element_at_a_computed_index \
                       run_replace_an_enum_owner_through_a_pointer \
                       run_replace_an_int \
                       run_replace_as_a_receiver \
                       run_replace_as_a_returned_value \
                       run_replace_as_an_arm_value \
                       run_replace_beside_a_let_of_its_name \
                       run_replace_beside_a_read_of_its_place_436 \
                       run_replace_ends_the_bindings_after_their_last_read \
                       run_replace_generic \
                       run_replace_in_a_callee_a_binding_reads_the_old_value_460 \
                       run_replace_in_a_guard_with_a_fresh_value \
                       run_replace_in_a_loop \
                       run_replace_in_a_while_condition \
                       run_replace_in_the_right_operand_of_and \
                       run_replace_nested \
                       run_replace_result_moved_on \
                       run_replace_result_unused \
                       run_replace_through_a_called_pointer \
                       run_replace_through_a_called_pointer_takes_its_own_variable_460 \
                       run_replace_through_a_pointer_a_binding_reads_the_old_value_460 \
                       run_replace_through_an_own_pointer \
                       run_replace_what_an_arm_matched_without_reading_its_binding \
                       run_try_err_over_an_owning_ok_payload \
                       run_try_err_over_an_owning_ok_payload_beside_a_live_owner \
                       run_value_arm_hands_on_a_binding_named_as_a_letelse_binding \
                       run_value_match_arm_returns_its_binding \
                       run_var_arm_param \
                       run_var_arm_push \
                       run_var_arm_read \
                       run_var_arm_return \
                       run_var_fn_param \
                       run_var_fn_push \
                       run_var_fn_read \
                       run_var_fn_return \
                       run_var_for_read \
                       run_var_for_return \
                       run_var_guard_read \
                       run_var_guard_return \
                       run_var_if_param \
                       run_var_if_push \
                       run_var_if_read \
                       run_var_if_return \
                       run_var_valueif_param \
                       run_var_valueif_push \
                       run_var_valueif_read \
                       run_var_valueif_return \
                       run_var_while_read \
                       run_var_while_return \
                       run_var_with_param \
                       run_var_with_push \
                       run_var_with_read \
                       run_var_with_return \
                       run_variable_named_as_the_binding_of_the_arm_that_gives_it
.PHONY: selfhost-viewmatrix
selfhost-viewmatrix: $(EXILC_BIN)
	@$(CAPTURE) check viewmatrix || exit 1; \
	n=0; nr=0; nf=0; fail=0; \
	mkdir -p $(C_OUT) $(HOST_OUT); \
	rm -f $(HOST_OUT)/vm_ctl $(C_OUT)/vm_ctl.out; \
	for s in tests/letview/ledger_stub.c tests/letview/ledger_control.c; do test -s $$s || { echo "selfhost-viewmatrix: MISSING/EMPTY $$s"; exit 1; }; done; \
	cc -ansi -pedantic -Wall -Werror -o $(HOST_OUT)/vm_ctl tests/letview/ledger_control.c tests/letview/ledger_stub.c \
	  || { echo "selfhost-viewmatrix: the ledger control does not build"; exit 1; }; \
	$(HOST_OUT)/vm_ctl > $(C_OUT)/vm_ctl.out 2>&1; rc=$$?; \
	{ [ $$rc -eq 3 ] && grep -q '^second free of a block$$' $(C_OUT)/vm_ctl.out; } \
	  || { echo "selfhost-viewmatrix: the ledger does not see a block released twice, or leaves it readable (rc $$rc) - every row would read clean"; exit 1; }; \
	for b in $(VIEWMATRIX_FIXTURES); do \
	  test -f tests/viewmatrix/$$b.exl || { echo "selfhost-viewmatrix: MISSING tests/viewmatrix/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/viewmatrix/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(VIEWMATRIX_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-viewmatrix: $$b is not in VIEWMATRIX_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(VIEWMATRIX_FIXTURES); do \
	  f=tests/viewmatrix/$$b.exl; exp=tests/viewmatrix/$$b.expected; ans=tests/viewmatrix/$$b.reference; \
	  rm -f $(C_OUT)/vm_p.c $(C_OUT)/vm_p.err $(C_OUT)/vm_p.out $(HOST_OUT)/vm_p; \
	  test -s $$exp || { echo "selfhost-viewmatrix: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  test -s $$ans || { echo "selfhost-viewmatrix: MISSING/EMPTY $$ans - the answer would go unheld"; fail=1; continue; }; \
	  n=$$((n+1)); \
	  case "$$b" in \
	  run_*) \
	    test "`head -1 $$ans`" = runs || { echo "selfhost-viewmatrix: $$b - an answer that does not run"; fail=1; continue; }; \
	    $(EXILC_BIN) --target c --c-out $(C_OUT)/vm_p.c $$f >/dev/null 2>$(C_OUT)/vm_p.err \
	      || { echo "selfhost-viewmatrix: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/vm_p.err`"; fail=1; continue; }; \
	    test -s $(C_OUT)/vm_p.c || { echo "selfhost-viewmatrix: $$b - EMPTY emitted C"; fail=1; continue; }; \
	    test "c `md5sum < $(C_OUT)/vm_p.c | cut -c1-32`" = "`sed -n 2p $$ans`" || { echo "selfhost-viewmatrix: $$b - the port's C is not the answer's"; fail=1; continue; }; \
	    cc -O2 -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -o $(HOST_OUT)/vm_p $(C_OUT)/vm_p.c tests/letview/ledger_stub.c $(SYS_HOST) \
	      || { echo "selfhost-viewmatrix: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	    $(HOST_OUT)/vm_p > $(C_OUT)/vm_p.out 2>&1; rc=$$?; \
	    if grep -q '^second free of a block$$\|^free of a block never handed out$$' $(C_OUT)/vm_p.out; then echo "selfhost-viewmatrix: $$b - `grep -m1 'free' $(C_OUT)/vm_p.out` (exit $$rc)"; fail=1; continue; fi; \
	    cmp -s $(C_OUT)/vm_p.out $$exp || { echo "selfhost-viewmatrix: $$b - OUTPUT"; diff $$exp $(C_OUT)/vm_p.out | head -4; fail=1; continue; }; \
	    tail -n +3 $$ans | cmp -s - $$exp || { echo "selfhost-viewmatrix: $$b - .expected is not the answer's output"; fail=1; continue; }; \
	    nr=$$((nr+1));; \
	  refuse_*) \
	    test "`head -1 $$ans`" = refuses || { echo "selfhost-viewmatrix: $$b - an answer that does not refuse"; fail=1; continue; }; \
	    if $(EXILC_BIN) --target c --c-out $(C_OUT)/vm_p.c $$f >/dev/null 2>$(C_OUT)/vm_p.err; then echo "selfhost-viewmatrix: $$b - the port ACCEPTED it"; fail=1; continue; fi; \
	    test ! -s $(C_OUT)/vm_p.c || { echo "selfhost-viewmatrix: $$b - the port refused it and wrote C"; fail=1; continue; }; \
	    test "`grep -m1 'error:' $(C_OUT)/vm_p.err`" = "`sed -n 2p $$ans`" || { echo "selfhost-viewmatrix: $$b - refused with another line:"; echo "  want: `sed -n 2p $$ans`"; echo "  got:  `grep -m1 'error:' $(C_OUT)/vm_p.err`"; fail=1; continue; }; \
	    tail -n +2 $$ans | cmp -s - $$exp || { echo "selfhost-viewmatrix: $$b - .expected is not the answer's line"; fail=1; continue; }; \
	    nf=$$((nf+1));; \
	  *) echo "selfhost-viewmatrix: $$b has no class prefix (run_, refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/vm_p.c $(C_OUT)/vm_p.err $(C_OUT)/vm_p.out $(HOST_OUT)/vm_p $(HOST_OUT)/vm_ctl $(C_OUT)/vm_ctl.out; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	test $$nr -ge 248 -a $$nf -ge 295 || { echo "selfhost-viewmatrix: $$nr run_ rows and $$nf refuse_ rows passed - each scrutinee, scope, use and edge needs its row"; exit 1; }; \
	echo "selfhost-viewmatrix: clean (the ledger sees a block released twice; $$nr run_ rows release each owner once and no view, $$nf refuse_ rows keep a view out of a parameter and a push)"

# ===== associated types under a bound, read where they are written =====
#
# A bound that pins associated types (`<F: |int|->int>`, `F: Fn1` with `Arg` and
# `Output`) holds the impl a call finds to them (#390). Where the reference reads
# them it is wrong twice, and the port reads them as they are written: a generic
# impl's `type Arg = T` with `T` the instance's argument (#417), and the bound's
# own types in the module that writes the bound, never at the call (#418). The
# rows pin both readings against the reference's in five classes; a captureless
# lambda the prelude's adapters refuse as a fn pointer (#135) and a module's
# trait `Iterator` (#421) stand beside them.
.PHONY: selfhost-boundassoc
BOUNDASSOC_FIXTURES := div_g_arg_met_fn_unused \
                       div_g_arg_met_fn_used \
                       div_g_arg_met_impl_unused \
                       div_g_arg_met_impl_used \
                       split_g_arg_unmet1_fn_unused \
                       split_g_arg_unmet1_fn_used \
                       split_g_arg_unmet1_impl_unused \
                       split_g_arg_unmet1_impl_used \
                       div_g_both_met_fn_unused \
                       div_g_both_met_fn_used \
                       div_g_both_met_impl_unused \
                       div_g_both_met_impl_used \
                       split_g_both_unmet1_fn_unused \
                       split_g_both_unmet1_fn_used \
                       split_g_both_unmet1_impl_unused \
                       split_g_both_unmet1_impl_used \
                       div_g_fn2_arg1_met_fn_unused \
                       div_g_fn2_arg1_met_fn_used \
                       div_g_fn2_arg1_met_impl_unused \
                       div_g_fn2_arg1_met_impl_used \
                       split_g_fn2_arg1_unmet1_fn_unused \
                       split_g_fn2_arg1_unmet1_fn_used \
                       split_g_fn2_arg1_unmet1_impl_unused \
                       split_g_fn2_arg1_unmet1_impl_used \
                       div_g_option_met_fn_unused \
                       div_g_option_met_fn_used \
                       div_g_option_met_impl_unused \
                       div_g_option_met_impl_used \
                       split_g_option_unmet1_fn_unused \
                       split_g_option_unmet1_fn_used \
                       split_g_option_unmet1_impl_unused \
                       split_g_option_unmet1_impl_used \
                       div_g_output_met_fn_unused \
                       div_g_output_met_fn_used \
                       div_g_output_met_impl_unused \
                       div_g_output_met_impl_used \
                       split_g_output_unmet1_fn_unused \
                       split_g_output_unmet1_fn_used \
                       split_g_output_unmet1_impl_unused \
                       split_g_output_unmet1_impl_used \
                       run_g_plain_control_met_fn_unused \
                       run_g_plain_control_met_fn_used \
                       run_g_plain_control_met_impl_unused \
                       run_g_plain_control_met_impl_used \
                       div_g_pointer_met_fn_unused \
                       div_g_pointer_met_fn_used \
                       div_g_pointer_met_impl_unused \
                       div_g_pointer_met_impl_used \
                       split_g_pointer_unmet1_fn_unused \
                       split_g_pointer_unmet1_fn_used \
                       split_g_pointer_unmet1_impl_unused \
                       split_g_pointer_unmet1_impl_used \
                       div_g_two_params_met_fn_unused \
                       div_g_two_params_met_fn_used \
                       div_g_two_params_met_impl_unused \
                       div_g_two_params_met_impl_used \
                       split_g_two_params_unmet1_fn_unused \
                       split_g_two_params_unmet1_fn_used \
                       split_g_two_params_unmet1_impl_unused \
                       split_g_two_params_unmet1_impl_used \
                       split_g_two_params_unmet2_fn_unused \
                       split_g_two_params_unmet2_fn_used \
                       split_g_two_params_unmet2_impl_unused \
                       split_g_two_params_unmet2_impl_used \
                       div_m_enum_fn_unused_no_twin_impl_names_modules_from_root \
                       div_m_enum_fn_unused_no_twin_impl_names_modules_from_sibling \
                       div_m_enum_fn_unused_twin_impl_names_modules_from_root \
                       div_m_enum_fn_unused_twin_impl_names_modules_from_sibling \
                       divline_m_enum_fn_unused_twin_impl_names_twins_from_root \
                       divline_m_enum_fn_unused_twin_impl_names_twins_from_sibling \
                       div_m_enum_fn_used_no_twin_impl_names_modules_from_root \
                       div_m_enum_fn_used_no_twin_impl_names_modules_from_sibling \
                       div_m_enum_fn_used_twin_impl_names_modules_from_root \
                       div_m_enum_fn_used_twin_impl_names_modules_from_sibling \
                       split_m_enum_fn_used_twin_impl_names_twins_from_root \
                       split_m_enum_fn_used_twin_impl_names_twins_from_sibling \
                       div_m_enum_impl_unused_no_twin_impl_names_modules_from_root \
                       div_m_enum_impl_unused_no_twin_impl_names_modules_from_sibling \
                       div_m_enum_impl_unused_twin_impl_names_modules_from_root \
                       div_m_enum_impl_unused_twin_impl_names_modules_from_sibling \
                       divline_m_enum_impl_unused_twin_impl_names_twins_from_root \
                       divline_m_enum_impl_unused_twin_impl_names_twins_from_sibling \
                       div_m_enum_impl_used_no_twin_impl_names_modules_from_root \
                       div_m_enum_impl_used_no_twin_impl_names_modules_from_sibling \
                       div_m_enum_impl_used_twin_impl_names_modules_from_root \
                       div_m_enum_impl_used_twin_impl_names_modules_from_sibling \
                       split_m_enum_impl_used_twin_impl_names_twins_from_root \
                       split_m_enum_impl_used_twin_impl_names_twins_from_sibling \
                       div_m_struct_fn_unused_no_twin_impl_names_modules_from_root \
                       div_m_struct_fn_unused_no_twin_impl_names_modules_from_sibling \
                       div_m_struct_fn_unused_twin_impl_names_modules_from_root \
                       div_m_struct_fn_unused_twin_impl_names_modules_from_sibling \
                       divline_m_struct_fn_unused_twin_impl_names_twins_from_root \
                       divline_m_struct_fn_unused_twin_impl_names_twins_from_sibling \
                       div_m_struct_fn_used_no_twin_impl_names_modules_from_root \
                       div_m_struct_fn_used_no_twin_impl_names_modules_from_sibling \
                       div_m_struct_fn_used_twin_impl_names_modules_from_root \
                       div_m_struct_fn_used_twin_impl_names_modules_from_sibling \
                       split_m_struct_fn_used_twin_impl_names_twins_from_root \
                       split_m_struct_fn_used_twin_impl_names_twins_from_sibling \
                       div_m_struct_impl_unused_no_twin_impl_names_modules_from_root \
                       div_m_struct_impl_unused_no_twin_impl_names_modules_from_sibling \
                       div_m_struct_impl_unused_twin_impl_names_modules_from_root \
                       div_m_struct_impl_unused_twin_impl_names_modules_from_sibling \
                       divline_m_struct_impl_unused_twin_impl_names_twins_from_root \
                       divline_m_struct_impl_unused_twin_impl_names_twins_from_sibling \
                       div_m_struct_impl_used_no_twin_impl_names_modules_from_root \
                       div_m_struct_impl_used_no_twin_impl_names_modules_from_sibling \
                       div_m_struct_impl_used_twin_impl_names_modules_from_root \
                       div_m_struct_impl_used_twin_impl_names_modules_from_sibling \
                       split_m_struct_impl_used_twin_impl_names_twins_from_root \
                       split_m_struct_impl_used_twin_impl_names_twins_from_sibling \
                       div_generic_impl_arg \
                       split_generic_impl_arg_unmet \
                       div_bound_type_in_module \
                       div_bound_type_in_module_root_twin \
                       divline_root_twin_given_the_wrong_p \
                       run_map_lambda_under_bound \
                       run_filter_lambda_under_bound \
                       run_map_lambda_in_for \
                       run_map_built_not_iterated \
                       run_filter_built_not_iterated \
                       run_fold_lambda \
                       run_lambda_chain_map_then_filter \
                       run_lambda_to_map_in_a_module \
                       run_lambda_to_a_users_method_under_a_sugar_bound \
                       run_lambda_to_a_users_method_with_an_unbounded_parameter \
                       run_lambda_numbering_with_a_closure_and_a_let_in_one_fn \
                       run_lambda_numbering_across_two_fns \
                       refuse_lambda_straight_to_a_method_wanting_a_fn_pointer \
                       refuse_lambda_straight_to_push_on_a_vec_of_fn_pointers \
                       run_lambda_bound_to_a_let_then_given_to_a_method_wanting_a_fn_pointer \
                       div_void_lambda_to_a_method_under_an_fn1_bound \
                       split_lambda_to_map_in_a_plain_method \
                       split_lambda_to_map_in_a_generic_method \
                       refuse_lambda_to_a_static_method_under_a_sugar_bound \
                       refuse_lambda_to_a_free_fn_under_a_sugar_bound \
                       run_lambda_to_a_free_fn_wanting_a_fn_pointer \
                       run_lambda_bound_to_a_let_and_called \
                       refuse_lambda_through_a_let_into_map \
                       run_capturing_lambda_in_map \
                       refuse_named_fn_in_map \
                       run_capturing_lambda_to_a_users_method \
                       div_module_trait_iterator_users_type_meets_it \
                       split_users_trait_eq_string_under_bound \
                       refuse_out_only \
                       refuse_impl_in_module_root_twin \
                       div_g_vec_param_met \
                       split_g_vec_param_unmet \
                       div_m_nested_module_type \
                       run_m_called_from_a_child \
                       div_method_own_bound_in_a_module \
                       div_static_method_own_bound_in_a_module
selfhost-boundassoc: $(EXILC_BIN)
	@$(CAPTURE) check boundassoc || exit 1; \
	nr=0; nf=0; nd=0; nl=0; ns=0; fail=0; \
	for b in $(BOUNDASSOC_FIXTURES); do \
	  test -f tests/boundassoc/$$b.exl || { echo "selfhost-boundassoc: MISSING tests/boundassoc/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/boundassoc/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(BOUNDASSOC_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-boundassoc: $$b is not in BOUNDASSOC_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(BOUNDASSOC_FIXTURES); do \
	  f=tests/boundassoc/$$b.exl; exp=tests/boundassoc/$$b.expected; ref=tests/boundassoc/$$b.reference; \
	  test -s $$exp || { echo "selfhost-boundassoc: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-boundassoc: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/ba_p.c $(C_OUT)/ba_p.err $(C_OUT)/ba_cc.err $(C_OUT)/ba_run.txt $(HOST_OUT)/ba_p; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      test "`head -1 $$ref`" = runs || { echo "selfhost-boundassoc: $$b - a run_ row the reference does not run"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ba_p.c $$f >/dev/null 2>$(C_OUT)/ba_p.err \
	        || { echo "selfhost-boundassoc: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ba_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/ba_p.c || { echo "selfhost-boundassoc: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/ba_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-boundassoc: $$b - the port's C is not the reference's"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ba_p $(C_OUT)/ba_p.c $(SYS_HOST) \
	        || { echo "selfhost-boundassoc: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/ba_p > $(C_OUT)/ba_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ba_run.txt $$exp || { echo "selfhost-boundassoc: $$b - OUTPUT"; diff $$exp $(C_OUT)/ba_run.txt | head -4; fail=1; continue; }; \
	      tail -n +3 $$ref | cmp -s - $$exp || { echo "selfhost-boundassoc: $$b - .expected is not the reference's output"; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-boundassoc: $$b - a refuse_ row the reference does not refuse"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ba_p.c $$f >/dev/null 2>$(C_OUT)/ba_p.err; \
	      test ! -f $(C_OUT)/ba_p.c || { echo "selfhost-boundassoc: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ba_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      test "$$want" = "$$rline" || { echo "selfhost-boundassoc: $$b - .expected is not the reference's line"; fail=1; continue; }; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-boundassoc: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    div_*) \
	      nd=$$((nd+1)); rv=`head -1 $$ref`; \
	      test "$$rv" = refuses || test "$$rv" = runs || { echo "selfhost-boundassoc: $$b - a div_ row whose reference neither refuses nor runs: $$rv"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ba_p.c $$f >/dev/null 2>$(C_OUT)/ba_p.err \
	        || { echo "selfhost-boundassoc: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ba_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/ba_p.c || { echo "selfhost-boundassoc: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ba_p $(C_OUT)/ba_p.c $(SYS_HOST) \
	        || { echo "selfhost-boundassoc: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/ba_p > $(C_OUT)/ba_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ba_run.txt $$exp || { echo "selfhost-boundassoc: $$b - OUTPUT"; diff $$exp $(C_OUT)/ba_run.txt | head -4; fail=1; continue; }; \
	      if [ "$$rv" = runs ] && tail -n +3 $$ref | cmp -s - $$exp; then \
	        echo "selfhost-boundassoc: $$b - the reference runs to the same output: no divergence, a run_ row"; fail=1; fi; \
	      ;; \
	    divline_*) \
	      nl=$$((nl+1)); \
	      test "`head -1 $$ref`" = runs || { echo "selfhost-boundassoc: $$b - a divline_ row the reference does not run"; fail=1; continue; }; \
	      test -n "`tail -n +3 $$ref`" || { echo "selfhost-boundassoc: $$b - a divline_ row whose reference prints nothing: its run would go unheld"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ba_p.c $$f >/dev/null 2>$(C_OUT)/ba_p.err; \
	      test ! -f $(C_OUT)/ba_p.c || { echo "selfhost-boundassoc: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ba_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-boundassoc: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    split_*) \
	      ns=$$((ns+1)); \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-boundassoc: $$b - a split_ row the reference does not refuse"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ba_p.c $$f >/dev/null 2>$(C_OUT)/ba_p.err; \
	      test ! -f $(C_OUT)/ba_p.c || { echo "selfhost-boundassoc: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ba_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      test "$$want" != "$$rline" || { echo "selfhost-boundassoc: $$b - .expected is the reference's line, so the row is a refuse_ one"; fail=1; continue; }; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-boundassoc: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-boundassoc: $$b has no class prefix (run_, refuse_, div_, divline_ or split_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/ba_p.c $(C_OUT)/ba_p.err $(C_OUT)/ba_cc.err $(C_OUT)/ba_run.txt $(HOST_OUT)/ba_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ] || [ $$nd -lt 1 ] || [ $$nl -lt 1 ] || [ $$ns -lt 1 ]; then echo "selfhost-boundassoc: $$nr run_, $$nf refuse_, $$nd div_, $$nl divline_ and $$ns split_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-boundassoc: clean ($$nr run_ fixtures whose C is the reference's byte for byte and runs to its output - a bound its impl meets, a captureless lambda given to a method a closure with an empty env (#135); $$nf refuse_ fixtures the port refuses with the reference's line - such a lambda given to a parameter of a fn pointer among them; $$nd div_ fixtures the port runs to its output where the reference refuses - a generic impl's associated types read with its parameters bound to the instance (#417), a bound's types read in the module that writes it (#418), a module's type implementing a module's trait Iterator (#421), a closure whose call returns nothing (#255); $$nl divline_ fixtures the port refuses in its own line where the reference runs to its output - a bound naming a type the impl does not bind once both are read where they are written (#418); $$ns split_ fixtures each side refuses in its own words - an unmet bound named by the instance's type, where the reference names the impl's parameter (#417), a user's trait named like the prelude's, a lambda in an impl's method (#107))"


# ===== register #249 - the reference's bound on a generic fn instance =====
#
# A generic fn recursing with a growing type argument (`f((x, x))`) mints
# instances without end, so the reference refuses the instance whose type
# argument passes 10000 nodes, where it is minted: `monomorphization produced
# a type with more than 10000 nodes ...` at the call.  Its count reads a
# pointer's pointee, an array's element, a tuple's members and a fn pointer's
# types; any other type is one node.  The port counts the same, at every
# place it mints a fn or method instance, and its arena holds the instances up
# to the bound.  Parity: the reference's verdict is pinned in `.reference`, and
#   refuse_*  the port refuses with the reference's own line (in .expected) and
#             writes no C
#   run_*     both write C, the port's the reference's byte for byte, which
#             builds clean C89 at -O2 and runs to .expected, the reference's
#             output
#   arena_*   a recursion growing by one node a round reaches the bound only
#             after some 10000 instances: the reference hangs or runs out of
#             memory (`.reference` holds which), the port's arena fills first
#             and it ends in the line in .expected with status 1, no signal
#             and no C (#267)
.PHONY: selfhost-monolimit
MONOLIMIT_REF_SECS := 60
MONOLIMIT_FIXTURES := refuse_pair_growth refuse_mutual_growth refuse_method_growth \
                      refuse_static_method_growth refuse_triple_growth refuse_nested_pair_growth \
                      refuse_pair_of_pointers_growth refuse_two_parameters_growth \
                      refuse_tuple_of_10001_nodes refuse_pointer_tuple_of_10001_nodes \
                      run_tuple_of_10000_nodes run_pointer_tuple_of_9999_nodes \
                      run_option_tuple_of_10000_nodes run_stable_recursion \
                      refuse_vec_of_a_10000_int_tuple run_vec_of_a_9999_int_tuple \
                      refuse_array_tuple_of_10001_nodes run_array_tuple_of_9999_nodes \
                      refuse_fn_pointer_tuple_of_10001_nodes refuse_fn_pointer_with_a_result_tuple_of_10003_nodes \
                      arena_array_growth arena_pointer_growth arena_struct_application_growth \
                      arena_tuple_with_one_growing_member
selfhost-monolimit: $(EXILC_BIN)
	@$(CAPTURE) check monolimit || exit 1; \
	nr=0; nf=0; na=0; fail=0; \
	for b in $(MONOLIMIT_FIXTURES); do \
	  test -f tests/monolimit/$$b.exl || { echo "selfhost-monolimit: MISSING tests/monolimit/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/monolimit/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(MONOLIMIT_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-monolimit: $$b is not in MONOLIMIT_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(MONOLIMIT_FIXTURES); do \
	  f=tests/monolimit/$$b.exl; exp=tests/monolimit/$$b.expected; ref=tests/monolimit/$$b.reference; \
	  test -s $$exp || { echo "selfhost-monolimit: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-monolimit: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f \
	        $(C_OUT)/ml_p.c $(C_OUT)/ml_p.err $(C_OUT)/ml_run.txt $(HOST_OUT)/ml_p; \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      test "`head -1 $$ref`" = runs || { echo "selfhost-monolimit: $$b - a run_ row the reference does not run"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ml_p.c $$f >/dev/null 2>$(C_OUT)/ml_p.err \
	        || { echo "selfhost-monolimit: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ml_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/ml_p.c || { echo "selfhost-monolimit: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      test "c `md5sum < $(C_OUT)/ml_p.c | cut -c1-32`" = "`sed -n 2p $$ref`" || { echo "selfhost-monolimit: $$b - the port's C is not the reference's"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ml_p $(C_OUT)/ml_p.c $(SYS_HOST) \
	        || { echo "selfhost-monolimit: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/ml_p > $(C_OUT)/ml_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ml_run.txt $$exp || { echo "selfhost-monolimit: $$b - OUTPUT"; diff $$exp $(C_OUT)/ml_run.txt | head -4; fail=1; continue; }; \
	      tail -n +3 $$ref | cmp -s - $$exp || { echo "selfhost-monolimit: $$b - .expected is not the reference's output"; fail=1; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-monolimit: $$b - a refuse_ row the reference does not refuse"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ml_p.c $$f >/dev/null 2>$(C_OUT)/ml_p.err; \
	      test ! -f $(C_OUT)/ml_p.c || { echo "selfhost-monolimit: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ml_p.err`; want=`cat $$exp`; rline=`sed -n 2p $$ref`; \
	      test "$$want" = "$$rline" || { echo "selfhost-monolimit: $$b - .expected is not the reference's line"; fail=1; continue; }; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-monolimit: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    arena_*) \
	      na=$$((na+1)); \
	      if [ "`head -1 $$ref`" != hangs ] && ! sed -n 2p $$ref | grep -q '^internal compiler error: Out of memory'; then \
	        echo "selfhost-monolimit: $$b - an arena_ row the reference gives a verdict on: `head -2 $$ref | tr '\n' ' '`"; fail=1; continue; fi; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ml_p.c $$f >/dev/null 2>$(C_OUT)/ml_p.err; ae=$$?; \
	      test $$ae -eq 1 || { echo "selfhost-monolimit: $$b - the port's status is $$ae, not 1: a full arena is a line, not a signal"; fail=1; continue; }; \
	      test ! -f $(C_OUT)/ml_p.c || { echo "selfhost-monolimit: $$b - the port wrote C for a program whose arena filled"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ml_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-monolimit: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-monolimit: $$b has no class prefix (run_, refuse_ or arena_)"; fail=1;; \
	  esac; \
	done; \
	rm -f \
	      $(C_OUT)/ml_p.c $(C_OUT)/ml_p.err $(C_OUT)/ml_run.txt $(HOST_OUT)/ml_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ] || [ $$na -lt 1 ]; then echo "selfhost-monolimit: $$nr run_, $$nf refuse_ and $$na arena_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-monolimit: clean ($$na arena_ fixtures where the reference hangs or runs out of memory and the port ends in its arena line with status 1, $$nf refuse_ fixtures the port refuses with the reference's line - pairs, triples, nested pairs, pairs of pointers, two parameters, a mutual pair, a method, a static method, a tuple one node past 10000 with no recursion, of ints, pointers, arrays and fn pointers with and without a result, and a prelude Vec's instance; $$nr run_ fixtures at or under the bound whose C is the reference's byte for byte and runs to its output)"

# ===== register #247 - a type parameter is inferred through a rune =====
#
# A generic fn takes `T` from the rune it is given: `rune<T>` binds the rune's
# element, `rune<[T; N]>` a register file's element, whatever the rune - a
# root's, a module's, a ward field; its direction and a register file's size
# stay the argument check's, after inference.  A rune's element is a child of
# the type walk, so a skeleton whose only type parameter stands in a rune is
# known generic and never emitted (it aborted the port, called or not).  The
# reference refuses every `rune`, so both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line
#   run_*       the port writes C that builds clean at -O2 -Werror and runs to
#               .expected
#   refuse_*    the port refuses with the line in .expected and writes no C
.PHONY: selfhost-runeinfer
RUNEINFER_FIXTURES := run_element_inferred_from_a_rune \
                      run_element_inferred_from_a_readwrite_rune \
                      run_register_file_element_inferred \
                      run_element_inferred_from_a_ward_field \
                      run_element_inferred_from_a_module_rune \
                      run_whole_register_file_as_the_parameter \
                      run_generic_fn_never_called \
                      run_element_bound_by_a_value_first \
                      run_element_inferred_beside_a_fn_pointer_of_runes \
                      run_element_inferred_from_runes_in_a_tuple \
                      run_rune_of_t_named_in_the_body \
                      run_element_inferred_through_a_generic_caller \
                      run_element_inferred_by_a_generic_method \
                      run_generic_struct_of_a_rune_built_from_a_literal \
                      run_generic_struct_of_a_rune_never_built \
                      refuse_inferred_rune_widened \
                      refuse_inferred_register_file_of_another_size \
                      refuse_element_inferred_as_two_types
selfhost-runeinfer: $(EXILC_BIN)
	@$(CAPTURE) check runeinfer || exit 1; \
	nr=0; nf=0; rr=0; fail=0; \
	for b in $(RUNEINFER_FIXTURES); do \
	  test -f tests/runeinfer/$$b.exl || { echo "selfhost-runeinfer: MISSING tests/runeinfer/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/runeinfer/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(RUNEINFER_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-runeinfer: $$b is not in RUNEINFER_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(RUNEINFER_FIXTURES); do \
	  f=tests/runeinfer/$$b.exl; exp=tests/runeinfer/$$b.expected; ref=tests/runeinfer/$$b.reference; \
	  test -s $$exp || { echo "selfhost-runeinfer: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-runeinfer: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f $(C_OUT)/ri_p.c $(C_OUT)/ri_p.err $(C_OUT)/ri_run.txt $(HOST_OUT)/ri_p; \
	  rr=$$((rr+1)); \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ri_p.c $$f >/dev/null 2>$(C_OUT)/ri_p.err \
	        || { echo "selfhost-runeinfer: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/ri_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/ri_p.c || { echo "selfhost-runeinfer: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/ri_p $(C_OUT)/ri_p.c $(SYS_HOST) \
	        || { echo "selfhost-runeinfer: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/ri_p > $(C_OUT)/ri_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ri_run.txt $$exp || { echo "selfhost-runeinfer: $$b - OUTPUT"; diff $$exp $(C_OUT)/ri_run.txt | head -4; fail=1; continue; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ri_p.c $$f >/dev/null 2>$(C_OUT)/ri_p.err; \
	      test ! -f $(C_OUT)/ri_p.c || { echo "selfhost-runeinfer: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ri_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-runeinfer: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-runeinfer: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/ri_p.c $(C_OUT)/ri_p.err $(C_OUT)/ri_run.txt $(HOST_OUT)/ri_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-runeinfer: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-runeinfer: clean ($$nr run_ fixtures whose type parameter the port infers from a rune and runs to its expected output - an element, a register file's element, a ward field, a module's rune, a whole register file, runes in a tuple, a fn pointer's rune and a body's rune<T>, a generic caller passing its rune on, a generic method, a generic struct holding a rune built from a literal, a skeleton fn and a struct never used; $$nf refuse_ fixtures the argument check refuses after inference with its pinned line; the reference refuses all $$rr, each pinned)"

# ===== register #246 - a module's rune honours `pub` =====
#
# The user's decision: a root or a module's rune honours `pub` as a fn does.
# Without it the rune is its module's and its submodules', which reach it bare
# or by its path; anywhere else its path is refused with the fn's line (`rune
# 'a::x' is private to module 'a'`), the modules on the way asked first.  `pub`
# was parsed and dropped, so an owner could not keep a register to itself.  A
# rune is reached as a constant is - by the walk of register #250, a bare name
# asking the constants, a rune among them, before a fn of its name.  The
# reference refuses every `rune`, so both halves of every fixture are pinned:
#   .reference  the reference's verdict: `refuses` and its first error line
#   run_*       the port writes C that builds clean at -O2 -Werror and runs to
#               .expected
#   refuse_*    the port refuses with the line in .expected and writes no C
.PHONY: selfhost-runepub
RUNEPUB_FIXTURES := refuse_from_the_root_by_its_path refuse_from_a_sibling_module refuse_written_from_the_root \
                    refuse_register_file_from_the_root refuse_strobed_from_the_root refuse_passed_as_an_argument \
                    refuse_pub_rune_in_a_private_module refuse_standing_delegation_without_pub \
                    run_pub_rune_from_the_root run_from_a_submodule_by_its_path run_bare_in_its_module \
                    run_bare_in_a_submodule run_root_rune_without_pub \
                    run_pub_rune_of_a_child_by_a_relative_path refuse_private_rune_of_a_child_by_a_relative_path \
                    run_pub_rune_of_a_parents_child_by_a_relative_path refuse_private_rune_of_a_parents_child_by_a_relative_path \
                    run_bare_rune_of_a_parent_beats_a_nearer_fn_written \
                    run_bare_rune_file_of_a_parent_beats_a_nearer_fn_indexed \
                    run_bare_rune_of_a_parent_beats_a_nearer_fn_read
selfhost-runepub: $(EXILC_BIN)
	@$(CAPTURE) check runepub || exit 1; \
	nr=0; nf=0; rr=0; fail=0; \
	for b in $(RUNEPUB_FIXTURES); do \
	  test -f tests/runepub/$$b.exl || { echo "selfhost-runepub: MISSING tests/runepub/$$b.exl"; exit 1; }; \
	done; \
	for f in tests/runepub/*.exl; do \
	  b=`basename $$f .exl`; \
	  case " $(RUNEPUB_FIXTURES) " in *" $$b "*) ;; *) echo "selfhost-runepub: $$b is not in RUNEPUB_FIXTURES - nothing would walk it"; exit 1;; esac; \
	done; \
	for b in $(RUNEPUB_FIXTURES); do \
	  f=tests/runepub/$$b.exl; exp=tests/runepub/$$b.expected; ref=tests/runepub/$$b.reference; \
	  test -s $$exp || { echo "selfhost-runepub: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  test -s $$ref || { echo "selfhost-runepub: MISSING/EMPTY $$ref - the reference's half would go unchecked"; fail=1; continue; }; \
	  rm -f $(C_OUT)/rp_p.c $(C_OUT)/rp_p.err $(C_OUT)/rp_run.txt $(HOST_OUT)/rp_p; \
	  rr=$$((rr+1)); \
	  case "$$b" in \
	    run_*) \
	      nr=$$((nr+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/rp_p.c $$f >/dev/null 2>$(C_OUT)/rp_p.err \
	        || { echo "selfhost-runepub: $$b - the port REFUSED it: `grep -m1 'error:' $(C_OUT)/rp_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/rp_p.c || { echo "selfhost-runepub: $$b - EMPTY emitted C"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/rp_p $(C_OUT)/rp_p.c $(SYS_HOST) \
	        || { echo "selfhost-runepub: $$b - the emission is not clean C89 at -O2"; fail=1; continue; }; \
	      $(HOST_OUT)/rp_p > $(C_OUT)/rp_run.txt 2>&1; \
	      cmp -s $(C_OUT)/rp_run.txt $$exp || { echo "selfhost-runepub: $$b - OUTPUT"; diff $$exp $(C_OUT)/rp_run.txt | head -4; fail=1; continue; }; \
	      ;; \
	    refuse_*) \
	      nf=$$((nf+1)); \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/rp_p.c $$f >/dev/null 2>$(C_OUT)/rp_p.err; \
	      test ! -f $(C_OUT)/rp_p.c || { echo "selfhost-runepub: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/rp_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-runepub: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) echo "selfhost-runepub: $$b has no class prefix (run_ or refuse_)"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/rp_p.c $(C_OUT)/rp_p.err $(C_OUT)/rp_run.txt $(HOST_OUT)/rp_p; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	if [ $$nr -lt 1 ] || [ $$nf -lt 1 ]; then echo "selfhost-runepub: $$nr run_ and $$nf refuse_ fixtures - each class needs one"; exit 1; fi; \
	echo "selfhost-runepub: clean ($$nr run_ fixtures the port builds and runs to its expected output, $$nf refuse_ fixtures it refuses with its pinned line; the reference refuses all $$rr, each pinned)"

# ===== register #75 - a bare `if` as the last statement of a statement-position arm =====
#
# The arm's value is discarded, so the `if` is a statement and needs no `else`;
# the port reads it so, and the FROZEN reference refuses it - a verdict recorded
# as the reference's defect, since its own prelude builds the same shape by hand
# to avoid its check. Both sides are pinned: the reference still refuses, and
# with THIS check's words (a refusal for some other reason would leave the gate
# measuring nothing), and the port compiles, survives -Werror and RUNS the trace.
selfhost-armtail: $(EXILC_BIN)
	@$(CAPTURE) check armtail || exit 1; \
	test -f tests/armtail/arm_tail_if.exl || { echo "selfhost-armtail: MISSING tests/armtail/arm_tail_if.exl"; exit 1; }; \
	test -s tests/armtail/arm_tail_if.expected || { echo "selfhost-armtail: MISSING/EMPTY arm_tail_if.expected"; exit 1; }; \
	rm -f $(C_OUT)/armtail_oracle.err $(C_OUT)/armtail.c $(HOST_OUT)/armtail $(C_OUT)/armtail.out; \
	if $(call captured_run,tests/armtail/arm_tail_if.reference,$(C_OUT)/armtail_oracle.err); then \
	  echo "selfhost-armtail: the FROZEN reference now ACCEPTS a bare \`if\` ending a statement arm - register #75 is stale"; exit 1; fi; \
	grep -q "used as a value needs an \`else\` branch" $(C_OUT)/armtail_oracle.err \
	  || { echo "selfhost-armtail: the reference refuses for another reason: `grep -m1 error: $(C_OUT)/armtail_oracle.err`"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/armtail.c tests/armtail/arm_tail_if.exl >/dev/null 2>&1 \
	  || { echo "selfhost-armtail: the port REJECTED a bare \`if\` ending a statement arm"; exit 1; }; \
	if [ ! -s $(C_OUT)/armtail.c ]; then echo "selfhost-armtail: EMPTY emitted C (floor)"; exit 1; fi; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/armtail $(C_OUT)/armtail.c $(SYS_HOST) \
	  || { echo "selfhost-armtail: the emission is not clean C89 at -O2"; exit 1; }; \
	$(HOST_OUT)/armtail > $(C_OUT)/armtail.out 2>&1; \
	if ! diff -q tests/armtail/arm_tail_if.expected $(C_OUT)/armtail.out >/dev/null; then \
	  echo "selfhost-armtail: a bare \`if\` ending an arm went the wrong way:"; \
	  diff tests/armtail/arm_tail_if.expected $(C_OUT)/armtail.out | head -6; exit 1; fi; \
	echo "selfhost-armtail: clean (a bare if ending a statement arm - jumping, returning, or doing nothing - RUNS `tr '\n' '/' < $(C_OUT)/armtail.out | sed 's|/$$||'`; the frozen reference still refuses it for the missing else)"

# ===== a binding the loop body declares may be consumed there =====
#
# The move pass refuses a binding consumed inside a loop, because the next
# iteration would consume it again. That is true of a binding that existed before
# the loop and false of one the body declares: its `let` runs again every time.
# The port asks where the binding was declared; the FROZEN reference asks only
# whether a loop is around it, and refuses. Both sides are pinned: the reference
# still refuses with this rule's words, and the port compiles, survives -Werror
# and RUNS the trace with the allocation witness at a balance of zero - every
# consumed value was made in its own iteration and freed exactly once. The
# refusal the rule exists for stays pinned as a mutual one in `tests/move`.
selfhost-loopfresh: $(EXILC_BIN)
	@$(CAPTURE) check loopfresh || exit 1; \
	test -f tests/loopfresh/body_binding_consumed.exl || { echo "selfhost-loopfresh: MISSING tests/loopfresh/body_binding_consumed.exl"; exit 1; }; \
	test -s tests/loopfresh/body_binding_consumed.expected || { echo "selfhost-loopfresh: MISSING/EMPTY body_binding_consumed.expected"; exit 1; }; \
	rm -f $(C_OUT)/loopfresh_oracle.err $(C_OUT)/loopfresh.c $(HOST_OUT)/loopfresh $(C_OUT)/loopfresh.out; \
	if $(call captured_run,tests/loopfresh/body_binding_consumed.reference,$(C_OUT)/loopfresh_oracle.err); then \
	  echo "selfhost-loopfresh: the FROZEN reference now ACCEPTS a body-declared binding consumed in its loop - re-measure"; exit 1; fi; \
	grep -q "is consumed inside a loop body" $(C_OUT)/loopfresh_oracle.err \
	  || { echo "selfhost-loopfresh: the reference refuses for another reason: `grep -m1 error: $(C_OUT)/loopfresh_oracle.err`"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/loopfresh.c tests/loopfresh/body_binding_consumed.exl >/dev/null 2>&1 \
	  || { echo "selfhost-loopfresh: the port REJECTED a binding its own loop body declared"; exit 1; }; \
	if [ ! -s $(C_OUT)/loopfresh.c ]; then echo "selfhost-loopfresh: EMPTY emitted C (floor)"; exit 1; fi; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/loopfresh $(C_OUT)/loopfresh.c $(SYS_HOST) \
	  || { echo "selfhost-loopfresh: the emission is not clean C89 at -O2"; exit 1; }; \
	EXILE_ALLOC_WITNESS=1 $(HOST_OUT)/loopfresh > $(C_OUT)/loopfresh.out 2>&1; \
	if ! diff -q tests/loopfresh/body_binding_consumed.expected $(C_OUT)/loopfresh.out >/dev/null; then \
	  echo "selfhost-loopfresh: wrong trace or witness balance:"; \
	  diff tests/loopfresh/body_binding_consumed.expected $(C_OUT)/loopfresh.out | head -6; exit 1; fi; \
	echo "selfhost-loopfresh: clean (bindings declared in a while body, a for body, a nested block, an arm, before a continue, and freed by the body's own defer, each consumed in its iteration - RUNS `tr '\n' '/' < $(C_OUT)/loopfresh.out | sed 's|/$$||'`; the frozen reference still refuses them)"

# ===== a derive on a generic type, and `==` through a generic Eq impl =====
#
# A derive is an impl the checker writes; on a generic struct or enum it is an
# impl over the type's parameters, made for each instance the program uses. The
# FROZEN reference refuses Eq, Hash and Clone on a generic type ("not supported
# yet") and refuses `==` on an instance whose Eq comes from a generic impl it
# otherwise accepts. Both sides are pinned: each fixture is still refused by the
# reference with its recorded line (`.oracle`); each `accept_` fixture compiles
# in the port, survives -Werror at -O2 and RUNS its `.expected` output; each
# `refuse_` fixture - an instance whose field has no method to call - is refused
# by the port with the line in `.expected`, and no C is written for it. Debug on
# a generic type stays refused by both, pinned in the rejection corpus.
selfhost-derive-generic: $(EXILC_BIN)
	@$(CAPTURE) check derive-generic || exit 1; \
	na=0; nr=0; fail=0; \
	for f in tests/derivegen/*.exl; do \
	  b=`basename $$f .exl`; d=tests/derivegen; \
	  test -s $$d/$$b.oracle || { echo "selfhost-derive-generic: MISSING/EMPTY $$d/$$b.oracle"; fail=1; continue; }; \
	  test -s $$d/$$b.expected || { echo "selfhost-derive-generic: MISSING/EMPTY $$d/$$b.expected"; fail=1; continue; }; \
	  rm -f $(C_OUT)/dg_p.c $(C_OUT)/dg_p.err $(HOST_OUT)/dg $(C_OUT)/dg.out; \
	  case "$$b" in \
	    accept_*) \
	      na=`expr $$na + 1`; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/dg_p.c $$f >/dev/null 2>$(C_OUT)/dg_p.err \
	        || { echo "selfhost-derive-generic: the port REFUSED $$b: `grep -m1 error: $(C_OUT)/dg_p.err`"; fail=1; continue; }; \
	      test -s $(C_OUT)/dg_p.c || { echo "selfhost-derive-generic: EMPTY emitted C for $$b"; fail=1; continue; }; \
	      cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/dg $(C_OUT)/dg_p.c $(SYS_HOST) \
	        || { echo "selfhost-derive-generic: $$b is not clean C89 at -O2, or does not link"; fail=1; continue; }; \
	      $(HOST_OUT)/dg > $(C_OUT)/dg.out 2>&1; \
	      if ! cmp -s $$d/$$b.expected $(C_OUT)/dg.out; then \
	        echo "selfhost-derive-generic: $$b RUNS wrong:"; diff $$d/$$b.expected $(C_OUT)/dg.out | head -6; fail=1; fi ;; \
	    refuse_*) \
	      nr=`expr $$nr + 1`; \
	      if $(EXILC_BIN) --target c --c-out $(C_OUT)/dg_p.c $$f >/dev/null 2>$(C_OUT)/dg_p.err; then \
	        echo "selfhost-derive-generic: the port ACCEPTED $$b"; fail=1; continue; fi; \
	      if [ -f $(C_OUT)/dg_p.c ]; then echo "selfhost-derive-generic: the port wrote C for $$b, which it refuses"; fail=1; continue; fi; \
	      if [ "`grep -m1 error: $(C_OUT)/dg_p.err`" != "`cat $$d/$$b.expected`" ]; then \
	        echo "selfhost-derive-generic: the port refuses $$b for another reason: `grep -m1 error: $(C_OUT)/dg_p.err`"; fail=1; fi ;; \
	    *) echo "selfhost-derive-generic: $$b is neither accept_ nor refuse_"; fail=1 ;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/dg_p.c $(C_OUT)/dg_p.err $(HOST_OUT)/dg $(C_OUT)/dg.out; \
	if [ $$na -lt 1 ] || [ $$nr -lt 1 ]; then echo "selfhost-derive-generic: $$na accept / $$nr refuse fixtures - a side with none checks nothing"; exit 1; fi; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	echo "selfhost-derive-generic: clean ($$na accepted and run, $$nr refused at the instance with their own line; the frozen reference refuses all `expr $$na + $$nr` with its recorded line)"

# ===== an owner moved out on some paths of a branching construct and kept on others =====
#
# Auto-drop is static, so after a match or an `if` an owner from outside it must
# be in one state on every path that reaches the code after it. Both compilers
# hold the two branches of a statement `if` to that, where their walk sees one;
# the FROZEN reference holds nothing else to it - a match's arms (register #85),
# a value `if`, a statement `if` inside an arm or a `with` body, or inside a
# `defer` body (register #87) - accepts the split, and its program leaks the
# owner on the path that kept it, or frees it twice. The port refuses each, in
# every position the construct can take and nested. Pinned both ways: each
# `refuse_` fixture is still ACCEPTED by the reference (the defect is still there
# to diverge from) and refused by the port with its expected line; the
# reference's own programs for `refuse_let` and `refuse_branch_value_let` leak one
# block each under the witness; the controls that move the owner out on every
# path run with a balance of zero; an arm that leaves the function is not
# compared. A `defer` that moves the owner out on both branches is a consume at
# every exit: the reference counts only a defer's top-level statements and frees
# that owner again after a `return` or at the close, so its program for
# `accept_both_branches_in_defer` is pinned at four blocks freed twice, and the
# port's C for it differs.
selfhost-armsplit: $(EXILC_BIN)
	@$(CAPTURE) check armsplit || exit 1; \
	n=0; fail=0; \
	for f in tests/armsplit/refuse_*.exl; do \
	  n=$$((n+1)); b=`basename $$f .exl`; exp=tests/armsplit/$$b.expected; \
	  test -s $$exp || { echo "selfhost-armsplit: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  rm -f $(C_OUT)/as_p.err; \
	  [ "`sed -n 1p tests/armsplit/$$b.reference`" = "exit 0" ] \
	    || { echo "selfhost-armsplit: the reference now REFUSES $$b - the defect this diverges from is gone, re-measure"; fail=1; continue; }; \
	  if $(EXILC_BIN) --target c --c-out /dev/null $$f >/dev/null 2>$(C_OUT)/as_p.err; then \
	    echo "selfhost-armsplit: the port ACCEPTED $$b - an owner kept on one path would leak"; fail=1; continue; fi; \
	  if [ "`awk '/error:/{print; exit}' $(C_OUT)/as_p.err`" != "`cat $$exp`" ]; then \
	    echo "selfhost-armsplit: $$b refused with another line:"; echo "  want: `cat $$exp`"; echo "  got:  `awk '/error:/{print; exit}' $(C_OUT)/as_p.err`"; fail=1; fi; \
	done; \
	rm -f $(C_OUT)/as_p.err; \
	want=$(call tracked_present,tests/armsplit/refuse_*.exl); if [ $$n -lt $$want ]; then echo "selfhost-armsplit: walked $$n fixtures, $$want are tracked"; exit 1; fi; \
	if [ $$n -lt 16 ]; then echo "selfhost-armsplit: only $$n refusal fixtures - one per position the check reads"; exit 1; fi; \
	for r in refuse_let refuse_branch_value_let; do \
	  rm -f $(C_OUT)/as_ref.out; \
	  grep -q '^host-c ' tests/armsplit/$$r.reference \
	    || { echo "selfhost-armsplit: the reference no longer BUILDS $$r"; exit 1; }; \
	  sed -n '/alloc-balance/p' tests/armsplit/$$r.reference > $(C_OUT)/as_ref.out; \
	  grep -q '^alloc-balance 1$$' $(C_OUT)/as_ref.out \
	    || { echo "selfhost-armsplit: the reference's $$r no longer leaks one block: `tail -1 $(C_OUT)/as_ref.out`"; exit 1; }; \
	done; \
	ctls=""; \
	for c in accept_every_arm accept_both_branches accept_diverging_branch accept_both_branches_in_defer; do \
	  test -s tests/armsplit/$$c.expected || { echo "selfhost-armsplit: MISSING/EMPTY tests/armsplit/$$c.expected"; exit 1; }; \
	  rm -f $(C_OUT)/as_ctl.c $(HOST_OUT)/as_ctl $(C_OUT)/as_ctl.out; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/as_ctl.c tests/armsplit/$$c.exl >/dev/null 2>&1 \
	    || { echo "selfhost-armsplit: the port REJECTED the control $$c"; exit 1; }; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/as_ctl $(C_OUT)/as_ctl.c $(SYS_HOST) \
	    || { echo "selfhost-armsplit: the control $$c's emission is not clean C89 at -O2"; exit 1; }; \
	  EXILE_ALLOC_WITNESS=1 $(HOST_OUT)/as_ctl > $(C_OUT)/as_ctl.out 2>&1; \
	  diff -q tests/armsplit/$$c.expected $(C_OUT)/as_ctl.out >/dev/null \
	    || { echo "selfhost-armsplit: the control $$c ran differently:"; diff tests/armsplit/$$c.expected $(C_OUT)/as_ctl.out | head -4; exit 1; }; \
	  ctls="$$ctls $$c=`tr '\n' '/' < $(C_OUT)/as_ctl.out | sed 's|/$$||'`"; \
	done; \
	$(EXILC_BIN) --target c --c-out /dev/null tests/armsplit/accept_diverging_arm.exl >/dev/null 2>&1 \
	  || { echo "selfhost-armsplit: the port REJECTED an arm that leaves the function - it reaches no code after the match"; exit 1; }; \
	rm -f $(C_OUT)/as_ref.out $(C_OUT)/as_dport.c; \
	grep -q '^host-c ' tests/armsplit/accept_both_branches_in_defer.reference \
	  || { echo "selfhost-armsplit: the reference no longer BUILDS accept_both_branches_in_defer"; exit 1; }; \
	sed -n '/alloc-balance/p' tests/armsplit/accept_both_branches_in_defer.reference > $(C_OUT)/as_ref.out; \
	grep -qx 'alloc-balance -4' $(C_OUT)/as_ref.out \
	  || { echo "selfhost-armsplit: the reference's accept_both_branches_in_defer no longer frees four blocks twice: `tail -1 $(C_OUT)/as_ref.out`"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/as_dport.c tests/armsplit/accept_both_branches_in_defer.exl >/dev/null 2>&1 \
	  || { echo "selfhost-armsplit: the port REJECTED accept_both_branches_in_defer"; exit 1; }; \
	if [ "host-c `md5sum < $(C_OUT)/as_dport.c | cut -c1-32`" = "`grep '^host-c ' tests/armsplit/accept_both_branches_in_defer.reference`" ]; then \
	  echo "selfhost-armsplit: the port's C for accept_both_branches_in_defer is the reference's - the owner a defer consumed is released again"; exit 1; fi; \
	rm -f $(C_OUT)/as_dport.c; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	echo "selfhost-armsplit: clean ($$n splits refused by the port and accepted by the reference, whose refuse_let and refuse_branch_value_let leak one block each; the every-path controls RUN$$ctls; a diverging arm is not compared; the reference frees accept_both_branches_in_defer's four owners twice and the port's C differs)"

# ===== every path out of a loop, and back to its head =====
#
# A loop ends at its condition or at a `break`, and goes round again from its
# body's end or from a `continue`. Auto-drop is static, so each of those paths
# must leave an owner from outside the loop in the state the loop found it in.
# The FROZEN reference holds only the body's end, and only against a consume
# (register #133): a consume before a jump, in a defer the jump runs, or in the
# condition, and an owner given a new value on the way round, all compile there
# and free the owner twice or leak it. The port refuses each, at the jump or at
# the loop's condition, wherever the jump stands - an arm, a `with` body, a
# `let ... else`, a loop nested in an expression or a defer body. Pinned both
# ways: each `refuse_` fixture is refused by the port with its expected line, and
# accepted by the reference - or refused by it, on ground only the port compiles,
# as its captured `.reference` says (its line, or its C's md5 and its balance); the
# reference's programs for `refuse_break` and `refuse_rebind_round` are pinned
# under the witness at one block freed twice and four leaked; the controls,
# whose jumps leave every owner as the loop found it, are accepted by both with
# the reference's C byte for byte and run with a balance of zero.
#
# A `break` or `continue` that leaves a `defer` body is refused at the jump
# (register #140): the body runs at every exit of its block, and the reference
# runs such a jump at the body's end, out of the loop, where a `return` was
# leaving the function.  A loop wholly inside the defer body keeps its jumps.
#
# The `break` paths of a `loop` are held to the function's return too (register
# #153): a `loop` left by a `break` in a match arm, a `with` body or a value's
# block, ending a function that returns a value, falls off the function's end.
# The reference's always-returns check reads statements only and accepts it; the
# port refuses it with the every-path line (the `refuse_fall_off_*` fixtures),
# and `accept_while_true_jumps` keeps the `loop`s only a `return` leaves.
.PHONY: selfhost-loopexit
selfhost-loopexit: $(EXILC_BIN)
	@$(CAPTURE) check loopexit || exit 1; \
	n=0; na=0; nr=0; fail=0; \
	for f in tests/loopexit/refuse_*.exl; do \
	  n=$$((n+1)); b=`basename $$f .exl`; exp=tests/loopexit/$$b.expected; ref=tests/loopexit/$$b.reference; \
	  test -s $$exp || { echo "selfhost-loopexit: MISSING/EMPTY $$exp"; fail=1; continue; }; \
	  rm -f $(C_OUT)/lx_p.err; \
	  case "`head -1 $$ref`" in refuses) nr=$$((nr+1));; accepts) na=$$((na+1));; \
	    *) echo "selfhost-loopexit: $$b - its capture is neither the reference's refusal nor its acceptance"; fail=1; continue;; esac; \
	  if $(EXILC_BIN) --target c --c-out /dev/null $$f >/dev/null 2>$(C_OUT)/lx_p.err; then \
	    echo "selfhost-loopexit: the port ACCEPTED $$b - a path out of the loop goes unchecked"; fail=1; continue; fi; \
	  if [ "`awk '/error:/{print; exit}' $(C_OUT)/lx_p.err`" != "`cat $$exp`" ]; then \
	    echo "selfhost-loopexit: $$b refused with another line:"; echo "  want: `cat $$exp`"; echo "  got:  `awk '/error:/{print; exit}' $(C_OUT)/lx_p.err`"; fail=1; fi; \
	done; \
	rm -f $(C_OUT)/lx_p.err; \
	want=$(call tracked_present,tests/loopexit/refuse_*.exl); if [ $$n -lt $$want ]; then echo "selfhost-loopexit: walked $$n fixtures, $$want are tracked"; exit 1; fi; \
	if [ $$n -lt 35 ]; then echo "selfhost-loopexit: only $$n refusal fixtures - one per path and position the check reads"; exit 1; fi; \
	for w in refuse_break:-1 refuse_rebind_round:4; do \
	  r=$${w%%:*}; bal=$${w#*:}; \
	  grep -qx "alloc-balance $$bal" tests/loopexit/$$r.reference \
	    || { echo "selfhost-loopexit: the reference's $$r no longer ends at balance $$bal: `sed -n 3p tests/loopexit/$$r.reference`"; exit 1; }; \
	done; \
	ctls=""; \
	for c in accept_jump_keeps_owner accept_jump_agrees accept_loops_in_expressions accept_while_true_jumps; do \
	  test -s tests/loopexit/$$c.expected || { echo "selfhost-loopexit: MISSING/EMPTY tests/loopexit/$$c.expected"; exit 1; }; \
	  rm -f $(C_OUT)/lx_ctl.c $(HOST_OUT)/lx_ctl $(C_OUT)/lx_ctl.out; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/lx_ctl.c tests/loopexit/$$c.exl >/dev/null 2>&1 \
	    || { echo "selfhost-loopexit: the port REJECTED the control $$c"; exit 1; }; \
	  test "`head -1 tests/loopexit/$$c.reference`" = accepts \
	    || { echo "selfhost-loopexit: the reference REJECTED the control $$c"; exit 1; }; \
	  test "c `md5sum < $(C_OUT)/lx_ctl.c | cut -c1-32`" = "`sed -n 2p tests/loopexit/$$c.reference`" \
	    || { echo "selfhost-loopexit: the control $$c's C differs from the reference's"; exit 1; }; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/lx_ctl $(C_OUT)/lx_ctl.c $(SYS_HOST) \
	    || { echo "selfhost-loopexit: the control $$c's emission is not clean C89 at -O2"; exit 1; }; \
	  EXILE_ALLOC_WITNESS=1 $(HOST_OUT)/lx_ctl > $(C_OUT)/lx_ctl.out 2>&1; \
	  diff -q tests/loopexit/$$c.expected $(C_OUT)/lx_ctl.out >/dev/null \
	    || { echo "selfhost-loopexit: the control $$c ran differently:"; diff tests/loopexit/$$c.expected $(C_OUT)/lx_ctl.out | head -4; exit 1; }; \
	  ctls="$$ctls $$c"; \
	done; \
	rm -f $(C_OUT)/lx_ctl.c; \
	if [ $$fail -ne 0 ]; then exit 1; fi; \
	echo "selfhost-loopexit: clean ($$n paths out of a loop refused by the port - $$na accepted by the reference, $$nr refused by it with its own line; the reference's refuse_break frees a block twice and refuse_rebind_round leaks four; the controls$$ctls accepted by both with the reference's C and RUN at balance 0)"

# ===== the tutorial's capability emission, pinned =====
#
# Section 22 shows the C that `rune`, `ward`, `sigil` and `seal` lower to. Shown
# C rots: the compiler moves, the prose does not, and a reader who trusts a
# fragment that no longer emits has been told something false by an artifact
# that looks authoritative.
#
# So each fragment is compiled from a checked-in program, and the gate asserts
# THREE things, of which the third is the one that pins the DOCUMENT rather than
# the fixture: the program still compiles, its emission still equals the golden,
# and every golden line still appears VERBATIM in the tutorial. Drop the third
# and the golden could track the compiler while the prose quietly drifts away
# from it.
#
# Compiled with the PORT. The frozen reference cannot parse the capability model
# at all - it only reserves the words - so no oracle-driven machinery takes part
# here, and that is why these programs live under tests/ rather than examples/,
# which is built by the reference end to end.
.PHONY: docs-capability-golden
docs-capability-golden: $(EXILC_BIN)
	@sig=""; \
	for f in cap_rune cap_ward; do \
	  test -f tests/docs/$$f.exl || { echo "docs-capability-golden: MISSING tests/docs/$$f.exl"; exit 1; }; \
	  test -s tests/docs/$$f.golden || { echo "docs-capability-golden: MISSING/EMPTY tests/docs/$$f.golden"; exit 1; }; \
	done; \
	test -s docs/exile-by-example.md || { echo "docs-capability-golden: MISSING/EMPTY docs/exile-by-example.md"; exit 1; }; \
	for e in tests/sigil/equality/gated.exl tests/sigil/equality/ungated.exl tests/seal/exits.exl; do \
	  test -f $$e || { echo "docs-capability-golden: MISSING $$e"; exit 1; }; \
	done; \
	rm -f $(C_OUT)/doc_cap_rune.c $(C_OUT)/doc_cap_ward.c $(C_OUT)/doc_gated.c $(C_OUT)/doc_ungated.c $(C_OUT)/doc_seal.c; \
	for f in cap_rune cap_ward; do \
	  w=`$(EXILC_BIN) --target c --c-out $(C_OUT)/doc_$$f.c tests/docs/$$f.exl 2>&1 >/dev/null`; \
	  test -s $(C_OUT)/doc_$$f.c || { echo "docs-capability-golden: the port emitted nothing for tests/docs/$$f.exl"; exit 1; }; \
	  if [ -n "$$w" ]; then \
	    echo "docs-capability-golden: tests/docs/$$f.exl is not warning-clean, and a tutorial snippet has to be:"; \
	    echo "$$w" | head -4; exit 1; fi; \
	done; \
	grep -E '^volatile' $(C_OUT)/doc_cap_rune.c > $(C_OUT)/doc_cap_rune.emit; \
	sed -e 's/^[[:space:]]*//' $(C_OUT)/doc_cap_ward.c | grep -E '^\*\(\(volatile' > $(C_OUT)/doc_cap_ward.emit; \
	for f in cap_rune cap_ward; do \
	  if ! diff -q tests/docs/$$f.golden $(C_OUT)/doc_$$f.emit >/dev/null; then \
	    echo "docs-capability-golden: the emission for $$f moved away from its golden:"; \
	    diff tests/docs/$$f.golden $(C_OUT)/doc_$$f.emit | head -8; exit 1; fi; \
	  n=0; \
	  while IFS= read -r line; do \
	    grep -Fq "$$line" docs/exile-by-example.md || { \
	      echo "docs-capability-golden: the tutorial no longer shows a line the compiler emits:"; \
	      echo "  $$line"; exit 1; }; \
	    n=`expr $$n + 1`; \
	  done < tests/docs/$$f.golden; \
	  sig="$$sig $$f=$$n-lines-pinned-in-prose"; \
	done; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/doc_gated.c tests/sigil/equality/gated.exl >/dev/null 2>&1; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/doc_ungated.c tests/sigil/equality/ungated.exl >/dev/null 2>&1; \
	test -s $(C_OUT)/doc_gated.c || { echo "docs-capability-golden: EMPTY gated emission (floor)"; exit 1; }; \
	if ! cmp -s $(C_OUT)/doc_gated.c $(C_OUT)/doc_ungated.c; then \
	  echo "docs-capability-golden: the tutorial says a claim costs nothing, and the two emissions now differ:"; \
	  diff $(C_OUT)/doc_gated.c $(C_OUT)/doc_ungated.c | head -6; exit 1; fi; \
	sig="$$sig sigil=gated==ungated"; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/doc_seal.c tests/seal/exits.exl >/dev/null 2>&1; \
	test -s $(C_OUT)/doc_seal.c || { echo "docs-capability-golden: EMPTY seal emission (floor)"; exit 1; }; \
	for line in '__seal0 = sys_seal_enter();' 'sys_seal_exit(__seal0);'; do \
	  grep -Fq "$$line" $(C_OUT)/doc_seal.c || { echo "docs-capability-golden: the seam shape the tutorial shows is not what a seal emits: $$line"; exit 1; }; \
	  grep -Fq "$$line" docs/exile-by-example.md || { echo "docs-capability-golden: the tutorial stopped showing the seam line: $$line"; exit 1; }; \
	done; \
	sig="$$sig seal=seam-pair-in-both"; \
	echo "docs-capability-golden: clean -$$sig"

# ===== every program of the tutorial compiles and runs =====
#
# docs/exile-by-example.md marks each ```rust block with an HTML comment the
# page does not show: a whole program run against the answer written beside it,
# a program shown because it is refused, a piece of a program completed by a
# harness in tests/tutorial/, a program that runs on no host and is compiled to
# C. tools/tutorial/check.py says the forms. A block with no marker is red, so a
# new block cannot go unchecked. The work directory is removed first; the run's
# C is clean C89 at -O2, a program's compiler warnings are the ones its marker
# declares, and every link to `#anchor` names a heading of the document.
#
# docs-tutorial-control is the floor: twenty-three changes to a copy of the
# document and its harnesses - an answer line, a refused program, a refusal that
# compiles, a marker gone, an answer emptied, a harness gone, an exit code, a
# warning, stale artefacts under a mute compiler, a part, a byte of C, a line of
# C, an option, a `-->`, an orphan harness and C file, a document with no
# program, an empty one, a block with no language, one in another, an output
# block with none, a link to an anchor no heading has, and an empty
# $EXILE_RUNTIME, under which the driver finds no runtime - each red for its
# own reason. Every block opens with ```rust, ```c, ```sh or ```text. A `run`
# program is built by `exilc --target host`, as the reader builds it.
TUTORIAL_ARGS = --doc docs/exile-by-example.md --harness tests/tutorial --exilc $(EXILC_BIN) \
                --cc $(CC) --cflags "$(CC_QUIET)"
.PHONY: docs-tutorial docs-tutorial-control
docs-tutorial: $(EXILC_BIN)
	@python3 -I tools/tutorial/check.py $(TUTORIAL_ARGS) --out $(OUT)/tutorial

docs-tutorial-control: $(EXILC_BIN)
	@python3 -I tools/tutorial/control.py $(TUTORIAL_ARGS) --out $(OUT)/tutorial-control

# ===== the port compiles every file in its own tree =====
#
# `src/main.exl` was the one file the port could not build while the reference
# could - the single hole in the self-host claim, and one nothing measured. It
# is a consumer gate rather than a fixture on purpose: a reduced probe pins the
# mechanism that was found, and this pins the thing a user would actually notice.
#
# The port must accept the file, write C for it, and that C must compile.
.PHONY: selfhost-own-tree
selfhost-own-tree: $(EXILC_BIN)
	@test -f src/main.exl || { echo "selfhost-own-tree: MISSING src/main.exl - re-aim the gate at whatever replaced it"; exit 1; }; \
	rm -f $(C_OUT)/own_p.c; \
	if ! $(EXILC_BIN) --target c --c-out $(C_OUT)/own_p.c src/main.exl >/dev/null 2>$(C_OUT)/own_p.err; then \
	  echo "selfhost-own-tree: the PORT cannot compile a file in its own source tree:"; \
	  head -3 $(C_OUT)/own_p.err; exit 1; fi; \
	test -s $(C_OUT)/own_p.c || { echo "selfhost-own-tree: EMPTY port emission (floor)"; exit 1; }; \
	cc -ansi -pedantic -Wall $(CC_QUIET) -Werror -I src -c -o /dev/null $(C_OUT)/own_p.c \
	  || { echo "selfhost-own-tree: the port's C for src/main.exl is not clean C89"; exit 1; }; \
	echo "selfhost-own-tree: clean (the port compiles src/main.exl to `wc -l < $(C_OUT)/own_p.c` lines of clean C89)"

# ===== the two prelude-struct lists must name the same set =====
#
# `prelude_struct_index` seeds the emission with the prelude's struct names;
# `is_builtin_struct` answers "is this name a struct" during name resolution.
# They are two hand-written lists of one set, and they drifted: `Range` and
# `RangeInclusive` were seeded but not recognised, so a user ENUM of either name
# won a lookup the prelude's struct should have won - and both compilers still
# compiled the program, which is the face a user meets rather than reports.
#
# Pinned as SETS, not as text: order differs by design (the seed is ordered, the
# predicate is not), so comparing the sorted names is the property and comparing
# the lines would be the shape.
.PHONY: selfhost-prelude-struct-lists
selfhost-prelude-struct-lists:
	@test -f src/typecheck.exl || { echo "selfhost-prelude-struct-lists: MISSING src/typecheck.exl"; exit 1; }; \
	seed=`sed -n '/^fn prelude_struct_index(/,/^}/p' src/typecheck.exl | grep -o 'push_seed_struct(a, skip, &sigs, "[A-Za-z]*"' | sed 's/.*"\([A-Za-z]*\)"/\1/' | sort -u`; \
	pred=`sed -n '/^fn is_builtin_struct(/,/^}/p' src/typecheck.exl | grep -o 'str::eq(name, "[A-Za-z]*")' | sed -e 's/^str::eq(name, "//' -e 's/")$$//' | sort -u`; \
	if [ -z "$$seed" ]; then echo "selfhost-prelude-struct-lists: read NO names from the seed - the shape moved, re-aim the gate"; exit 1; fi; \
	if [ -z "$$pred" ]; then echo "selfhost-prelude-struct-lists: read NO names from the predicate - the shape moved, re-aim the gate"; exit 1; fi; \
	tps=`sed -n '/^fn prelude_struct_tps(/,/^}/p' src/typecheck.exl | grep -o 'push_prelude_stp(a, "[A-Za-z]*"' | sed 's/.*"\([A-Za-z]*\)"/\1/' | sort -u`; \
	if [ -z "$$tps" ]; then echo "selfhost-prelude-struct-lists: read NO names from the tparam table - the shape moved, re-aim the gate"; exit 1; fi; \
	missing=`comm -23 <(echo "$$seed") <(echo "$$pred")`; \
	if [ -n "$$missing" ]; then \
	  echo "selfhost-prelude-struct-lists: seeded as structs but not recognised as ones -"; \
	  echo "  a user enum of these names would win a lookup the prelude's struct should win:"; \
	  echo "$$missing" | sed 's/^/    /'; exit 1; fi; \
	notps=`comm -23 <(echo "$$pred") <(echo "$$tps")`; \
	if [ -n "$$notps" ]; then \
	  echo "selfhost-prelude-struct-lists: recognised as structs but carrying no parameter count -"; \
	  echo "  the arity check abstains on these, so a wrong application compiles:"; \
	  echo "$$notps" | sed 's/^/    /'; exit 1; fi; \
	echo "selfhost-prelude-struct-lists: clean (`echo "$$seed" | wc -l` seeded, `echo "$$pred" | wc -l` recognised, `echo "$$tps" | wc -l` with a parameter count - the three lists agree)"

# ===== the copper: the first observable that is not a store =====
#
# Every NDK round so far proved itself with stores at addresses. The copper's list
# is DATA the chip interprets - MOVE pairs, WAIT pairs, an end marker - so this
# gate checks the WORDS a program built, on a host, with none of the silicon that
# would execute them. That is a different kind of evidence and the pattern the
# disk round will reuse.
#
# It also carries two witnesses the round was sent to produce, and they are
# fixtures rather than sentences:
#   - the forced seal around DMACON, which a handler would be made to write twice;
#   - the PARKED CONTRACT for limit P5d, accepted today and wrong on hardware.
.PHONY: selfhost-copper
selfhost-copper: $(EXILC_BIN)
	@for f in tests/kernel/copper_list.exl tests/kernel/copper_list.expected \
	          tests/kernel/copper_list_stub.c tests/kernel/copper_p5d_closed.exl \
	          tests/kernel/copper_p5d_closed.expected; do \
	  test -s $$f || { echo "selfhost-copper: MISSING/EMPTY $$f"; exit 1; }; \
	done; \
	rm -rf $(C_OUT)/cop; mkdir -p $(C_OUT)/cop; \
	$(EXILC_BIN) --target host --link $(SYS_HOST) --link tests/kernel/copper_list_stub.c \
	   -o $(HOST_OUT)/cop_list tests/kernel/copper_list.exl >/dev/null 2>&1 \
	  || { echo "selfhost-copper: the driver does not build"; exit 1; }; \
	$(HOST_OUT)/cop_list > $(C_OUT)/cop/list.out 2>&1; \
	diff -q tests/kernel/copper_list.expected $(C_OUT)/cop/list.out >/dev/null \
	  || { echo "selfhost-copper: the LIST changed - a word the chip would interpret is different:"; \
	       diff tests/kernel/copper_list.expected $(C_OUT)/cop/list.out | head -8; exit 1; }; \
	grep -q '^11265$$' tests/kernel/copper_list.expected \
	  || { echo "selfhost-copper: the expected list no longer contains a WAIT word (0x2C01) - the encoding stopped being checked"; exit 1; }; \
	grep -q '^65535$$' tests/kernel/copper_list.expected \
	  || { echo "selfhost-copper: the expected list has no END marker (0xFFFF)"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/cop/list.c tests/kernel/copper_list.exl >/dev/null 2>&1; \
	grep -q 'CHIPREGS + 150UL' $(C_OUT)/cop/list.c \
	  || { echo "selfhost-copper: the driver no longer writes DMACON (offset 150) - the witness is gone, because the forced seal only exists where a GROUPED register is touched"; exit 1; }; \
	grep -q 'sys_seal_enter' $(C_OUT)/cop/list.c \
	  || { echo "selfhost-copper: no region in the emission at all"; exit 1; }; \
	grep -q 'CHIPREGS + 128UL' $(C_OUT)/cop/list.c \
	  || { echo "selfhost-copper: COP1LC (offset 128) is not written - the chip is never pointed at the list"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/cop/list.c -o $(C_OUT)/cop/list.o \
	  || { echo "selfhost-copper: the driver's C is not clean C89 at -O2"; exit 1; }; \
	if $(EXILC_BIN) --target c --c-out $(C_OUT)/cop/p5d.c tests/kernel/copper_p5d_closed.exl >/dev/null 2>$(C_OUT)/cop/p5d.err; then \
	  echo "selfhost-copper: the P5d shape was ACCEPTED - a local's address reached a hardware register again, so the lifetime contract has come back open"; exit 1; fi; \
	p5dgot=`grep -m1 'error:' $(C_OUT)/cop/p5d.err | sed 's/.*error: //'`; \
	test -n "$$p5dgot" || { echo "selfhost-copper: the P5d shape was refused with NO diagnostic - a silent rejection teaches the reader nothing"; exit 1; }; \
	test "$$p5dgot" = "`cat tests/kernel/copper_p5d_closed.expected`" \
	  || { echo "selfhost-copper: P5d WORDING"; echo "  want: `cat tests/kernel/copper_p5d_closed.expected`"; echo "  got:  $$p5dgot"; exit 1; }; \
	grep -q ':22:' $(C_OUT)/cop/p5d.err \
	  || { echo "selfhost-copper: the P5d refusal did not land INSIDE install() - the point of the closure is that the mark travels with the type, so the callee refuses an address the caller handed it"; exit 1; }; \
	echo "selfhost-copper: clean (the list is checked WORD BY WORD as data the chip interprets, the DMACON write is forced to seal, and the P5d shape is now REFUSED one frame below the local that made it - the parked contract paid)"

# ===== selfhost-tier: the warning class the harness could never see ============
#
# Until this class was ported, no gate compared WARNINGS at all - so a whole lint
# category could be absent and every gate stay green.  It could not even fire: the
# comparison ran without `--profile`, both sides defaulted to Full, and nothing
# exceeds Full.  This gate runs where the class is reachable and proves the gating
# itself with a control at Full, where the answer must be zero.
#
# It asserts three different things, because the class does three different things:
# it must SPEAK about a generic the program declared, and it must stay SILENT about
# one the prelude declared.
#
# An arm asserting the CORPUS is clean under the amiga profile is deliberately
# absent: half the catalogue's remaining warnings name generic impl METHODS, and
# `@tier` cannot decorate one - the parser refuses `@` inside an impl block. Until
# an author has a way to say "this cost is accepted" about a method, that arm would
# be a gate born red, which is not a gate.
.PHONY: selfhost-tier
selfhost-tier: $(EXILC_BIN)
	@$(CAPTURE) check tier tier-examples || exit 1; \
	for f in tests/lint/tier_user.exl tests/lint/tier_prelude.exl tests/lint/tier_exceptions.txt; do \
	  test -s $$f || { echo "selfhost-tier: MISSING/EMPTY $$f"; exit 1; }; \
	done; \
	rm -rf $(C_OUT)/tier; mkdir -p $(C_OUT)/tier; \
	$(EXILC_BIN) --target c --profile standard --c-out /dev/null tests/lint/tier_user.exl 2>$(C_OUT)/tier/u.p >/dev/null || true; \
	grep 'is tier=' tests/lint/tier_user.tier | sort > $(C_OUT)/tier/u.os || true; \
	grep 'is tier=' $(C_OUT)/tier/u.p | sort > $(C_OUT)/tier/u.ps || true; \
	test -s $(C_OUT)/tier/u.os \
	  || { echo "selfhost-tier: the REFERENCE says nothing about a user generic under --profile=standard - the class is unreachable here and nothing below proves anything"; exit 1; }; \
	test -s $(C_OUT)/tier/u.ps \
	  || { echo "selfhost-tier: the PORT says nothing about a user generic - the class is absent, not matching"; exit 1; }; \
	diff -q $(C_OUT)/tier/u.os $(C_OUT)/tier/u.ps >/dev/null \
	  || { echo "selfhost-tier: the two warning sets differ on a generic the program DECLARED, where the port must say exactly what the reference says:"; \
	       diff $(C_OUT)/tier/u.os $(C_OUT)/tier/u.ps | head -6; exit 1; }; \
	$(EXILC_BIN) --target c --profile standard --c-out /dev/null tests/lint/tier_prelude.exl 2>$(C_OUT)/tier/pre.p >/dev/null || true; \
	test `grep -c 'is tier=' tests/lint/tier_prelude.tier` -ge 1 \
	  || { echo "selfhost-tier: the reference no longer warns about a PRELUDE generic - the divergence this gate records has nothing left to diverge from"; exit 1; }; \
	test `grep -c 'is tier=' $(C_OUT)/tier/pre.p` -eq 0 \
	  || { echo "selfhost-tier: the port warned about a generic the PRELUDE declares - the registered rule says it does not, because the reader cannot refactor or annotate what they did not write"; exit 1; }; \
	test "`sed -n 's/^instances //p' tests/lint/tier_prelude.tier`" -ge 1 \
	  || { echo "selfhost-tier: the reference's emission for the prelude fixture has NO instance in it, so this fixture proves nothing about silence over a REAL body copy - it has drifted into the other case"; exit 1; }; \
	rows=0; \
	while IFS=: read -r ex fn; do \
	  case "$$ex" in ''|'#'*) continue;; esac; \
	  rows=`expr $$rows + 1`; \
	  test -f examples/$$ex.exl || { echo "selfhost-tier: exception names examples/$$ex.exl, which does not exist"; exit 1; }; \
	  if $(call capture_dropped,tests/golden/tier/capture.keys,$$ex); then \
	    echo "selfhost-tier: the capture of $$ex was dropped after the tag, so the row for '$$fn' has nothing to be checked against - remove the row"; exit 1; fi; \
	  cap=tests/golden/tier/$$ex.reference; grep -q "^instance $$fn " $$cap || { if [ -f $(AFTER_TAG) ]; \
	    then echo "selfhost-tier: $$cap has no row for '$$fn' - a row added after the tag has no reference to answer it; remove it"; \
	    else echo "selfhost-tier: $$cap has no row for '$$fn' - the capture was made before the row, write it again"; fi; exit 1; }; \
	  grep -qx "warned $$fn" $$cap \
	    || { echo "selfhost-tier: the reference no longer warns about '$$fn' in $$ex - the exception is stale and must be removed, not carried"; exit 1; }; \
	  if ! grep -qx "instance $$fn 0" $$cap; then \
	    echo "selfhost-tier: the reference's emission for $$ex NOW CONTAINS an instance of '$$fn' - it is a real body copy after all, so that row is no longer a record of a false positive and the register entry has expired"; exit 1; fi; \
	done < tests/lint/tier_exceptions.txt; \
	test $$rows -ge 1 || { echo "selfhost-tier: the false-positive table is empty - if there is nothing left to record, delete the entry rather than the evidence"; exit 1; }; \
	$(EXILC_BIN) --target c --profile full --c-out /dev/null tests/lint/tier_user.exl 2>$(C_OUT)/tier/full.err >/dev/null || true; \
	test `grep -c 'is tier=' $(C_OUT)/tier/full.err` -eq 0 \
	  || { echo "selfhost-tier: the class fires under --profile=full, where nothing can exceed the profile - it is not gated by the profile at all"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/tier/d.c examples/vec.exl 2>/dev/null | grep -q 'profile=full' \
	  || { echo "selfhost-tier: target=c no longer defaults to profile=full"; exit 1; }; \
	$(EXILC_BIN) --target c --profile standard --c-out $(C_OUT)/tier/d.c examples/vec.exl 2>/dev/null | grep -q 'profile=standard' \
	  || { echo "selfhost-tier: --profile is parsed but not reported, so the line cannot be trusted to say what ran"; exit 1; }; \
	echo "selfhost-tier: clean (`wc -l < $(C_OUT)/tier/u.ps` warnings on a user generic, line-equal to the reference; silence on a prelude generic whose body copy is REAL and present in the reference's emission; $$rows false positive(s) still proved false by the reference's own emission; and zero under --profile=full, so the class is profile-gated rather than dead)"

# ===== verify-emu: the chipset machine, and the first behaviour in this repo ====
#
# Every other gate here asserts EMISSION - the store is at this offset, the C is
# clean, the link closes. This one asserts BEHAVIOUR: a freestanding binary is
# executed as 68000 code against a custom-register window, and what it prints has
# to match what the same program prints on the host, byte for byte.
#
# The order is deliberate and is the reason the gate is trustworthy at all. The
# NEGATIVE CONTROLS RUN FIRST. A verification tool that is gentler than the
# machine it stands in for is worse than none: an emulator that maps all of memory
# lets a wild pointer read zeroes and finish green, and one that shrugs at an
# opcode turns a miscompilation into a pass. So before any witness is believed,
# the machine is fed one of each and must stop hard on both - and the exit codes
# are checked, not just the text, because a message-shaped filter cannot see a
# tool that dies for its own reasons.
EMU_BUILD := $(OUT)/emu
EMU_MUS   := tools/emu/musashi
EMU_DEFS  := -DM68K_INSTRUCTION_HOOK=2 -DM68K_INSTRUCTION_CALLBACK\(pc\)=emu_instr_hook\(pc\) \
             -DM68K_EMULATE_ADDRESS_ERROR=1 -DM68K_ILLG_HAS_CALLBACK=1 \
             -DM68K_EMULATE_INT_ACK=1

.PHONY: verify-emu
verify-emu: $(EXILC_BIN)
	@if [ ! -x $(AMIGA_GCC) ]; then echo "verify-emu: amiga-gcc missing - run 'make toolchain' first"; exit 1; fi; \
	for f in tools/emu/emu.c tools/emu/emuhooks.h tools/emu/VENDOR.md \
	         tools/emu/probe_illegal.c tools/emu/probe_wild.c \
	         $(EMU_MUS)/m68kmake.c $(EMU_MUS)/m68k_in.c $(EMU_MUS)/m68kcpu.c \
	         $(EMU_MUS)/softfloat/softfloat.c \
	         tests/kernel/isr_vertb.exl tests/kernel/isr_vertb_stub.c tests/kernel/isr_vertb.expected \
	         tests/kernel/bare_seam.exl tests/kernel/bare_seam_stub.c tests/kernel/bare_seam.expected \
	         tests/kernel/dmacon_setclr.exl tests/kernel/dmacon_setclr.expected \
	         tests/kernel/copper_run.exl tests/kernel/copper_run.expected \
	         tests/kernel/copper_off.exl tests/kernel/copper_off.expected \
	         tests/kernel/copper_run_stub.c \
	         tests/kernel/isr_run.exl tests/kernel/isr_run.expected \
	         tests/kernel/isr_off.exl tests/kernel/isr_off.expected \
	         tests/kernel/isr_run_stub.c \
	         tests/kernel/isr_nointena.exl tests/kernel/isr_nointena.expected \
	         tests/kernel/isr_noack.exl \
	         $(BARE_SEAM) runtime/freestanding.c; do \
	  test -s $$f || { echo "verify-emu: MISSING/EMPTY $$f"; exit 1; }; \
	done; \
	grep -q 'LICENSING & COPYRIGHT' $(EMU_MUS)/m68kcpu.h \
	  || { echo "verify-emu: the vendored core has lost its licence header - upstream ships no LICENSE file, so the notice in the sources IS the licence"; exit 1; }; \
	grep -q 'M68K_ILLG_HAS_CALLBACK      M68K_OPT_OFF' $(EMU_MUS)/m68kconf.h \
	  || { echo "verify-emu: the vendored config has been EDITED - every option this machine needs is guarded by #ifndef and is set on the compiler line, so the core's own tree stays byte-identical to upstream and a version bump is a copy rather than a merge"; exit 1; }; \
	rm -rf $(EMU_BUILD); mkdir -p $(EMU_BUILD); \
	cc -O2 -o $(EMU_BUILD)/m68kmake $(EMU_MUS)/m68kmake.c 2>/dev/null \
	  || { echo "verify-emu: the core's opcode generator does not build"; exit 1; }; \
	cp $(EMU_MUS)/m68k_in.c $(EMU_BUILD)/ && (cd $(EMU_BUILD) && ./m68kmake . m68k_in.c >/dev/null) \
	  || { echo "verify-emu: the opcode generator did not run"; exit 1; }; \
	test -s $(EMU_BUILD)/m68kops.c || { echo "verify-emu: the generator produced no opcode table"; exit 1; }; \
	for u in $(EMU_MUS)/m68kcpu.c $(EMU_BUILD)/m68kops.c; do \
	  o=$(EMU_BUILD)/`basename $$u .c`.o; \
	  cc -O2 -I $(EMU_MUS) -I $(EMU_BUILD) -include tools/emu/emuhooks.h $(EMU_DEFS) -c $$u -o $$o 2>$(EMU_BUILD)/cc.err \
	    || { echo "verify-emu: the core does not build:"; head -3 $(EMU_BUILD)/cc.err; exit 1; }; \
	  test `grep -c 'warning:' $(EMU_BUILD)/cc.err` -eq 0 \
	    || { echo "verify-emu: the core built with warnings - a tool that verifies a compiler does not get to be noisy:"; grep -m3 'warning:' $(EMU_BUILD)/cc.err; exit 1; }; \
	done; \
	cc -O2 -I $(EMU_MUS) -I $(EMU_MUS)/softfloat -I $(EMU_BUILD) -c $(EMU_MUS)/softfloat/softfloat.c -o $(EMU_BUILD)/softfloat.o 2>/dev/null \
	  || { echo "verify-emu: softfloat does not build - the core includes it unconditionally"; exit 1; }; \
	cc -O2 -Wall -Wextra -Werror -I $(EMU_MUS) -I $(EMU_BUILD) -c tools/emu/emu.c -o $(EMU_BUILD)/emu.o 2>$(EMU_BUILD)/emu.err \
	  || { echo "verify-emu: the machine does not build clean:"; head -5 $(EMU_BUILD)/emu.err; exit 1; }; \
	cc -O2 -o $(EMU_BUILD)/emu $(EMU_BUILD)/emu.o $(EMU_BUILD)/m68kcpu.o $(EMU_BUILD)/m68kops.o $(EMU_BUILD)/softfloat.o -lm \
	  || { echo "verify-emu: the machine does not link"; exit 1; }; \
	for n in illegal wild; do \
	  $(AMIGA_GCC) -noixemul -nostdlib -ffreestanding -fno-builtin -O2 -e _main \
	     -o $(EMU_BUILD)/probe_$$n tools/emu/probe_$$n.c 2>/dev/null \
	    || { echo "verify-emu: negative control probe_$$n does not build for m68k"; exit 1; }; \
	done; \
	$(EMU_BUILD)/emu $(EMU_BUILD)/probe_illegal >$(EMU_BUILD)/ill.out 2>$(EMU_BUILD)/ill.err; rc=$$?; \
	test $$rc -eq 4 \
	  || { echo "verify-emu: an ILLEGAL INSTRUCTION did not stop the machine (exit $$rc, wanted 4) - the machine took the exception and kept running, which is how a miscompiled program finishes green"; exit 1; }; \
	grep -q 'illegal instruction 0x4afc' $(EMU_BUILD)/ill.err \
	  || { echo "verify-emu: the machine stopped on the illegal instruction without naming it"; exit 1; }; \
	$(EMU_BUILD)/emu $(EMU_BUILD)/probe_wild >$(EMU_BUILD)/wild.out 2>$(EMU_BUILD)/wild.err; rc=$$?; \
	test $$rc -eq 3 \
	  || { echo "verify-emu: a read OUTSIDE THE MAP did not fault (exit $$rc, wanted 3) - a machine that answers zero for unmapped memory lets a wild pointer read plausible data and go green"; exit 1; }; \
	grep -q 'outside the map at 0xa00000' $(EMU_BUILD)/wild.err \
	  || { echo "verify-emu: the machine faulted without naming the address"; exit 1; }; \
	nk=$(EMU_BUILD)/noack; rm -rf $$nk; mkdir -p $$nk; \
	$(EXILC_BIN) --target c --freestanding --c-out $$nk/prog.c tests/kernel/isr_noack.exl >/dev/null 2>&1 \
	  || { echo "verify-emu: the no-acknowledge control does not compile"; exit 1; }; \
	for o in prog:$$nk/prog.c stub:tests/kernel/isr_run_stub.c fs:runtime/freestanding.c seam:$(BARE_SEAM); do \
	  k=$${o%%:*}; src=$${o##*:}; \
	  $(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -I runtime -c $$src -o $$nk/$$k.o 2>/dev/null \
	    || { echo "verify-emu: $$src does not compile for m68k"; exit 1; }; \
	done; \
	$(AMIGA_GCC) -noixemul -nostdlib -ffreestanding -fno-builtin -O2 -e _main -o $$nk/witness \
	   $$nk/prog.o $$nk/fs.o $$nk/seam.o $$nk/stub.o 2>/dev/null \
	  || { echo "verify-emu: the no-acknowledge control does not link"; exit 1; }; \
	$(EMU_BUILD)/emu $$nk/witness >$$nk/run.out 2>$$nk/run.err; rc=$$?; \
	test $$rc -eq 5 \
	  || { echo "verify-emu: a handler that never ACKNOWLEDGES its source finished (exit $$rc, wanted 5) - the interrupt line is behaving as an EDGE, so a driver that forgets its acknowledge passes here and livelocks on the chip"; exit 1; }; \
	grep -q 'instruction budget exhausted' $$nk/run.err \
	  || { echo "verify-emu: the runaway program stopped without saying why"; exit 1; }; \
	ran=0; \
	for w in isr_vertb:isr_vertb_stub.c bare_seam:bare_seam_stub.c dmacon_setclr:- \
	         copper_run:copper_run_stub.c copper_off:copper_run_stub.c \
	         isr_run:isr_run_stub.c isr_off:isr_run_stub.c isr_nointena:isr_run_stub.c; do \
	  n=$${w%%:*}; stub=tests/kernel/$${w##*:}; \
	  test "$${w##*:}" = "-" && stub=""; \
	  d=$(EMU_BUILD)/$$n; mkdir -p $$d; \
	  $(EXILC_BIN) --target c --freestanding --c-out $$d/prog.c tests/kernel/$$n.exl >/dev/null 2>&1 \
	    || { echo "verify-emu: $$n does not compile freestanding"; exit 1; }; \
	  objs="$$d/prog.o $$d/fs.o $$d/seam.o"; \
	  for o in prog:$$d/prog.c fs:runtime/freestanding.c seam:$(BARE_SEAM); do \
	    k=$${o%%:*}; src=$${o##*:}; \
	    $(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -I runtime -c $$src -o $$d/$$k.o 2>/dev/null \
	      || { echo "verify-emu: $$src does not compile for m68k"; exit 1; }; \
	  done; \
	  if [ -n "$$stub" ]; then \
	    test -s $$stub || { echo "verify-emu: MISSING/EMPTY $$stub"; exit 1; }; \
	    $(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -I runtime -c $$stub -o $$d/stub.o 2>/dev/null \
	      || { echo "verify-emu: $$stub does not compile for m68k"; exit 1; }; \
	    objs="$$objs $$d/stub.o"; \
	  fi; \
	  $(AMIGA_GCC) -noixemul -nostdlib -ffreestanding -fno-builtin -O2 -e _main -o $$d/witness $$objs 2>/dev/null \
	    || { echo "verify-emu: $$n does not link -nostdlib"; exit 1; }; \
	  test -s tests/kernel/$$n.expected \
	    || { echo "verify-emu: tests/kernel/$$n.expected is EMPTY - an empty reference makes any run agree with it"; exit 1; }; \
	  $(EMU_BUILD)/emu $$d/witness >$$d/run.out 2>$$d/run.err; rc=$$?; \
	  test $$rc -eq 0 \
	    || { echo "verify-emu: $$n did not finish on the machine (exit $$rc):"; head -3 $$d/run.err; exit 1; }; \
	  test -s $$d/run.out \
	    || { echo "verify-emu: $$n printed NOTHING - the serial register reached stdout for no byte, so the run proves nothing"; exit 1; }; \
	  diff -q tests/kernel/$$n.expected $$d/run.out >/dev/null \
	    || { echo "verify-emu: $$n RAN DIFFERENTLY on the chipset than on the host:"; \
	         diff tests/kernel/$$n.expected $$d/run.out | head -6; exit 1; }; \
	  ran=`expr $$ran + 1`; \
	done; \
	grep -q '14675968UL' $(EMU_BUILD)/dmacon_setclr/prog.c \
	  || { echo "verify-emu: the SET/CLR witness no longer names the real custom base (0xDFF000 = 14675968) - if it moved to a RAM overlay it stopped being the thing this increment exists to run"; exit 1; }; \
	if grep -q '14675968UL' $(EMU_BUILD)/isr_vertb/prog.c; then \
	  echo "verify-emu: the RAM-overlay witness names the real custom base too, so the check above distinguishes nothing - a constant present in every emission is not evidence that one of them talks to the chip"; exit 1; fi; \
	crun=$(EMU_BUILD)/copper_run/run.out; coff=$(EMU_BUILD)/copper_off/run.out; \
	if cmp -s $$crun $$coff; then \
	  echo "verify-emu: the copper witness and its DMA-off twin printed the SAME thing - a register that moves whether or not the device is switched on is not evidence of a device"; exit 1; fi; \
	test "`head -1 $$crun`" != "`tail -1 $$crun`" \
	  || { echo "verify-emu: the copper witness saw no change in the register - the CPU never writes that bit, so if it did not appear the coprocessor never executed the list"; exit 1; }; \
	test "`head -1 $$coff`" = "`tail -1 $$coff`" \
	  || { echo "verify-emu: the DMA-off twin saw the register CHANGE - something wrote it with the copper's DMA bit clear, so the gate on the fetch is not a gate"; exit 1; }; \
	irun=$(EMU_BUILD)/isr_run/run.out; ioff=$(EMU_BUILD)/isr_off/run.out; \
	if cmp -s $$irun $$ioff; then \
	  echo "verify-emu: the interrupt witness and its uninstalled twin printed the SAME thing - a counter that moves with no vector and a masked processor is not evidence of a dispatch"; exit 1; fi; \
	test "`head -1 $$irun`" = "0" \
	  || { echo "verify-emu: the interrupt witness had already counted something before it installed anything"; exit 1; }; \
	test "`tail -1 $$irun`" -ge 3 \
	  || { echo "verify-emu: the handler ran fewer than three times - one dispatch could be a stray, three is a source that keeps arriving and an RTE that keeps returning"; exit 1; }; \
	test "`tail -1 $$ioff`" = "0" \
	  || { echo "verify-emu: the uninstalled twin counted a dispatch - something reached the handler with no vector written and the mask still at 7"; exit 1; }; \
	test "`tail -1 $(EMU_BUILD)/isr_nointena/run.out`" = "0" \
	  || { echo "verify-emu: the witness that installs its vector and drops its mask but never ENABLES the source still counted a dispatch - Paula's enable is not gating anything, and the uninstalled twin cannot see that because its mask stops the interrupt first"; exit 1; }; \
	test $$ran -ge 8 || { echo "verify-emu: only $$ran witness(es) ran - one witness is the one the tool was developed against, which proves nothing about the tool"; exit 1; }; \
	echo "verify-emu: clean (the machine stops hard on an illegal opcode, on a read outside its map, and on a handler that never acknowledges its source and therefore never finishes - all three proved by feeding it one; then $$ran freestanding witnesses EXECUTE as 68000 code against a modelled custom chip and print, byte for byte, what their pinned references say - including one that names 0xDFF000 itself and reads its own writes back through a SET/CLR pair, and a copper that EXECUTES a list and moves a register the processor never stores to, beside its DMA-off twin which moves nothing; and an interrupt nobody calls - vector installed, VBLANK injected, the handler counting to three and returning through RTE each time, beside two twins that count nothing - one with no vector and one with the vector but the source never enabled, because those are two gates in series and one twin cannot floor both)"

# ===== memory a device touches: the mark, its refusals, and the load it saves ====
#
# The round closed two measured limits with one declaration.  What makes it a
# language increment rather than a driver is that it ends in refusals - and what
# makes the ACCEPTING side checkable is that the hazard is visible only in the
# TARGET's assembly: the emitted C was never wrong, it is the C compiler that
# proves two reads of a DMA buffer identical and deletes the second.  So the
# witness is a PAIR - the same program with and without the mark - and the
# assertion is on m68k.
.PHONY: selfhost-chip
selfhost-chip: $(EXILC_BIN)
	@if [ ! -x $(AMIGA_GCC) ]; then echo "selfhost-chip: amiga-gcc missing - run 'make toolchain' first"; exit 1; fi; \
	test -s tests/ward/chip_rows.txt || { echo "selfhost-chip: MISSING/EMPTY tests/ward/chip_rows.txt"; exit 1; }; \
	for f in tests/ward/chip_stale_marked.exl tests/ward/chip_stale_plain.exl; do \
	  test -s $$f || { echo "selfhost-chip: MISSING/EMPTY $$f"; exit 1; }; \
	done; \
	rm -rf $(C_OUT)/chip; mkdir -p $(C_OUT)/chip; \
	rows=0; \
	while IFS=: read -r name want; do \
	  case "$$name" in ''|'#'*) continue;; esac; \
	  test -f tests/ward/$$name.exl || { echo "selfhost-chip: MISSING tests/ward/$$name.exl"; exit 1; }; \
	  rows=`expr $$rows + 1`; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/chip/$$name.c tests/ward/$$name.exl >/dev/null 2>$(C_OUT)/chip/$$name.err; then \
	    echo "selfhost-chip: ACCEPTED $$name - the row does not reject"; exit 1; fi; \
	  got=`grep -m1 'error:' $(C_OUT)/chip/$$name.err | sed 's/.*error: //'`; \
	  test -n "$$got" || { echo "selfhost-chip: SILENT $$name - refused with no diagnostic"; exit 1; }; \
	  test "$$got" = "$$want" || { echo "selfhost-chip: WORDING $$name"; echo "  want: $$want"; echo "  got:  $$got"; exit 1; }; \
	done < tests/ward/chip_rows.txt; \
	test $$rows -ge 5 || { echo "selfhost-chip: only $$rows rejection rows ran - the table lost members"; exit 1; }; \
	for f in tests/ward/chip_reject_*.exl; do \
	  n=`basename $$f .exl`; \
	  grep -q "^$$n:" tests/ward/chip_rows.txt \
	    || { echo "selfhost-chip: ORPHAN $$n - a rejection fixture nothing in the table walks, so nothing would notice if it stopped rejecting"; exit 1; }; \
	done; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/chip/marked.c tests/ward/chip_stale_marked.exl >/dev/null 2>&1 \
	  || { echo "selfhost-chip: the marked witness does not compile"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/chip/plain.c tests/ward/chip_stale_plain.exl >/dev/null 2>&1 \
	  || { echo "selfhost-chip: the unmarked twin does not compile - without it there is no floor, only an assertion"; exit 1; }; \
	grep -q 'extern volatile struct .* BUF;' $(C_OUT)/chip/marked.c \
	  || { echo "selfhost-chip: the mark did not reach the C declaration - nothing downstream can know the memory changes underneath"; exit 1; }; \
	if grep -q 'extern volatile struct .* BUF;' $(C_OUT)/chip/plain.c; then \
	  echo "selfhost-chip: the UNMARKED twin is volatile too - the floor is not a floor, and the marked assertion proves nothing"; exit 1; fi; \
	for n in marked plain; do \
	  $(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -S $(C_OUT)/chip/$$n.c -o $(C_OUT)/chip/$$n.s \
	    || { echo "selfhost-chip: $$n does not compile for m68k"; exit 1; }; \
	  test -s $(C_OUT)/chip/$$n.s || { echo "selfhost-chip: $$n produced an EMPTY assembly"; exit 1; }; \
	done; \
	fold=`grep -c 'add\.l d\([0-9]\),d\1' $(C_OUT)/chip/plain.s`; \
	test "$$fold" -ge 1 \
	  || { echo "selfhost-chip: the unmarked twin does NOT fold its two reads into a doubling - the hazard this round closed is no longer reproducible, so the marked assertion below has no floor and must not be trusted"; exit 1; }; \
	mfold=`grep -c 'add\.l d\([0-9]\),d\1' $(C_OUT)/chip/marked.s`; \
	test "$$mfold" -eq 0 \
	  || { echo "selfhost-chip: the MARKED witness folds its two reads into a doubling - the buffer is being read once and used twice, which is the defect itself"; exit 1; }; \
	if cmp -s $(C_OUT)/chip/marked.s $(C_OUT)/chip/plain.s; then \
	  echo "selfhost-chip: the two assemblies are IDENTICAL - the mark changed nothing on the target"; exit 1; fi; \
	echo "selfhost-chip: clean ($$rows rejections with their wording and no orphans; the mark reaches the C declaration and not its twin; and on m68k the unmarked twin folds its two reads into one while the marked one does not - the second load is back)"

# ===== the ISR consumer: the handler body in exile, the vector in C =====
#
# The scope verdict put a handler's entry and exit on the C side of the seam -
# the exception frame, the mask, the `rte` are silicon truths - and left the BODY
# to the language. This gate is that arrangement, proved rather than described:
# the body RUNS on a host where there is no vector, the vector really ends in
# `rte` on m68k, and the whole thing links with no libc.
#
# It is also the consumer the ISR deferral named. What the shape taught is in the
# fixture's own comments, where the next round will read it.
.PHONY: selfhost-isr
selfhost-isr: $(EXILC_BIN)
	@if [ ! -x $(AMIGA_GCC) ]; then echo "selfhost-isr: amiga-gcc missing - run 'make toolchain' first"; exit 1; fi; \
	for f in tests/kernel/isr_vertb.exl tests/kernel/isr_vertb_stub.c tests/kernel/isr_vertb.expected; do \
	  test -s $$f || { echo "selfhost-isr: MISSING/EMPTY $$f"; exit 1; }; \
	done; \
	rm -rf $(C_OUT)/isr; mkdir -p $(C_OUT)/isr; \
	$(EXILC_BIN) --target host --link $(SYS_HOST) --link tests/kernel/isr_vertb_stub.c \
	   -o $(HOST_OUT)/isr_vertb tests/kernel/isr_vertb.exl >/dev/null 2>&1 \
	  || { echo "selfhost-isr: the handler does not build for the host"; exit 1; }; \
	$(HOST_OUT)/isr_vertb > $(C_OUT)/isr/run.out 2>&1; \
	diff -q tests/kernel/isr_vertb.expected $(C_OUT)/isr/run.out >/dev/null \
	  || { echo "selfhost-isr: the handler RAN wrong:"; diff tests/kernel/isr_vertb.expected $(C_OUT)/isr/run.out | head -4; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/isr/body.c tests/kernel/isr_vertb.exl >/dev/null 2>&1; \
	grep -q '^void ex_on_vertb(void)' $(C_OUT)/isr/body.c \
	  || { echo "selfhost-isr: the handler body lost EXTERNAL linkage - a C vector could not call it"; exit 1; }; \
	grep -q 'CHIPREGS + 156UL)) = ex_VERTB_BIT' $(C_OUT)/isr/body.c \
	  || { echo "selfhost-isr: the handler no longer ACKNOWLEDGES - nothing writes the VERTB bit to INTREQ (offset 156), so the level would re-fire forever"; exit 1; }; \
	$(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -Wall -Werror -S tests/kernel/isr_vertb_stub.c -o $(C_OUT)/isr/stub.s \
	  || { echo "selfhost-isr: the vector stub does not compile clean for m68k"; exit 1; }; \
	grep -q '^_ex_vertb_vector:' $(C_OUT)/isr/stub.s \
	  || { echo "selfhost-isr: the vector entry is not in the emission"; exit 1; }; \
	grep -q '	rte' $(C_OUT)/isr/stub.s \
	  || { echo "selfhost-isr: the vector does not end in RTE - it would return with rts and leave the exception frame on the stack"; exit 1; }; \
	$(EXILC_BIN) --target c --freestanding --c-out $(C_OUT)/isr/bare.c tests/kernel/isr_vertb.exl >/dev/null 2>&1; \
	for o in bare:$(C_OUT)/isr/bare.c stub:tests/kernel/isr_vertb_stub.c fs:runtime/freestanding.c seam:$(BARE_SEAM); do \
	  n=$${o%%:*}; src=$${o##*:}; \
	  $(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -I runtime -c $$src -o $(C_OUT)/isr/$$n.o \
	    || { echo "selfhost-isr: $$src does not compile for m68k"; exit 1; }; \
	done; \
	$(AMIGA_GCC) -noixemul -nostdlib -ffreestanding -fno-builtin -O2 -e _main -o $(C_OUT)/isr/witness \
	   $(C_OUT)/isr/bare.o $(C_OUT)/isr/fs.o $(C_OUT)/isr/seam.o $(C_OUT)/isr/stub.o 2>$(C_OUT)/isr/link.err \
	  || { echo "selfhost-isr: the -nostdlib link did NOT close:"; \
	       grep -oE 'undefined reference to .[^\x27]*.' $(C_OUT)/isr/link.err | sort -u | head -5; exit 1; }; \
	sz=`wc -c < $(C_OUT)/isr/witness`; \
	echo "selfhost-isr: clean (the body RUNS 42 with no vector, keeps external linkage and still acknowledges; the vector compiles clean and ends in RTE; and the pair links -nostdlib into $$sz bytes)"

# ===== `addr`: handing the hardware an address =====
#
# Variant A of the ratified notation: the KIND lives on the ward field, so the
# address travels with the value and there is a place for a rule about lifetime,
# chip RAM or alignment to attach later. Three of the rejection rows fire on rules
# that predate the kind - the rune width rule, the cast table and the atomic
# group - which is the evidence that the notation widened nothing.
#
# The fourth is the one the prerequisite round bought: a local's address written
# into a register is refused TODAY, so the row is a rejection rather than a pinned
# accept that would have flipped under us.
.PHONY: selfhost-addr
selfhost-addr: $(EXILC_BIN)
	@test -s tests/ward/addr_rows.txt || { echo "selfhost-addr: MISSING/EMPTY tests/ward/addr_rows.txt"; exit 1; }; \
	for f in addr_accept_run addr_job_flow addr_free_literal addr_free_literal_u32; do \
	  test -f tests/ward/$$f.exl || { echo "selfhost-addr: MISSING tests/ward/$$f.exl"; exit 1; }; \
	done; \
	test -f tests/ward/addr_accept_run_stub.c || { echo "selfhost-addr: MISSING the RAM backing"; exit 1; }; \
	rm -rf $(C_OUT)/addr; mkdir -p $(C_OUT)/addr; \
	rows=0; \
	while IFS=: read -r name want; do \
	  case "$$name" in ''|'#'*) continue;; esac; \
	  test -f tests/ward/$$name.exl || { echo "selfhost-addr: MISSING tests/ward/$$name.exl"; exit 1; }; \
	  rows=`expr $$rows + 1`; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/addr/$$name.c tests/ward/$$name.exl >/dev/null 2>$(C_OUT)/addr/$$name.err; then \
	    echo "selfhost-addr: ACCEPTED $$name - the row does not reject"; exit 1; fi; \
	  got=`grep -m1 'error:' $(C_OUT)/addr/$$name.err | sed 's/.*error: //'`; \
	  test -n "$$got" || { echo "selfhost-addr: SILENT $$name - refused with no diagnostic"; exit 1; }; \
	  test "$$got" = "$$want" || { echo "selfhost-addr: WORDING $$name"; echo "  want: $$want"; echo "  got:  $$got"; exit 1; }; \
	done < tests/ward/addr_rows.txt; \
	test $$rows -ge 5 || { echo "selfhost-addr: only $$rows rejection rows ran - the table lost members"; exit 1; }; \
	$(EXILC_BIN) --target host --link $(SYS_HOST) --link tests/ward/addr_accept_run_stub.c \
	   -o $(HOST_OUT)/addr_run tests/ward/addr_accept_run.exl >/dev/null 2>&1 \
	  || { echo "selfhost-addr: the accepting row does not build"; exit 1; }; \
	$(HOST_OUT)/addr_run > $(C_OUT)/addr/run.out 2>&1; \
	test -s $(C_OUT)/addr/run.out || { echo "selfhost-addr: the accepting row printed NOTHING"; exit 1; }; \
	grep -q '^42$$' $(C_OUT)/addr/run.out \
	  || { echo "selfhost-addr: the accepting row RAN wrong:"; cat $(C_OUT)/addr/run.out; exit 1; }; \
	grep -q 'seal-balance 0 misnest 0' $(C_OUT)/addr/run.out \
	  || { echo "selfhost-addr: the accepting row left its region unbalanced"; exit 1; }; \
	$(EXILC_BIN) --target host --link $(SYS_HOST) --link tests/ward/addr_accept_run_stub.c \
	   -o $(HOST_OUT)/addr_job tests/ward/addr_job_flow.exl >/dev/null 2>&1 \
	  || { echo "selfhost-addr: the Job-flow row does not build - the kind is not usable in a VALUE position"; exit 1; }; \
	$(HOST_OUT)/addr_job > $(C_OUT)/addr/job.out 2>&1; \
	grep -q '^42$$' $(C_OUT)/addr/job.out \
	  || { echo "selfhost-addr: the Job-flow row RAN wrong:"; cat $(C_OUT)/addr/job.out; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/addr/job.c tests/ward/addr_job_flow.exl >/dev/null 2>&1; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/addr/job.c -o $(C_OUT)/addr/job.o \
	  || { echo "selfhost-addr: the Job-flow C is not clean - a coercion lost its cast on the way"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/addr/ptr.c tests/ward/addr_accept_run.exl >/dev/null 2>&1; \
	grep -q '(unsigned long)' $(C_OUT)/addr/ptr.c \
	  || { echo "selfhost-addr: a POINTER reached an addr register with no cast - the C would not compile"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/addr/ptr.c -o $(C_OUT)/addr/ptr.o \
	  || { echo "selfhost-addr: the addr emission is not clean C89 at -O2"; exit 1; }; \
	for t in addr_free_literal addr_free_literal_u32; do \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/addr/$$t.c tests/ward/$$t.exl >/dev/null 2>&1 \
	    || { echo "selfhost-addr: $$t does not compile"; exit 1; }; \
	done; \
	cmp -s $(C_OUT)/addr/addr_free_literal.c $(C_OUT)/addr/addr_free_literal_u32.c \
	  || { echo "selfhost-addr: the kind COSTS something - an addr field and a u32 field emit different C for the same literal"; \
	       diff $(C_OUT)/addr/addr_free_literal.c $(C_OUT)/addr/addr_free_literal_u32.c | head -6; exit 1; }; \
	echo "selfhost-addr: clean ($$rows rows refuse with their wording - three on rules older than the kind; both accepting rows RUN 42 - one at the write site, one carrying the kind through a struct and across two boundaries; and addr costs exactly what u32 costs)"

# ===== the NDK: exile over the silicon =====
#
# tests/kernel/ndk/ is a LIBRARY written in exile, not a binding: sigils naming
# who owns which byte range, wards naming the register layout, atomic groups
# naming which registers cannot be torn apart. It binds to the chip and never to
# an OS, so one file serves a program under AmigaOS and one on bare metal.
#
# Four things are asserted, and the first is the one that makes the rest worth
# having: the library EMITS NOTHING. A program that names it and touches nothing
# pays nothing, and a program that drives a register pays the same store it would
# have written by hand.
.PHONY: selfhost-ndk
selfhost-ndk: $(EXILC_BIN)
	@for f in tests/kernel/ndk/mod.exl tests/kernel/ndk_dma.exl tests/kernel/ndk_dma.expected \
	          tests/kernel/ndk_dma_stub.c tests/kernel/ndk_blit.exl tests/kernel/ndk_blit.golden \
	          tests/kernel/ndk_rows.txt; do \
	  test -s $$f || { echo "selfhost-ndk: MISSING/EMPTY $$f"; exit 1; }; \
	done; \
	rm -rf $(C_OUT)/ndk; mkdir -p $(C_OUT)/ndk; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/ndk/lib.c tests/kernel/ndk/mod.exl >/dev/null 2>&1 \
	  || { echo "selfhost-ndk: the library does not compile on its own"; exit 1; }; \
	test -s $(C_OUT)/ndk/lib.c || { echo "selfhost-ndk: EMPTY emission for the library (floor)"; exit 1; }; \
	leak=`grep -oE 'Blitter|Serial|DmaCtl|IntCtl|Control|Blit|dmacon|intena|bltsize|serdat' $(C_OUT)/ndk/lib.c | sort -u | tr '\n' ' '`; \
	test -z "$$leak" || { echo "selfhost-ndk: the library EMITTED something - [$$leak] reached the C, and a declaration must cost nothing"; exit 1; }; \
	code=`grep -vE '^[[:space:]]*$$|^#' $(C_OUT)/ndk/lib.c | head -5`; \
	test -z "$$code" || { echo "selfhost-ndk: the library emitted CODE, not just declarations:"; echo "$$code"; exit 1; }; \
	test `grep -c '^#define' $(C_OUT)/ndk/lib.c` -ge 1 \
	  || { echo "selfhost-ndk: no constant reached the emission - the hardware constants stopped being shipped"; exit 1; }; \
	$(EXILC_BIN) --target host --link $(SYS_HOST) --link tests/kernel/ndk_dma_stub.c \
	   -o $(HOST_OUT)/ndk_dma tests/kernel/ndk_dma.exl >/dev/null 2>&1 \
	  || { echo "selfhost-ndk: the DMA consumer does not build"; exit 1; }; \
	$(HOST_OUT)/ndk_dma > $(C_OUT)/ndk/dma.out 2>&1; \
	diff -q tests/kernel/ndk_dma.expected $(C_OUT)/ndk/dma.out >/dev/null \
	  || { echo "selfhost-ndk: the DMA read-modify-write RAN wrong:"; \
	       diff tests/kernel/ndk_dma.expected $(C_OUT)/ndk/dma.out | head -6; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/ndk/blit.c tests/kernel/ndk_blit.exl >/dev/null 2>&1 \
	  || { echo "selfhost-ndk: the blitter consumer does not compile"; exit 1; }; \
	grep -E '^[[:space:]]+\*\(\(volatile' $(C_OUT)/ndk/blit.c | sed 's/^[[:space:]]*//' > $(C_OUT)/ndk/blit.emit; \
	test -s $(C_OUT)/ndk/blit.emit || { echo "selfhost-ndk: the blitter consumer emitted NO stores"; exit 1; }; \
	if ! diff -q tests/kernel/ndk_blit.golden $(C_OUT)/ndk/blit.emit >/dev/null; then \
	  echo "selfhost-ndk: the blitter SEQUENCE moved (an address, a width, or an order):"; \
	  diff tests/kernel/ndk_blit.golden $(C_OUT)/ndk/blit.emit | head -8; exit 1; fi; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/ndk/blit.c -o $(C_OUT)/ndk/blit.o \
	  || { echo "selfhost-ndk: the blitter C is not clean C89 at -O2"; exit 1; }; \
	rows=0; \
	while IFS=: read -r name want; do \
	  case "$$name" in ''|'#'*) continue;; esac; \
	  test -f tests/kernel/$$name.exl || { echo "selfhost-ndk: MISSING tests/kernel/$$name.exl"; exit 1; }; \
	  rows=`expr $$rows + 1`; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/ndk/$$name.c tests/kernel/$$name.exl >/dev/null 2>$(C_OUT)/ndk/$$name.err; then \
	    echo "selfhost-ndk: ACCEPTED $$name - the library's own declaration has no teeth"; exit 1; fi; \
	  got=`grep -m1 'error:' $(C_OUT)/ndk/$$name.err | sed 's/.*error: //'`; \
	  test "$$got" = "$$want" || { echo "selfhost-ndk: WORDING $$name"; echo "  want: $$want"; echo "  got:  $$got"; exit 1; }; \
	done < tests/kernel/ndk_rows.txt; \
	test $$rows -ge 2 || { echo "selfhost-ndk: only $$rows rejection rows ran - the table lost members"; exit 1; }; \
	echo "selfhost-ndk: clean (the library emits no CODE - only the hardware constants, as #defines; the DMA pair RUNS its read-modify-write in one region; the blitter emits its 7 pinned stores and compiles C89 at -O2; $$rows rows refuse on the library's own sigil and atomic group)"

# ===== the seam on bare metal =====
#
# `runtime/sys_amiga.c` answers the seam over AmigaOS; `runtime/sys_bare.c`
# answers the same five symbols over the silicon. The five were MEASURED with
# `nm -u` on an emitted program, not assumed: sys_write, sys_alloc, sys_free,
# sys_seal_enter, sys_seal_exit.
#
# The proof is a link, not a compile. tests/kernel/bare_seam.exl spends every
# part of the contract - it prints, allocates and seals a ward through an atomic
# group - and the gate links it `-nostdlib` against nothing but freestanding.c
# and the bare seam. If anything still reaches for libc, the linker says so by
# name.
#
# Two arms look at the ASSEMBLY, because "the seam masks interrupts" and "the
# seam writes to the serial port" are claims about instructions, and an
# implementation that compiled but touched neither would pass every other check.
BARE_SEAM := runtime/sys_bare.c
.PHONY: selfhost-bare
selfhost-bare: $(EXILC_BIN)
	@if [ ! -x $(AMIGA_GCC) ]; then echo "selfhost-bare: amiga-gcc missing - run 'make toolchain' first"; exit 1; fi; \
	for f in $(BARE_SEAM) runtime/freestanding.c tests/kernel/bare_seam.exl tests/kernel/bare_seam_stub.c; do \
	  test -s $$f || { echo "selfhost-bare: MISSING/EMPTY $$f"; exit 1; }; \
	done; \
	rm -rf $(C_OUT)/bare; mkdir -p $(C_OUT)/bare; \
	$(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -Wall -Werror -c $(BARE_SEAM) -o $(C_OUT)/bare/seam.o \
	  || { echo "selfhost-bare: the bare seam does not compile clean for m68k"; exit 1; }; \
	def=`$(AMIGA_NM) --defined-only -g $(C_OUT)/bare/seam.o | awk '{print $$3}' | sed 's/^_//' | sort | tr '\n' ' '`; \
	test "$$def" = "sys_alloc sys_free sys_seal_enter sys_seal_exit sys_write " \
	  || { echo "selfhost-bare: the seam defines [$$def] - the contract is exactly the five symbols an emitted program can reference"; exit 1; }; \
	need=`$(AMIGA_NM) -u $(C_OUT)/bare/seam.o | awk '{print $$NF}' | sort | tr '\n' ' '`; \
	test -z "$$need" || { echo "selfhost-bare: the seam itself needs [$$need] - a backend that depends on something else is not a backend"; exit 1; }; \
	$(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -S $(BARE_SEAM) -o $(C_OUT)/bare/seam.s; \
	grep -q 'move\.w %sr,' $(C_OUT)/bare/seam.s \
	  || { echo "selfhost-bare: the seal seam never READS sr - the token it returns is not a saved mask"; exit 1; }; \
	grep -q 'or\.w #0x0700,%sr' $(C_OUT)/bare/seam.s \
	  || { echo "selfhost-bare: the seal seam never MASKS (or.w #0x0700,sr) - the region would not be indivisible"; exit 1; }; \
	grep -q 'move\.w .*,%sr' $(C_OUT)/bare/seam.s \
	  || { echo "selfhost-bare: the seal seam never RESTORES sr - nesting could not hold"; exit 1; }; \
	for reg in 14676016 14675992; do \
	  grep -q "$$reg" $(C_OUT)/bare/seam.s \
	    || { echo "selfhost-bare: the write half never reaches custom register $$reg - it is not talking to the silicon"; exit 1; }; \
	done; \
	$(EXILC_BIN) --target c --freestanding --c-out $(C_OUT)/bare/prog.c tests/kernel/bare_seam.exl >/dev/null 2>&1 \
	  || { echo "selfhost-bare: the port cannot emit the seam witness"; exit 1; }; \
	test -s $(C_OUT)/bare/prog.c || { echo "selfhost-bare: EMPTY emission (floor)"; exit 1; }; \
	for u in sys_write sys_alloc sys_free sys_seal_enter sys_seal_exit; do \
	  grep -q "$$u" $(C_OUT)/bare/prog.c \
	    || { echo "selfhost-bare: the witness no longer reaches $$u - it stopped spending the whole contract"; exit 1; }; \
	done; \
	$(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -I runtime -c $(C_OUT)/bare/prog.c -o $(C_OUT)/bare/prog.o \
	  || { echo "selfhost-bare: the emitted C does not compile for m68k"; exit 1; }; \
	$(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -Wall -Werror -I runtime -c runtime/freestanding.c -o $(C_OUT)/bare/fs.o \
	  || { echo "selfhost-bare: runtime/freestanding.c does not compile clean for m68k"; exit 1; }; \
	$(AMIGA_GCC) -noixemul -ffreestanding -fno-builtin -O2 -c tests/kernel/bare_seam_stub.c -o $(C_OUT)/bare/stub.o \
	  || { echo "selfhost-bare: the overlay stub does not compile for m68k"; exit 1; }; \
	$(AMIGA_GCC) -noixemul -nostdlib -ffreestanding -fno-builtin -O2 -e _main -o $(C_OUT)/bare/witness \
	   $(C_OUT)/bare/prog.o $(C_OUT)/bare/fs.o $(C_OUT)/bare/seam.o $(C_OUT)/bare/stub.o 2>$(C_OUT)/bare/link.err \
	  || { echo "selfhost-bare: the -nostdlib link did NOT close - something still reaches for libc:"; \
	       grep -oE 'undefined reference to .[^\x27]*.' $(C_OUT)/bare/link.err | sort -u | head -6; exit 1; }; \
	test -s $(C_OUT)/bare/witness || { echo "selfhost-bare: the link produced nothing"; exit 1; }; \
	left=`$(AMIGA_NM) -u $(C_OUT)/bare/witness 2>/dev/null | awk '{print $$NF}' | sort | tr '\n' ' '`; \
	test -z "$$left" || { echo "selfhost-bare: the linked witness still owes [$$left]"; exit 1; }; \
	sz=`wc -c < $(C_OUT)/bare/witness`; \
	echo "selfhost-bare: clean (the seam defines exactly the five measured symbols and needs none; sr is read, masked and restored; the write half reaches the custom chip; and a ward+seal+atomic program links -nostdlib into $$sz bytes with no libc)"

# ===== `--freestanding` in the port: the mirror =====
#
# The kernel arc needs two halves that until now lived in different compilers:
# the capability model is port-only (the reference answers `'rune' is a reserved
# word`), and libc-free emission was reference-only (the port's driver answered
# `unknown flag`). This gate is the proof the second half crossed over.
#
# The comparison is the WHOLE example corpus in freestanding mode, not the two
# files named `freestanding_*`: a mode that changes print, strlen, memzero, the
# include block and every @debug fragment is not measured by one program. Each
# example either emits from both compilers byte for byte, or is refused by both
# with the same first diagnostic line - the project's contract for a diagnostic,
# the source-line echo being a driver presentation layer the port has never had.
# An example that builds a `String` has its answer by hand beside its capture: the
# text carries the bytes its buffer was taken with, and the reference's did not (#531).
.PHONY: selfhost-freestanding
selfhost-freestanding: $(EXILC_BIN)
	@$(CAPTURE) check freestanding || exit 1; \
	test -f runtime/freestanding.c || { echo "selfhost-freestanding: MISSING runtime/freestanding.c"; exit 1; }; \
	n=`ls examples/*.exl 2>/dev/null | wc -l`; \
	test "$$n" -ge 90 || { echo "selfhost-freestanding: the corpus walk found only $$n examples - the walk is broken, not the corpus"; exit 1; }; \
	rm -rf $(C_OUT)/fsm; mkdir -p $(C_OUT)/fsm; \
	agree=0; rboth=0; bad=0; skip=0; dropped=; \
	for f in examples/*.exl; do \
	  b=`basename $$f .exl`; rm -f $(C_OUT)/fsm/p.c; \
	  if $(call capture_dropped,tests/golden/freestanding/capture.keys,$$b); then skip=$$((skip+1)); dropped="$$dropped $$b"; continue; fi; \
	  ref=tests/golden/freestanding/$$b.reference; orc=`sed -n '1s/^exit //p' $$ref`; oe=`sed -n 3p $$ref`; \
	  pe=`$(EXILC_BIN) --target c --freestanding --c-out $(C_OUT)/fsm/p.c $$f 2>&1 >/dev/null`; prc=$$?; \
	  if [ $$orc -ne 0 ] && [ $$prc -ne 0 ]; then \
	    ol=`echo "$$oe" | head -1`; pl=`echo "$$pe" | head -1`; \
	    if [ "$$ol" = "$$pl" ]; then rboth=`expr $$rboth + 1`; \
	    else echo "selfhost-freestanding: $$b refused by both, DIFFERENT first line"; \
	         echo "  oracle: $$ol"; echo "  port:   $$pl"; bad=`expr $$bad + 1`; fi; \
	  elif [ $$orc -ne 0 ] || [ $$prc -ne 0 ]; then \
	    echo "selfhost-freestanding: $$b - one compiler refused and the other did not (oracle=$$orc port=$$prc)"; \
	    echo "  oracle: `echo "$$oe" | head -1`"; echo "  port:   `echo "$$pe" | head -1`"; bad=`expr $$bad + 1`; \
	  elif [ "c `md5sum < $(C_OUT)/fsm/p.c | cut -c1-32`" = "`sed -n 2p $$ref`" ]; then agree=`expr $$agree + 1`; \
	  else echo "selfhost-freestanding: $$b DIVERGED in freestanding emission"; \
	       echo "  md5 `md5sum < $(C_OUT)/fsm/p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; bad=`expr $$bad + 1`; fi; \
	done; \
	test $$bad -eq 0 || exit 1; \
	test $$((agree+skip)) -ge 90 || { echo "selfhost-freestanding: only $$agree emissions compared and $$skip dropped - the walk lost members"; exit 1; }; \
	test $$rboth -ge 1 || { echo "selfhost-freestanding: NO example was refused by both - the mode's one refusal (a float print) is not being exercised, so the limit is unmeasured"; exit 1; }; \
	rm -f $(C_OUT)/fsm/fp.c $(C_OUT)/fsm/fp.o $(C_OUT)/fsm/fp $(C_OUT)/fsm/fp.out; \
	$(EXILC_BIN) --target c --freestanding --c-out $(C_OUT)/fsm/fp.c examples/freestanding_print.exl >/dev/null 2>&1 \
	  || { echo "selfhost-freestanding: the port cannot emit the freestanding witness"; exit 1; }; \
	test -s $(C_OUT)/fsm/fp.c || { echo "selfhost-freestanding: EMPTY emission (floor)"; exit 1; }; \
	$(CC) $(CFLAGS) -ffreestanding -fno-stack-protector -fno-pic -I runtime -c $(C_OUT)/fsm/fp.c -o $(C_OUT)/fsm/fp.o \
	  || { echo "selfhost-freestanding: the port's freestanding C does not compile -ffreestanding"; exit 1; }; \
	leak=`nm -u $(C_OUT)/fsm/fp.o | awk '{print $$NF}' | grep -vE '^(__ex_|sys_)' || true`; \
	if [ -n "$$leak" ]; then echo "selfhost-freestanding: LIBC LEAK in the PORT's output -> $$leak"; exit 1; fi; \
	$(CC) -I runtime $(C_OUT)/fsm/fp.c runtime/freestanding.c $(SYS_HOST) -o $(C_OUT)/fsm/fp \
	  || { echo "selfhost-freestanding: the port's freestanding C does not link"; exit 1; }; \
	$(C_OUT)/fsm/fp > $(C_OUT)/fsm/fp.out 2>&1; \
	diff -q examples/freestanding_print.expected $(C_OUT)/fsm/fp.out >/dev/null \
	  || { echo "selfhost-freestanding: the port's freestanding binary RAN wrong:"; \
	       diff examples/freestanding_print.expected $(C_OUT)/fsm/fp.out | head -6; exit 1; }; \
	echo "selfhost-freestanding: clean ($$agree emissions byte-identical to their captures - the reference's, or an answer by hand where a String is built - $$rboth refused by both with the same first line, and the port's own output is nm-clean and RUNS; $$skip dropped:$${dropped:- none})"

# ===== the compiler's own source compiles WARNING-FREE =====
#
# Thirty-three warnings accumulated here unnoticed, which is what an unwatched
# channel does. Two of them were not cosmetic: an unused `args` on both rune
# `.read` paths was the arity check nobody had written, and the argument was
# DROPPED rather than ignored.
#
# The measurement has to be taken through an OPEN channel. `bootstrap-from-seed`
# reports zero warnings for a reason that has nothing to do with the source - it
# redirects every compiler invocation to /dev/null - and a number read from a
# muted pipe is not a measurement.
# ===== the port's own compile: its time and its memory =====
#
# No other gate reads the port's cost: B1's first candidate compiled itself
# eleven times slower and every gate stayed green (#399). Until the seed was
# refreshed this gate held the ratio of the port's time to the seed's; a seed
# that is the port's own C makes that ratio one, so the limits are absolute,
# named with what they measure (tests/budget/selfcompile.budget):
#   - the port's peak RESIDENT set compiling its own source, everywhere;
#   - its CPU time (user and system), only on the machine EXILE_BUDGET_MACHINE
#     names (the tiny runs pass it) and only while that machine is quiet - a
#     neighbour stretches CPU time too (14% beside the old seed's ladder), so
#     where other processes used more than `quiet_others_percent` of a core
#     during the compile, the gate says it does not hold the time and gives the
#     numbers; anywhere else it prints the time and says the same; the wall
#     time is printed beside it and never held. With
#     EXILE_BUDGET_REQUIRE_QUIET=1 a busy machine, or a machine not named, is
#     red instead: the run each hand-in makes of this gate alone on tiny, whose
#     "held under" line is the time's only measure;
#   - the seed ladder's VIRTUAL cap per step, which bootstrap-from-seed holds.
# tools/measure.py takes the numbers (the CI image has no /usr/bin/time); a
# measure that comes back empty or zero is red, never read as a pass.
BUDGET := tests/budget/selfcompile.budget
BUDGET_SRC ?= src/exilc.exl
EXILE_BUDGET_MACHINE ?=
EXILE_BUDGET_REQUIRE_QUIET ?=
.PHONY: selfhost-compile-budget
selfhost-compile-budget: $(EXILC_BIN)
	@test -s $(BUDGET) || { echo "selfhost-compile-budget: MISSING/EMPTY $(BUDGET)"; exit 1; }; \
	test -s $(BUDGET_SRC) || { echo "selfhost-compile-budget: MISSING/EMPTY $(BUDGET_SRC)"; exit 1; }; \
	test -s tools/measure.py || { echo "selfhost-compile-budget: MISSING/EMPTY tools/measure.py"; exit 1; }; \
	mach=`sed -n 's/^machine //p' $(BUDGET)`; secs=`sed -n 's/^seconds //p' $(BUDGET)`; rss=`sed -n 's/^peak_rss_kb //p' $(BUDGET)`; \
	quiet=`sed -n 's/^quiet_others_percent //p' $(BUDGET)`; \
	test -n "$$mach" || { echo "selfhost-compile-budget: $(BUDGET) names no machine - the time would be held nowhere"; exit 1; }; \
	for v in "$$secs" "$$rss" "$$quiet"; do case "$$v" in ''|*[!0-9]*) \
	  echo "selfhost-compile-budget: $(BUDGET) holds '$$v' where a whole number of seconds or kB stands - the port would be held against nothing"; exit 1;; esac; done; \
	mkdir -p $(C_OUT); rm -f $(C_OUT)/cb_port.c $(C_OUT)/cb.measure; \
	python3 tools/measure.py --to $(C_OUT)/cb.measure $(EXILC_BIN) --target c --c-out $(C_OUT)/cb_port.c $(BUDGET_SRC) >/dev/null 2>&1 \
	  || { echo "selfhost-compile-budget: $(EXILC_BIN) cannot compile $(BUDGET_SRC)"; exit 1; }; \
	test -s $(C_OUT)/cb_port.c || { echo "selfhost-compile-budget: an EMPTY emission - a compile that wrote nothing measures nothing"; exit 1; }; \
	line=`grep '^measure: ' $(C_OUT)/cb.measure 2>/dev/null | tail -1`; \
	rm -f $(C_OUT)/cb_port.c $(C_OUT)/cb.measure; \
	echo "$$line" | awk -v secs=$$secs -v rss=$$rss -v quiet=$$quiet -v mach="$$mach" -v here="$(EXILE_BUDGET_MACHINE)" -v need="$(EXILE_BUDGET_REQUIRE_QUIET)" -v src=$(BUDGET_SRC) ' \
	  NF != 13 || $$1 != "measure:" { print "selfhost-compile-budget: tools/measure.py gave no measure line - nothing to hold"; bad = 1; exit } \
	  { s = $$5 + 0; c = $$7 + 0; o = $$9 + 0; k = $$11 + 0; v = $$13 + 0; \
	    if (s <= 0 || c <= 0 || k <= 0 || v <= 0) { printf "selfhost-compile-budget: the measure came back zero (%s) - nothing to hold\n", $$0; bad = 1; exit } \
	    if (k > rss) { printf "selfhost-compile-budget: OVER BUDGET - the port peaked at %d kB RESIDENT compiling %s, the limit %d kB (%d kB virtual)\n", k, src, rss, v; bad = 1; exit } \
	    if (need == "1" && here != mach) { printf "selfhost-compile-budget: NOT HELD - EXILE_BUDGET_REQUIRE_QUIET=1 asks for the time, which holds only on %s, and EXILE_BUDGET_MACHINE is \"%s\" (%.1f s of CPU, %.1f s on the clock)\n", mach, here, c, s; bad = 1; exit } \
	    if (need == "1" && o * 100 > quiet * s) { printf "selfhost-compile-budget: NOT QUIET - EXILE_BUDGET_REQUIRE_QUIET=1 asks for the time and the machine was busy beside the port: %.1f s of other CPU in %.1f s, over %d%% of a core (the port %.1f s of CPU) - run it alone\n", o, s, quiet, c; bad = 1; exit } \
	    if (here == mach && o * 100 > quiet * s) \
	      t = sprintf("%.1f s of CPU and %.1f s on the clock, NOT held here: the machine was busy beside the port - %.1f s of other CPU in %.1f s, over %d%% of a core", c, s, o, s, quiet); \
	    else if (here == mach) { \
	      if (c > secs) { printf "selfhost-compile-budget: OVER BUDGET - the port took %.1f s of CPU compiling %s on %s (%.1f s on the clock), the limit %d s of CPU\n", c, src, mach, s, secs; bad = 1; exit } \
	      t = sprintf("%.1f s of CPU, held under %d s on %s, the machine quiet (%.1f s of other CPU); %.1f s on the clock, not held", c, secs, mach, o, s) } \
	    else t = sprintf("%.1f s of CPU and %.1f s on the clock, NOT held here: EXILE_BUDGET_MACHINE is \"%s\", the limit of %d s of CPU holds on %s", c, s, here, secs, mach); \
	    printf "selfhost-compile-budget: clean (the port compiled %s at a peak of %d kB resident, the limit %d kB, and %d kB virtual; %s)\n", src, k, rss, v, t } \
	  END { exit bad }'

.PHONY: selfhost-warning-free
selfhost-warning-free: $(EXILC_BIN)
	@test -f src/exilc.exl || { echo "selfhost-warning-free: MISSING src/exilc.exl"; exit 1; }; \
	rm -f $(C_OUT)/wf.c $(C_OUT)/wf.err; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/wf.c src/exilc.exl 2>$(C_OUT)/wf.err >/dev/null \
	  || { echo "selfhost-warning-free: the port cannot compile its own source"; head -3 $(C_OUT)/wf.err; exit 1; }; \
	test -s $(C_OUT)/wf.c \
	  || { echo "selfhost-warning-free: EMPTY emission - the run said nothing because it did nothing"; exit 1; }; \
	n=`grep -c 'warning:' $(C_OUT)/wf.err`; \
	if [ "$$n" != "0" ]; then \
	  echo "selfhost-warning-free: $$n warning(s) compiling the compiler's own source."; \
	  echo "  An unused parameter is worth reading before silencing - twice now one has been a missing check:"; \
	  grep 'warning:' $(C_OUT)/wf.err | head -10; exit 1; fi; \
	cc -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/wf.c -o $(C_OUT)/wf.o 2>$(C_OUT)/wf.cc \
	  || { echo "selfhost-warning-free: the compiler's OWN emission is not clean C89 at the standard every fixture is held to:"; \
	       head -6 $(C_OUT)/wf.cc; exit 1; }; \
	rm -f $(C_OUT)/wf.o; \
	echo "selfhost-warning-free: clean (src/exilc.exl compiles with 0 warnings off an open stderr, and its emission is clean C89 at -Wall -Werror)"

# ===== `atomic` groups: the rows, structural and regional =====
#
# The capability model is PORT-ONLY ground: the frozen reference answers
# `'ward' is a reserved word (capability model, future syntax)` and cannot parse
# any of these files. There is no differential to lean on, so the discipline is
# the one that stands in its place - every rejection row asserts its own WORDING
# and every accepting row RUNS, both read from data files so the signature comes
# from the arms actually walked, and the clause is proved to leave nothing behind
# by comparing a program to its twin with the clause deleted.
.PHONY: selfhost-atomic
selfhost-atomic: $(EXILC_BIN)
	@for t in atomic_rows.txt atomic_runs.txt; do \
	  test -s tests/ward/$$t || { echo "selfhost-atomic: MISSING/EMPTY tests/ward/$$t"; exit 1; }; \
	done; \
	for f in atomic_group_absent atomic_name_not_reserved; do \
	  test -f tests/ward/$$f.exl || { echo "selfhost-atomic: MISSING tests/ward/$$f.exl"; exit 1; }; \
	done; \
	rm -f $(C_OUT)/at_*.c $(C_OUT)/at_*.err $(C_OUT)/at_*.out $(HOST_OUT)/at_*; \
	fail=0; n=0; \
	while IFS=: read -r name want; do \
	  case "$$name" in ''|'#'*) continue;; esac; \
	  test -f tests/ward/$$name.exl || { echo "selfhost-atomic: MISSING tests/ward/$$name.exl"; exit 1; }; \
	  n=`expr $$n + 1`; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/at_$$name.c tests/ward/$$name.exl >/dev/null 2>$(C_OUT)/at_$$name.err; then \
	    echo "selfhost-atomic: ACCEPTED $$name - the row does not reject"; fail=`expr $$fail + 1`; continue; fi; \
	  got=`grep -m1 'error:' $(C_OUT)/at_$$name.err | sed 's/.*error: //'`; \
	  if [ -z "$$got" ]; then \
	    echo "selfhost-atomic: SILENT $$name - refused with no diagnostic"; fail=`expr $$fail + 1`; continue; fi; \
	  if [ "$$got" != "$$want" ]; then \
	    echo "selfhost-atomic: WORDING $$name"; echo "  want: $$want"; echo "  got:  $$got"; fail=`expr $$fail + 1`; fi; \
	done < tests/ward/atomic_rows.txt; \
	test $$n -ge 9 || { echo "selfhost-atomic: only $$n rejection rows ran - the table lost members"; exit 1; }; \
	test $$fail -eq 0 || exit 1; \
	m=0; \
	while IFS=: read -r name want; do \
	  case "$$name" in ''|'#'*) continue;; esac; \
	  test -f tests/ward/$$name.exl || { echo "selfhost-atomic: MISSING tests/ward/$$name.exl"; exit 1; }; \
	  test -f tests/ward/$${name}_stub.c || { echo "selfhost-atomic: MISSING the RAM backing tests/ward/$${name}_stub.c - an accepting row that cannot run is not an accepting row"; exit 1; }; \
	  m=`expr $$m + 1`; \
	  $(EXILC_BIN) --target host --link runtime/sys_host.c --link tests/ward/$${name}_stub.c \
	     -o $(HOST_OUT)/at_$$name tests/ward/$$name.exl >/dev/null 2>&1 \
	    || { echo "selfhost-atomic: the accepting row $$name does not build for the host"; exit 1; }; \
	  $(HOST_OUT)/at_$$name > $(C_OUT)/at_$$name.out 2>&1; \
	  test -s $(C_OUT)/at_$$name.out || { echo "selfhost-atomic: $$name printed NOTHING"; exit 1; }; \
	  got=`head -1 $(C_OUT)/at_$$name.out`; \
	  test "$$got" = "$$want" || { echo "selfhost-atomic: $$name RAN wrong - want $$want, got $$got"; cat $(C_OUT)/at_$$name.out; exit 1; }; \
	  grep -q 'seal-balance 0 misnest 0' $(C_OUT)/at_$$name.out \
	    || { echo "selfhost-atomic: $$name left its region UNBALANCED"; cat $(C_OUT)/at_$$name.out; exit 1; }; \
	done < tests/ward/atomic_runs.txt; \
	test $$m -ge 5 || { echo "selfhost-atomic: only $$m accepting rows ran - the table lost members"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/at_ok.c tests/ward/atomic_group_wellformed.exl >/dev/null 2>&1 \
	  || { echo "selfhost-atomic: the accepting row does not compile"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/at_bare.c tests/ward/atomic_group_absent.exl >/dev/null 2>&1 \
	  || { echo "selfhost-atomic: the clause-free twin does not compile"; exit 1; }; \
	test -s $(C_OUT)/at_ok.c || { echo "selfhost-atomic: the accepting row emitted an EMPTY translation unit"; exit 1; }; \
	cmp -s $(C_OUT)/at_ok.c $(C_OUT)/at_bare.c \
	  || { echo "selfhost-atomic: the clause CHANGED the emission - it must leave nothing behind"; \
	       diff $(C_OUT)/at_ok.c $(C_OUT)/at_bare.c | head -8; exit 1; }; \
	$(EXILC_BIN) --target host --link runtime/sys_host.c --link tests/ward/atomic_name_not_reserved_stub.c \
	   -o $(HOST_OUT)/at_name tests/ward/atomic_name_not_reserved.exl >/dev/null 2>&1 \
	  || { echo "selfhost-atomic: 'atomic' became RESERVED - a ward field, struct field, fn or local carrying that name no longer builds"; exit 1; }; \
	$(HOST_OUT)/at_name > $(C_OUT)/at_name.out 2>&1; \
	got=`tr '\n' ' ' < $(C_OUT)/at_name.out`; \
	test "$$got" = "42 42 " || { echo "selfhost-atomic: the name-collision row RAN wrong (a name bound to the wrong thing):"; \
	                             cat $(C_OUT)/at_name.out; exit 1; }; \
	echo "selfhost-atomic: clean ($$n rejections with their wording, $$m accepting rows RUN and balanced, 'atomic' still usable as a name, and the clause emits nothing)"

# ===== publicly-facing text must stand on its own =====
#
# Design records, phase names and step labels live in a directory that is not
# part of the repository, so a reader who meets a design-record number or a
# phase name in an example has nowhere to resolve it. The rule is not "do not
# mention the internals" - it is that a sentence must carry its own meaning,
# which for these labels means saying the thing instead of naming its record.
#
# Scoped to what a reader meets first: the feature catalogue, the tutorial, the
# changelog and the README. Compiler sources are a separate class with a
# separate clock and are deliberately NOT covered here.
DOCS_INTERNAL_RX := DR-0[0-9][0-9]|(FUZZ|SEAL|RUNE|WARD|SIGIL)-SPEC|WORKLOG|Faza|§[ ]*[0-9]|GATE-[0-9]|Site-[0-9]|Delta-[A-Z]\b|graft G[0-9]|\bS5[a-d]\b|Tier-[0-9]

# The compiler sources get the same rule with one term removed: `typecheck.exl`
# says "Phase 1:" / "Phase 2:" to describe a LOCAL two-phase algorithm in the
# same comment, and those sentences already carry their own meaning.
#
# R1-R7, W1-W5, S1-S5 are deliberately ABSENT from both patterns. They resolve
# inside this repository - each names a fixture whose header states the rule, and
# the rune/ward/sigil gate signatures cite them as a table. An identifier with a
# definition in the repo is not a reference that leaves it.
SRC_INTERNAL_RX := DR-0[0-9][0-9]|(FUZZ|SEAL|RUNE|WARD|SIGIL)-SPEC|WORKLOG|Faza|§[ ]*[0-9]|GATE-[0-9]|I-[RWST][0-9]|axis [0-9]|correction [A-Z]|Increment [0-9]

.PHONY: docs-selfsufficient
docs-selfsufficient:
	@for f in examples docs README.md CHANGELOG.md src; do \
	  test -e $$f || { echo "docs-selfsufficient: MISSING $$f - the scope moved, re-aim the gate"; exit 1; }; \
	done; \
	n=`grep -rInE '$(DOCS_INTERNAL_RX)' examples docs README.md CHANGELOG.md 2>/dev/null | wc -l`; \
	if [ "$$n" != "0" ]; then \
	  echo "docs-selfsufficient: $$n publicly-facing reference(s) a reader cannot resolve -"; \
	  echo "  the record they name is not in this repository. Say the thing, not its label:"; \
	  grep -rInE '$(DOCS_INTERNAL_RX)' examples docs README.md CHANGELOG.md 2>/dev/null | head -10; \
	  exit 1; fi; \
	m=`grep -rInE '$(SRC_INTERNAL_RX)' src --include=*.exl 2>/dev/null | wc -l`; \
	if [ "$$m" != "0" ]; then \
	  echo "docs-selfsufficient: $$m compiler-source comment(s) naming a record this repository does not ship:"; \
	  grep -rInE '$(SRC_INTERNAL_RX)' src --include=*.exl 2>/dev/null | head -10; \
	  exit 1; fi; \
	tf=`find tests -path tests/golden -prune -o -type f ! -name '*.expected' ! -name '*.golden' -print 2>/dev/null`; \
	test -n "$$tf" || { echo "docs-selfsufficient: the tests scan enumerated NOTHING - the walk is broken, not the corpus"; exit 1; }; \
	t=`echo "$$tf" | xargs grep -InE '$(SRC_INTERNAL_RX)' 2>/dev/null | wc -l`; \
	if [ "$$t" != "0" ]; then \
	  echo "docs-selfsufficient: $$t fixture comment(s) naming a record this repository does not ship."; \
	  echo "  The rule IDs a fixture header states - R1-R7, W1-W5, S1-S5, T1-T4 - are not this:"; \
	  echo "  each names a fixture or a table row in this repository, so they resolve here."; \
	  echo "  The scan is every authored file under tests/, not a list of extensions:"; \
	  echo "$$tf" | xargs grep -InE '$(SRC_INTERNAL_RX)' 2>/dev/null | head -10; \
	  exit 1; fi; \
	d=`grep -rInE '$(SRC_INTERNAL_RX)' tests --include=*.md 2>/dev/null | wc -l`; \
	d=`expr $$d + \`grep -rInE '$(SRC_INTERNAL_RX)' src --include=*.md 2>/dev/null | wc -l\``; \
	d=`expr $$d + \`grep -rInE '$(SRC_INTERNAL_RX)' runtime .github 2>/dev/null | wc -l\``; \
	d=`expr $$d + \`grep -rInE '$(SRC_INTERNAL_RX)' tools/fuzz 2>/dev/null | wc -l\``; \
	if [ "$$d" != "0" ]; then \
	  echo "docs-selfsufficient: $$d reference(s) in a directory README, a seam backend, the CI workflow or the fuzz tooling -"; \
	  echo "  the class does not stop at the file types a previous round happened to scan:"; \
	  grep -rInE '$(SRC_INTERNAL_RX)' tests src --include=*.md 2>/dev/null | head -4; \
	  grep -rInE '$(SRC_INTERNAL_RX)' runtime .github tools/fuzz 2>/dev/null | head -6; \
	  exit 1; fi; \
	k=`grep -nE '$(SRC_INTERNAL_RX)' Makefile | grep -v '_INTERNAL_RX' | wc -l`; \
	if [ "$$k" != "0" ]; then \
	  echo "docs-selfsufficient: $$k gate message(s) naming a record this repository does not ship -"; \
	  echo "  and a reader meets these at the moment a gate goes red, which is the worst moment to be handed a dead pointer:"; \
	  grep -nE '$(SRC_INTERNAL_RX)' Makefile | grep -v '_INTERNAL_RX' | head -10; \
	  exit 1; fi; \
	echo "docs-selfsufficient: clean (examples/ docs/ README CHANGELOG src/ tests/ runtime/ .github/ tools/fuzz/ and the gate messages - every tracked file we own except the frozen reference and its suite)"

# ===== register #13 - seam externs in a file with no entry point =====
#
# The reference walks reachability from `main`; with no entry point it has no
# root and declares the whole seam.  The port keys on what the emitted code
# names, so it declares exactly that - with an entry point or without one.
#
# THREE facts, because a divergence with only one side measured is one that can
# widen quietly.  The third is the one that carries the reading: "the two merely
# differ" would also pass on a port that emitted nothing, which is precisely the
# misreading this gate exists to make unrepresentable.
selfhost-noentry-externs: $(EXILC_BIN)
	@$(CAPTURE) check noentry-externs || exit 1; \
	sig=""; pin=13; \
	for f in entry_uses_seam noentry_plain noentry_uses_seam; do \
	  test -f tests/noentry/$$f.exl || { echo "selfhost-noentry-externs: MISSING tests/noentry/$$f.exl"; exit 1; }; \
	done; \
	rm -f $(C_OUT)/ne_*.c; \
	for f in entry_uses_seam noentry_plain noentry_uses_seam; do \
	  ref=tests/noentry/$$f.reference; [ "`sed -n 1p $$ref`" = "exit 0" ] \
	    || { echo "selfhost-noentry-externs: the REFERENCE rejected tests/noentry/$$f.exl"; exit 1; }; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/ne_$$f.p.c tests/noentry/$$f.exl >/dev/null 2>&1 \
	    || { echo "selfhost-noentry-externs: the PORT rejected tests/noentry/$$f.exl"; exit 1; }; \
	  test "`sed -n 2p $$ref`" != "c none" || { echo "selfhost-noentry-externs: EMPTY reference emission for $$f (floor)"; exit 1; }; \
	  test -s $(C_OUT)/ne_$$f.p.c || { echo "selfhost-noentry-externs: EMPTY port emission for $$f (floor)"; exit 1; }; \
	  grep -qx 'werror 1' $$ref \
	    || { echo "selfhost-noentry-externs: the REFERENCE emission for $$f fails the project -Werror standard"; exit 1; }; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -c -o /dev/null $(C_OUT)/ne_$$f.p.c \
	    || { echo "selfhost-noentry-externs: the PORT emission for $$f fails the project -Werror standard"; exit 1; }; \
	done; \
	if [ "c `md5sum < $(C_OUT)/ne_entry_uses_seam.p.c | cut -c1-32`" != "`grep '^c ' tests/noentry/entry_uses_seam.reference`" ]; then \
	  echo "selfhost-noentry-externs: WITH an entry point the two emissions must be byte-identical - the divergence has escaped its confinement:"; \
	  echo "  md5 `md5sum < $(C_OUT)/ne_entry_uses_seam.p.c | cut -c1-32`, the capture's `grep '^c ' tests/noentry/entry_uses_seam.reference`"; exit 1; fi; \
	n=`grep -c '^extern .*sys_' $(C_OUT)/ne_entry_uses_seam.p.c`; \
	if [ "$$n" != "1" ]; then echo "selfhost-noentry-externs: with an entry point both sides should declare the ONE called seam fn, found $$n"; exit 1; fi; \
	sig="$$sig entry=byte-identical(1 extern)"; \
	o=`sed -n 's/^externs //p' tests/noentry/noentry_plain.reference`; \
	p=`grep -c '^extern .*sys_' $(C_OUT)/ne_noentry_plain.p.c`; \
	if [ "$$o" != "$$pin" ]; then echo "selfhost-noentry-externs: the reference's no-root fallback emitted $$o seam externs, not the pinned $$pin - the divergence changed size"; exit 1; fi; \
	if [ "$$p" != "0" ]; then echo "selfhost-noentry-externs: the port declared $$p seam externs for a file that references none"; exit 1; fi; \
	if [ "without-externs `md5sum < $(C_OUT)/ne_noentry_plain.p.c | cut -c1-32`" != "`grep '^without-externs ' tests/noentry/noentry_plain.reference`" ]; then \
	  echo "selfhost-noentry-externs: with no entry point the difference must be EXACTLY the seam-extern block, but something else moved too:"; \
	  echo "  md5 `md5sum < $(C_OUT)/ne_noentry_plain.p.c | cut -c1-32`, the capture's `grep '^without-externs ' tests/noentry/noentry_plain.reference`"; exit 1; fi; \
	sig="$$sig plain=$$pin-vs-0(nothing-else-differs)"; \
	o=`sed -n 's/^externs //p' tests/noentry/noentry_uses_seam.reference`; \
	if [ "$$o" != "$$pin" ]; then echo "selfhost-noentry-externs: the reference emitted $$o seam externs for the one-call file, not the pinned $$pin"; exit 1; fi; \
	used=`grep -c '^extern int sys_close(int fd);' $(C_OUT)/ne_noentry_uses_seam.p.c`; \
	if [ "$$used" != "1" ]; then \
	  echo "selfhost-noentry-externs: the CALLED seam extern is missing from the port's emission - pay-for-use has become emit-nothing:"; \
	  grep -n '^extern ' $(C_OUT)/ne_noentry_uses_seam.p.c | head -4; exit 1; fi; \
	unused=`grep '^extern .*sys_' $(C_OUT)/ne_noentry_uses_seam.p.c | grep -vc 'sys_close'`; \
	if [ "$$unused" != "0" ]; then echo "selfhost-noentry-externs: the port declared $$unused of the $$pin seam fns the file never calls"; exit 1; fi; \
	if [ "with-sys-close-only `md5sum < $(C_OUT)/ne_noentry_uses_seam.p.c | cut -c1-32`" != "`grep '^with-sys-close-only ' tests/noentry/noentry_uses_seam.reference`" ]; then \
	  echo "selfhost-noentry-externs: the port's emission is not the reference minus exactly the 12 UNCALLED externs:"; \
	  echo "  md5 `md5sum < $(C_OUT)/ne_noentry_uses_seam.p.c | cut -c1-32`, the capture's `grep '^with-sys-close-only ' tests/noentry/noentry_uses_seam.reference`"; exit 1; fi; \
	sig="$$sig used=1-kept/12-dropped(exact-referenced-set)"; \
	echo "selfhost-noentry-externs: clean -$$sig, both sides -Werror clean"

# ===== register #7 — the port's parenthesised emission (B2 divergence) =====
#
# The first deliberate byte-exact divergence in the LANGUAGE zone, so it is gated
# BEHAVIOURALLY rather than against the frozen oracle it cannot match: the port
# must parenthesise a mixed bitwise nesting, the emission must survive the
# project's own -Werror standard, and the program must still compute what it
# says. A byte gate here would pin the divergence to a reference that is wrong.
selfhost-parens: $(EXILC_BIN)
	@test -f tests/parens/mixed_bitwise.exl || { echo "selfhost-parens: MISSING tests/parens/mixed_bitwise.exl"; exit 1; }; \
	test -s tests/parens/mixed_bitwise.expected || { echo "selfhost-parens: MISSING/EMPTY expected"; exit 1; }; \
	rm -f $(C_OUT)/parens.c $(HOST_OUT)/parens $(C_OUT)/parens.out; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/parens.c tests/parens/mixed_bitwise.exl >/dev/null 2>&1 \
	  || { echo "selfhost-parens: port rejected the mixed-operator fixture"; exit 1; }; \
	if [ ! -s $(C_OUT)/parens.c ]; then echo "selfhost-parens: EMPTY emitted C (floor)"; exit 1; fi; \
	grep -q '32768 | (old & 64)' $(C_OUT)/parens.c \
	  || { echo "selfhost-parens: the mixed nesting was NOT parenthesised (register #7 regressed):"; \
	       grep -n 'return' $(C_OUT)/parens.c | head -3; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/parens $(C_OUT)/parens.c $(SYS_HOST) \
	  || { echo "selfhost-parens: the emission still fails -Werror — that IS the defect"; exit 1; }; \
	$(HOST_OUT)/parens > $(C_OUT)/parens.out 2>&1; \
	if ! diff -q tests/parens/mixed_bitwise.expected $(C_OUT)/parens.out >/dev/null; then \
	  echo "selfhost-parens: parenthesising CHANGED THE VALUE — the fix must not alter semantics:"; \
	  diff tests/parens/mixed_bitwise.expected $(C_OUT)/parens.out | head -6; exit 1; fi; \
	echo "selfhost-parens: clean (mixed bitwise nesting parenthesised, emission clean under -Werror, values unchanged 32832/21/3)"

# ===== registers #83, #126 - a `defer` in a block the user writes runs at the block's end =====
#
# A deliberate divergence, one row per kind of block: a match arm (#83) and a
# `with` body (#126) are blocks, and `defer` is block-scoped, so a `defer` in one
# - or in an `if` or a loop inside it - runs when the block ends and on every
# jump out of it, LIFO with the scopes around it, after an arm's value is
# computed. The frozen reference refuses the program in its emitter, with a
# message about a defer body the program does not have. Both sides are pinned:
# the port's C builds at -Werror and prints the trace each fixture expects, and
# the reference refuses each fixture with the message that names its barrier
# (the jump out of a value arm meets register #12's first). A block with no
# `defer` keeps the reference's emission byte for byte. A `defer` that reads a
# live owner is refused as the same `defer` in an `if` block is (register #130):
# the port's first line is pinned, position included. A payload binding the arm
# reads only inside such a `defer` is declared like one read plainly (register
# #159). The next kind of block gets its rows here.
BLOCKDEFER_DIR := tests/blockdefer
selfhost-blockdefer: $(EXILC_BIN)
	@$(CAPTURE) check blockdefer || exit 1; \
	sig=""; \
	for f in arm_defers arm_defer_jumps arm_defer_value_jump arm_defer_reads_owner arm_defer_reads_owner_return arm_without_defer \
	         arm_bind_only_in_defer arm_bind_only_in_defer_in_if arm_two_binds_one_only_in_defer arm_bind_only_in_defer_in_with \
	         arm_bind_only_in_defer_in_nested_match arm_bind_only_in_defer_in_loop arm_bind_in_defer_and_after arm_let_only_in_defer \
	         with_defers with_defer_jumps with_defer_reads_owner with_without_defer; do \
	  test -f $(BLOCKDEFER_DIR)/$$f.exl || { echo "selfhost-blockdefer: MISSING $(BLOCKDEFER_DIR)/$$f.exl"; exit 1; }; \
	  test -s $(BLOCKDEFER_DIR)/$$f.expected || { echo "selfhost-blockdefer: MISSING/EMPTY $(BLOCKDEFER_DIR)/$$f.expected"; exit 1; }; \
	  rm -f $(C_OUT)/bd_$$f.o.err $(C_OUT)/bd_$$f.p.c $(C_OUT)/bd_$$f.p.err $(HOST_OUT)/bd_$$f $(C_OUT)/bd_$$f.out; \
	  ref=$(BLOCKDEFER_DIR)/$$f.reference; tail -n +3 $$ref > $(C_OUT)/bd_$$f.o.err; \
	  case $$f in \
	    *_without_defer) marker="";; \
	    arm_defer_value_jump) marker='block expression `{ ... }` must end with a trailing value expression';; \
	    *) marker="'defer' inside a defer body is not supported";; \
	  esac; \
	  if [ -n "$$marker" ]; then \
	    if [ "`sed -n 2p $$ref`" != "c none" ]; then echo "selfhost-blockdefer: $$f - the frozen reference now writes C for it: registers #83 and #126 are stale, re-measure them"; exit 1; fi; \
	    grep -q -F "$$marker" $(C_OUT)/bd_$$f.o.err \
	      || { echo "selfhost-blockdefer: $$f - the reference refuses it, but not with the pinned message:"; head -2 $(C_OUT)/bd_$$f.o.err; exit 1; }; \
	  else \
	    test "`sed -n 2p $$ref`" != "c none" || { echo "selfhost-blockdefer: $$f - EMPTY reference C (floor)"; exit 1; }; \
	  fi; \
	  case $$f in *_reads_owner*) refused=1;; *) refused=0;; esac; \
	  if [ $$refused = 1 ]; then \
	    if $(EXILC_BIN) --target c --c-out $(C_OUT)/bd_$$f.p.c $(BLOCKDEFER_DIR)/$$f.exl >/dev/null 2>$(C_OUT)/bd_$$f.p.err; then \
	      echo "selfhost-blockdefer: $$f - the port ACCEPTED a defer that reads a live owner, which an exit after it releases first"; exit 1; fi; \
	    test ! -s $(C_OUT)/bd_$$f.p.c || { echo "selfhost-blockdefer: $$f - the port refused it but wrote C"; exit 1; }; \
	    grep -m1 'error:' $(C_OUT)/bd_$$f.p.err > $(C_OUT)/bd_$$f.out; \
	    if ! cmp -s $(BLOCKDEFER_DIR)/$$f.expected $(C_OUT)/bd_$$f.out; then \
	      echo "selfhost-blockdefer: $$f - the port refuses it, but not with the pinned line:"; \
	      diff $(BLOCKDEFER_DIR)/$$f.expected $(C_OUT)/bd_$$f.out | head -4; exit 1; fi; \
	    sig="$$sig $$f=port-refuses/reference-refuses"; continue; \
	  fi; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/bd_$$f.p.c $(BLOCKDEFER_DIR)/$$f.exl >/dev/null 2>&1 \
	    || { echo "selfhost-blockdefer: $$f - the port REJECTED it"; exit 1; }; \
	  test -s $(C_OUT)/bd_$$f.p.c || { echo "selfhost-blockdefer: $$f - EMPTY port C (floor)"; exit 1; }; \
	  if [ -z "$$marker" ] && [ "c `md5sum < $(C_OUT)/bd_$$f.p.c | cut -c1-32`" != "`sed -n 2p $$ref`" ]; then \
	    echo "selfhost-blockdefer: $$f - a block with no defer no longer emits the reference's C:"; \
	    echo "  md5 `md5sum < $(C_OUT)/bd_$$f.p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; exit 1; fi; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/bd_$$f $(C_OUT)/bd_$$f.p.c $(SYS_HOST) \
	    || { echo "selfhost-blockdefer: $$f - the port's C fails -Werror"; exit 1; }; \
	  $(HOST_OUT)/bd_$$f > $(C_OUT)/bd_$$f.out 2>&1; \
	  if ! cmp -s $(BLOCKDEFER_DIR)/$$f.expected $(C_OUT)/bd_$$f.out; then \
	    echo "selfhost-blockdefer: $$f - a defer ran at the wrong time:"; \
	    diff $(BLOCKDEFER_DIR)/$$f.expected $(C_OUT)/bd_$$f.out | head -6; exit 1; fi; \
	  if [ -n "$$marker" ]; then sig="$$sig $$f=runs/reference-refuses"; else sig="$$sig $$f=byte-identical"; fi; \
	done; \
	echo "selfhost-blockdefer: clean -$$sig; each port C builds at -Werror and prints its expected trace, each refused one gives its pinned line"

# ===== registers #116, #136 - a user's trait or alias does not reach the prelude =====
#
# A deliberate divergence, decided: a declaration the user writes reaches only
# what the user wrote. A user trait named like one of the prelude's - `Eq`,
# `Clone`, `Hash`, `Iterator`, or any of the seven - is the user's; the
# prelude's own trait, its impls for the prelude's types and the protocol `for`
# and the combinators use stay as they were. A user alias named like a type
# parameter of the prelude's generics means that only in the user's code (one
# named like a prelude type is refused since #226): the prelude's signatures and
# bodies read their own names, and a closure the user writes reads the user's,
# even where a prelude adapter projects its types. The frozen reference lets both reach its prelude:
# it refuses, in its prelude or in the user's code, or it accepts and emits C
# that differs from its own C without the alias. Both sides are pinned: the
# port's C builds at -Werror and RUNS to the trace each fixture expects; the
# reference refuses each with the message that names what it lost, or reacts to
# the unused alias; renaming the user's seven traits, or blanking aliases the
# program does not use, changes nothing the port emits. The control keeps the
# reference's C byte for byte, less what a String counts (STRING_CAP).
PRELUDEBOUNDARY_DIR := tests/preludeboundary
selfhost-prelude-boundary: $(EXILC_BIN)
	@$(CAPTURE) check prelude-boundary || exit 1; \
	sig=""; \
	rm -rf $(C_OUT)/pb; mkdir -p $(C_OUT)/pb; \
	for f in trait_eq trait_prelude_methods trait_iterator trait_names_untouched \
	         alias_type_params alias_generic_params alias_unused alias_in_closure other_names; do \
	  test -f $(PRELUDEBOUNDARY_DIR)/$$f.exl || { echo "selfhost-prelude-boundary: MISSING $(PRELUDEBOUNDARY_DIR)/$$f.exl"; exit 1; }; \
	  test -s $(PRELUDEBOUNDARY_DIR)/$$f.expected || { echo "selfhost-prelude-boundary: MISSING/EMPTY $(PRELUDEBOUNDARY_DIR)/$$f.expected"; exit 1; }; \
	  cap=$(PRELUDEBOUNDARY_DIR)/$$f.reference; tail -n +5 $$cap > $(C_OUT)/pb/$$f.o.err; \
	  case $$f in \
	    other_names|alias_unused) marker="";; \
	    trait_eq) marker="<prelude>:1:1: error: 'Hash' requires supertrait 'Eq', but 'String' does not implement it";; \
	    alias_type_params) marker="<prelude>:1:1: error: could not infer type parameter 'T' from arguments";; \
	    alias_generic_params) marker="<prelude>:1:1: error: type alias 'T' expects 1 generic argument(s), got 0";; \
	    alias_in_closure) marker="error: unknown type 'Word'";; \
	    trait_prelude_methods) marker="error: no method 'clone' on type 'String'";; \
	    *) marker='error: `for v in ...` needs a `..` / `..=` range';; \
	  esac; \
	  if [ -n "$$marker" ]; then \
	    if [ "`sed -n 2p $$cap`" != "c none" ]; then echo "selfhost-prelude-boundary: $$f - the frozen reference now writes C for it: register #116 is stale, re-measure it"; exit 1; fi; \
	    grep -q -F "$$marker" $(C_OUT)/pb/$$f.o.err \
	      || { echo "selfhost-prelude-boundary: $$f - the reference refuses it, but not with the pinned message:"; head -2 $(C_OUT)/pb/$$f.o.err; exit 1; }; \
	  else \
	    test "`sed -n 2p $$cap`" != "c none" || { echo "selfhost-prelude-boundary: $$f - EMPTY reference C (floor)"; exit 1; }; \
	  fi; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/pb/$$f.p.c $(PRELUDEBOUNDARY_DIR)/$$f.exl >/dev/null 2>$(C_OUT)/pb/$$f.p.err \
	    || { echo "selfhost-prelude-boundary: $$f - the port REJECTED it - a user's trait or alias reached the prelude:"; head -2 $(C_OUT)/pb/$$f.p.err; exit 1; }; \
	  test -s $(C_OUT)/pb/$$f.p.c || { echo "selfhost-prelude-boundary: $$f - EMPTY port C (floor)"; exit 1; }; \
	  sed -E '$(STRING_CAP)' $(C_OUT)/pb/$$f.p.c > $(C_OUT)/pb/$$f.pn.c; \
	  if [ $$f = other_names ] && [ "c `md5sum < $(C_OUT)/pb/$$f.pn.c | cut -c1-32`" != "`sed -n 2p $$cap`" ]; then \
	    echo "selfhost-prelude-boundary: $$f - the control no longer emits the reference's C, less what a String counts (#531):"; \
	    echo "  md5 `md5sum < $(C_OUT)/pb/$$f.pn.c | cut -c1-32`, the capture's `sed -n 2p $$cap`"; exit 1; fi; \
	  case $$f in alias_unused) \
	    sed -E 's/^type [A-Za-z]+(<X>)? = .*;$$//' $(PRELUDEBOUNDARY_DIR)/$$f.exl > $(C_OUT)/pb/$$f.twin.exl; \
	    test `grep -c '^type ' $(C_OUT)/pb/$$f.twin.exl` = 0 || { echo "selfhost-prelude-boundary: $$f - the twin still declares an alias"; exit 1; }; \
	    $(EXILC_BIN) --target c --c-out $(C_OUT)/pb/$$f.twin.p.c $(C_OUT)/pb/$$f.twin.exl >/dev/null 2>&1 \
	      || { echo "selfhost-prelude-boundary: $$f - the port REJECTED the twin without the aliases"; exit 1; }; \
	    cmp -s $(C_OUT)/pb/$$f.p.c $(C_OUT)/pb/$$f.twin.p.c \
	      || { echo "selfhost-prelude-boundary: $$f - aliases the program never uses changed the port's C - a user's alias reached the prelude:"; \
	           diff $(C_OUT)/pb/$$f.twin.p.c $(C_OUT)/pb/$$f.p.c | head -8; exit 1; };; \
	  esac; \
	  if [ $$f = alias_unused ]; then \
	    [ "twin `md5sum < $(C_OUT)/pb/$$f.twin.exl | cut -c1-32`" = "`sed -n 3p $$cap`" ] \
	      || { echo "selfhost-prelude-boundary: $$f - the twin is not the one the capture asked the reference about"; exit 1; }; \
	    test "`sed -n 4p $$cap`" != "twin-c none" || { echo "selfhost-prelude-boundary: $$f - EMPTY reference C for the twin (floor)"; exit 1; }; \
	    if [ "twin-`sed -n 2p $$cap`" = "`sed -n 4p $$cap`" ]; then \
	      echo "selfhost-prelude-boundary: $$f - the frozen reference no longer reacts to an unused alias: registers #116 and #136 are stale, re-measure them"; exit 1; fi; \
	  fi; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(C_OUT)/pb/$$f $(C_OUT)/pb/$$f.p.c $(SYS_HOST) \
	    || { echo "selfhost-prelude-boundary: $$f - the port's C fails -Werror"; exit 1; }; \
	  EXILE_ALLOC_WITNESS=1 $(C_OUT)/pb/$$f > $(C_OUT)/pb/$$f.out 2>&1; \
	  if ! cmp -s $(PRELUDEBOUNDARY_DIR)/$$f.expected $(C_OUT)/pb/$$f.out; then \
	    echo "selfhost-prelude-boundary: $$f - the program ran differently:"; \
	    diff $(PRELUDEBOUNDARY_DIR)/$$f.expected $(C_OUT)/pb/$$f.out | head -6; exit 1; fi; \
	  if [ -n "$$marker" ]; then sig="$$sig $$f=runs/reference-refuses"; \
	  elif [ $$f = alias_unused ]; then sig="$$sig $$f=runs/reference-reacts"; \
	  else sig="$$sig $$f=byte-identical-less-#531"; fi; \
	done; \
	sed -E 's/\b(trait|impl) (Clone|Debug|Display|Eq|Fn|Hash|Iterator)\b/\1 \2User/' $(PRELUDEBOUNDARY_DIR)/trait_names_untouched.exl > $(C_OUT)/pb/renamed.exl; \
	test `grep -c User $(C_OUT)/pb/renamed.exl` = 14 || { echo "selfhost-prelude-boundary: the rename did not reach all seven traits and their impls"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/pb/renamed.c $(C_OUT)/pb/renamed.exl >/dev/null 2>&1 \
	  || { echo "selfhost-prelude-boundary: the port REJECTED the renamed twin"; exit 1; }; \
	cmp -s $(C_OUT)/pb/renamed.c $(C_OUT)/pb/trait_names_untouched.p.c \
	  || { echo "selfhost-prelude-boundary: renaming the user's seven traits changed the port's C - a user's trait reached the prelude:"; \
	       diff $(C_OUT)/pb/renamed.c $(C_OUT)/pb/trait_names_untouched.p.c | head -8; exit 1; }; \
	rm -rf $(C_OUT)/pb; \
	echo "selfhost-prelude-boundary: clean -$$sig; each port C builds at -Werror and runs to its trace, and renaming the seven traits or blanking the unused aliases leaves the port's C byte-identical"

# ===== register #86 - a jump out of a match arm or a `with` body releases what it leaves =====
#
# A `return` inside a match arm the user wrote, or inside a `with` body, leaves
# the function from a block the drop pass's statement walk never enters. The port
# lowers those jumps (register #12) and releases the owners live at each one
# first, as a `return` anywhere else does. Where the match is a value, an arm
# that jumps gives it no type: the match takes the type of the arms that finish.
# The frozen reference refuses every fixture but the control, each with the
# message that names its barrier; the port's C builds at -Werror and RUNS with the
# allocation witness on, every trace ending at a zero balance, and the control
# keeps the reference's C byte for byte. A `return` in the else block of
# `let ... else` is the reference's own and keeps its C, leak included (#127).
# An owner a `defer` the return runs consumes is the defer's to release (#130).
ARMEXIT_DIR := tests/armexit
selfhost-armexit: $(EXILC_BIN)
	@$(CAPTURE) check armexit || exit 1; \
	sig=""; \
	rm -rf $(C_OUT)/ax; mkdir -p $(C_OUT)/ax; \
	test -s tests/loopdrop/witness_control.c || { echo "selfhost-armexit: MISSING/EMPTY tests/loopdrop/witness_control.c"; exit 1; }; \
	cc -ansi -pedantic -Wall -Werror -o $(C_OUT)/ax/wc tests/loopdrop/witness_control.c $(SYS_HOST) \
	  || { echo "selfhost-armexit: the witness control does not build"; exit 1; }; \
	on=`EXILE_ALLOC_WITNESS=1 $(C_OUT)/ax/wc`; \
	test "$$on" = "alloc-balance 1" || { echo "selfhost-armexit: the witness cannot SEE a leak (got '$$on') - every balance below would read zero regardless"; exit 1; }; \
	for f in arm_return_drops arm_value_return_drops with_return_drops arm_seal_return_drops arm_defer_exits arm_value_diverges arm_value_break arm_without_return; do \
	  test -f $(ARMEXIT_DIR)/$$f.exl || { echo "selfhost-armexit: MISSING $(ARMEXIT_DIR)/$$f.exl"; exit 1; }; \
	  test -s $(ARMEXIT_DIR)/$$f.expected || { echo "selfhost-armexit: MISSING/EMPTY $(ARMEXIT_DIR)/$$f.expected"; exit 1; }; \
	  test "`tail -1 $(ARMEXIT_DIR)/$$f.expected`" = "alloc-balance 0" \
	    || { echo "selfhost-armexit: $$f.expected does not end at a zero balance - it would pin the values and not the leak"; exit 1; }; \
	  ref=$(ARMEXIT_DIR)/$$f.reference; tail -n +3 $$ref > $(C_OUT)/ax/$$f.o.err; \
	  case $$f in \
	    arm_without_return) marker="";; \
	    arm_value_return_drops|arm_value_diverges|arm_value_break) marker='block expression `{ ... }` must end with a trailing value expression';; \
	    arm_seal_return_drops) marker="'seal' is a reserved word";; \
	    arm_defer_exits) marker="'defer' inside a defer body is not supported";; \
	    *) marker="'return' inside a defer body is not supported";; \
	  esac; \
	  if [ -n "$$marker" ]; then \
	    if [ "`sed -n 2p $$ref`" != "c none" ]; then echo "selfhost-armexit: $$f - the frozen reference now writes C for it: register #86 is stale, re-measure it"; exit 1; fi; \
	    grep -q -F "$$marker" $(C_OUT)/ax/$$f.o.err \
	      || { echo "selfhost-armexit: $$f - the reference refuses it, but not with the pinned message:"; head -2 $(C_OUT)/ax/$$f.o.err; exit 1; }; \
	  else \
	    test "`sed -n 2p $$ref`" != "c none" || { echo "selfhost-armexit: $$f - EMPTY reference C (floor)"; exit 1; }; \
	  fi; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/ax/$$f.p.c $(ARMEXIT_DIR)/$$f.exl >/dev/null 2>$(C_OUT)/ax/$$f.p.err \
	    || { echo "selfhost-armexit: $$f - the port REJECTED it:"; head -2 $(C_OUT)/ax/$$f.p.err; exit 1; }; \
	  test -s $(C_OUT)/ax/$$f.p.c || { echo "selfhost-armexit: $$f - EMPTY port C (floor)"; exit 1; }; \
	  if [ -z "$$marker" ] && [ "c `md5sum < $(C_OUT)/ax/$$f.p.c | cut -c1-32`" != "`sed -n 2p $$ref`" ]; then \
	    echo "selfhost-armexit: $$f - arms and a with body that finish no longer emit the reference's C:"; \
	    echo "  md5 `md5sum < $(C_OUT)/ax/$$f.p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; exit 1; fi; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(C_OUT)/ax/$$f $(C_OUT)/ax/$$f.p.c $(SYS_HOST) \
	    || { echo "selfhost-armexit: $$f - the port's C fails -Werror"; exit 1; }; \
	  EXILE_ALLOC_WITNESS=1 $(C_OUT)/ax/$$f > $(C_OUT)/ax/$$f.out 2>&1; \
	  if ! cmp -s $(ARMEXIT_DIR)/$$f.expected $(C_OUT)/ax/$$f.out; then \
	    echo "selfhost-armexit: $$f - a value or the balance changed:"; \
	    diff $(ARMEXIT_DIR)/$$f.expected $(C_OUT)/ax/$$f.out | head -6; exit 1; fi; \
	  if [ -n "$$marker" ]; then sig="$$sig $$f=runs/reference-refuses"; else sig="$$sig $$f=byte-identical"; fi; \
	done; \
	rm -rf $(C_OUT)/ax; \
	echo "selfhost-armexit: clean - the witness sees a planted leak;$$sig; each port C builds at -Werror and RUNS to its trace, every balance zero"

# ===== register #81 - aggregate tags declared ahead of fn-pointer typedefs =====
#
# A deliberate divergence in the emitted C, gated against the program's output
# and against the reference at once. Every fn-pointer typedef comes before every
# aggregate, so an aggregate a typedef's PARAMETER names is scoped to that
# parameter list unless declared first: the port declares it, the frozen
# reference does not. Per fixture the port's C builds at -Werror and prints what
# it should, and it is the reference's C plus `struct X;` lines and nothing else.
# The reference's C fails: by value it does not build at all, behind a pointer it
# builds with the warnings -Werror refuses. A return position needs no
# declaration, and there the two emissions are byte-identical - the declarations
# are conditional, which is what keeps every other program's C unchanged. A rune
# parameter was the same shape until a rune's element became a register (#240):
# `rune<P>` is refused now, and selfhost-runeelem pins it. An
# opaque extern struct is declared too: without a header the reference's C fails
# as behind any pointer, and with a header that defines the struct the reference
# is clean and the port's repeated declaration must change nothing.
FNPTR_TAGS_DIR := tests/fnptrtags
selfhost-fnptr-tags: $(EXILC_BIN)
	@$(CAPTURE) check fnptr-tags || exit 1; \
	sig=""; \
	for f in by_value by_pointer return_only opaque_extern opaque_with_header; do \
	  test -f $(FNPTR_TAGS_DIR)/$$f.exl || { echo "selfhost-fnptr-tags: MISSING $(FNPTR_TAGS_DIR)/$$f.exl"; exit 1; }; \
	  test -s $(FNPTR_TAGS_DIR)/$$f.expected || { echo "selfhost-fnptr-tags: MISSING/EMPTY $(FNPTR_TAGS_DIR)/$$f.expected"; exit 1; }; \
	  rm -f $(C_OUT)/ft_$$f.p.c $(C_OUT)/ft_$$f.stripped $(HOST_OUT)/ft_$$f $(C_OUT)/ft_$$f.out; \
	  cap=$(FNPTR_TAGS_DIR)/$$f.reference; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/ft_$$f.p.c $(FNPTR_TAGS_DIR)/$$f.exl >/dev/null 2>&1; \
	  test -s $(C_OUT)/ft_$$f.p.c || { echo "selfhost-fnptr-tags: the port wrote no C for $$f"; exit 1; }; \
	  test "`sed -n 2p $$cap`" != "c none" || { echo "selfhost-fnptr-tags: EMPTY reference C for $$f (floor)"; exit 1; }; \
	  case $$f in \
	    by_value) \
	      if ! grep -qx 'builds 0' $$cap; then \
	        echo "selfhost-fnptr-tags: by_value - the reference's C builds: the shape this gate pins is gone, re-read register #81"; exit 1; fi; \
	      ref="reference-does-not-build";; \
	    by_pointer|opaque_extern) \
	      grep -qx 'builds-with-its-headers 1' $$cap \
	        || { echo "selfhost-fnptr-tags: $$f - the reference's C does not build at all; it is pinned as building with warnings"; exit 1; }; \
	      if ! grep -qx 'werror 0' $$cap; then \
	        echo "selfhost-fnptr-tags: $$f - the reference's C is -Werror clean: the shape this gate pins is gone, re-read register #81"; exit 1; fi; \
	      ref="reference-fails-Werror";; \
	    opaque_with_header) \
	      grep -qx 'werror 1' $$cap \
	        || { echo "selfhost-fnptr-tags: opaque_with_header - the reference's C fails -Werror although the header declares the struct first"; exit 1; }; \
	      ref="header-declares-it-reference-clean";; \
	    *) ref="byte-identical";; \
	  esac; \
	  grep -v -E '^struct [A-Za-z0-9_]+;$$' $(C_OUT)/ft_$$f.p.c > $(C_OUT)/ft_$$f.stripped; \
	  if [ "c `md5sum < $(C_OUT)/ft_$$f.stripped | cut -c1-32`" != "`sed -n 2p $$cap`" ]; then \
	    echo "selfhost-fnptr-tags: $$f - the port's C differs from the reference's by more than declared tags:"; \
	    echo "  md5 `md5sum < $(C_OUT)/ft_$$f.stripped | cut -c1-32`, the capture's `sed -n 2p $$cap`"; exit 1; fi; \
	  n=`grep -c -E '^struct [A-Za-z0-9_]+;$$' $(C_OUT)/ft_$$f.p.c`; \
	  if [ "$$f" = return_only ]; then \
	    [ "$$n" = 0 ] || { echo "selfhost-fnptr-tags: return_only - $$n tags declared where none is needed (the declarations must stay conditional)"; exit 1; }; \
	  else \
	    [ "$$n" -gt 0 ] || { echo "selfhost-fnptr-tags: $$f - no tag declared ahead of its typedef (register #81 regressed)"; exit 1; }; \
	  fi; \
	  stub=""; [ -f $(FNPTR_TAGS_DIR)/$${f}_stub.c ] && stub=$(FNPTR_TAGS_DIR)/$${f}_stub.c; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -I $(FNPTR_TAGS_DIR) -o $(HOST_OUT)/ft_$$f $(C_OUT)/ft_$$f.p.c $$stub $(SYS_HOST) \
	    || { echo "selfhost-fnptr-tags: $$f - the port's C fails -Werror"; exit 1; }; \
	  $(HOST_OUT)/ft_$$f > $(C_OUT)/ft_$$f.out 2>&1; \
	  if ! cmp -s $(FNPTR_TAGS_DIR)/$$f.expected $(C_OUT)/ft_$$f.out; then \
	    echo "selfhost-fnptr-tags: $$f prints something else:"; \
	    diff $(FNPTR_TAGS_DIR)/$$f.expected $(C_OUT)/ft_$$f.out | head -6; exit 1; fi; \
	  sig="$$sig $$f=$$n-tags/$$ref"; \
	done; \
	echo "selfhost-fnptr-tags: clean -$$sig; each port C builds at -Werror and prints its expected output"

# ===== seal capability — the port's gate =====
#
# Two levels, because either alone lies.  The GOLDEN level counts the seam
# calls in the emitted C: one enter, and one exit per exit path (the defer
# machinery must have placed them, not the author).  The RUNNABLE level then
# executes it, and the host stub reports the balance and mis-nesting it saw —
# a count that is right in the text but wrong at run time cannot pass both.
selfhost-seal: $(EXILC_BIN)
	@sig=""; \
	for f in exits nested blitter_setup consumer_ram accept_seam_namesake reject_expr \
	         reject_seam_enter reject_seam_exit reject_seam_extern reject_sealed_theft \
	         defer_in_seal seal_in_defer cross_nest arm_return_after_seal arm_sibling_return \
	         accept_arm_seal arm_nested_returns try_propagation accept_limit_forgotten \
	         accept_limit_blanket accept_limit_race accept_limit_latency \
	         accept_seal_returns ; do \
	  test -f tests/seal/$$f.exl || { echo "selfhost-seal: MISSING tests/seal/$$f.exl"; exit 1; }; \
	done; \
	for e in exits nested consumer_ram try_propagation defer_in_seal seal_in_defer cross_nest \
	         arm_return_after_seal arm_sibling_return accept_arm_seal arm_nested_returns \
	         accept_seal_returns ; do \
	  test -s tests/seal/$$e.expected || { echo "selfhost-seal: MISSING/EMPTY tests/seal/$$e.expected"; exit 1; }; \
	done; \
	test -s tests/seal/blitter_setup.golden || { echo "selfhost-seal: MISSING/EMPTY tests/seal/blitter_setup.golden"; exit 1; }; \
	test -s tests/seal/ndk/mod.exl || { echo "selfhost-seal: MISSING/EMPTY tests/seal/ndk/mod.exl"; exit 1; }; \
	test -s tests/seal/REJECT-TABLE || { echo "selfhost-seal: MISSING/EMPTY tests/seal/REJECT-TABLE"; exit 1; }; \
	rm -f $(C_OUT)/seal_exits.c $(HOST_OUT)/seal_exits $(C_OUT)/seal_exits.out; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/seal_exits.c tests/seal/exits.exl >/dev/null 2>&1 \
	  || { echo "selfhost-seal: port rejected the exits fixture"; exit 1; }; \
	if [ ! -s $(C_OUT)/seal_exits.c ]; then echo "selfhost-seal: EMPTY emitted C (floor)"; exit 1; fi; \
	ent=`sed 's|//.*||' $(C_OUT)/seal_exits.c | grep -c 'sys_seal_enter();'`; \
	if [ "$$ent" != "1" ]; then echo "selfhost-seal: expected 1 seam enter, found $$ent"; exit 1; fi; \
	ext=`sed 's|//.*||' $(C_OUT)/seal_exits.c | grep -c 'sys_seal_exit(__seal'`; \
	if [ "$$ext" != "4" ]; then \
	  echo "selfhost-seal: expected 4 seam exits (fallthrough, return, break, continue), found $$ext"; exit 1; fi; \
	grep -q 'extern unsigned long sys_seal_enter(void);' $(C_OUT)/seal_exits.c \
	  || { echo "selfhost-seal: the seam extern was not emitted (pay-for-use is not paying)"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/seal_exits $(C_OUT)/seal_exits.c $(SYS_HOST) \
	  || { echo "selfhost-seal: emitted C is not clean C89 at -O2"; exit 1; }; \
	$(HOST_OUT)/seal_exits > $(C_OUT)/seal_exits.out 2>&1; \
	if ! diff -q tests/seal/exits.expected $(C_OUT)/seal_exits.out >/dev/null; then \
	  echo "selfhost-seal: WRONG run (an exit path lost its seam call, or the region is left unbalanced):"; \
	  diff tests/seal/exits.expected $(C_OUT)/seal_exits.out | head -8; exit 1; fi; \
	sig="$$sig one enter/four exits from the defer machinery;"; \
	rm -f $(C_OUT)/seal_nest.c $(HOST_OUT)/seal_nest $(C_OUT)/seal_nest.out; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/seal_nest.c tests/seal/nested.exl >/dev/null 2>&1 \
	  || { echo "selfhost-seal: port REJECTED nesting — it is a guarantee, not a prohibition on depth"; exit 1; }; \
	nent=`sed 's|//.*||' $(C_OUT)/seal_nest.c | grep -c 'sys_seal_enter();'`; \
	if [ "$$nent" != "2" ]; then echo "selfhost-seal: nested region expected 2 enters, found $$nent"; exit 1; fi; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/seal_nest $(C_OUT)/seal_nest.c $(SYS_HOST) \
	  || { echo "selfhost-seal: nested C is not clean C89 at -O2"; exit 1; }; \
	$(HOST_OUT)/seal_nest > $(C_OUT)/seal_nest.out 2>&1; \
	if ! diff -q tests/seal/nested.expected $(C_OUT)/seal_nest.out >/dev/null; then \
	  echo "selfhost-seal: WRONG nested run (an inner exit crossed its outer, or a token was restored out of order):"; \
	  diff tests/seal/nested.expected $(C_OUT)/seal_nest.out | head -8; exit 1; fi; \
	sig="$$sig nesting legal and balanced through return+break+continue crossing both levels;"; \
	rows=0; \
	while IFS='|' read -r fx frag row; do \
	  case "$$fx" in ''|\#*) continue;; esac; \
	  rows=$$((rows+1)); \
	  test -f tests/seal/$$fx.exl || { echo "selfhost-seal: table row '$$row' has no fixture tests/seal/$$fx.exl"; exit 1; }; \
	  rm -f $(C_OUT)/seal_rej.err; \
	  $(EXILC_BIN) --target c --c-out /dev/null tests/seal/$$fx.exl > $(C_OUT)/seal_rej.err 2>&1; \
	  if [ $$? -eq 0 ]; then echo "selfhost-seal: $$row — tests/seal/$$fx.exl was ACCEPTED"; exit 1; fi; \
	  if ! grep -qF "$$frag" $(C_OUT)/seal_rej.err; then \
	    echo "selfhost-seal: $$row — rejected for the WRONG reason (wanted: $$frag)"; \
	    head -2 $(C_OUT)/seal_rej.err; exit 1; fi; \
	  if grep -q 'internal:' $(C_OUT)/seal_rej.err; then \
	    echo "selfhost-seal: $$row is an ICE, not a diagnostic"; exit 1; fi; \
	done < tests/seal/REJECT-TABLE; \
	if [ "$$rows" -lt 5 ]; then echo "selfhost-seal: the T table walked only $$rows rows (a row was lost)"; exit 1; fi; \
	for orphan in `ls tests/seal/reject_*.exl 2>/dev/null`; do \
	  b=`basename $$orphan .exl`; \
	  grep -q "^$$b|" tests/seal/REJECT-TABLE \
	    || { echo "selfhost-seal: $$orphan is a rejection fixture with NO row in the T table"; exit 1; }; \
	done; \
	sig="$$sig the T table walked from data over $$rows rows with no orphan fixtures;"; \
	rm -f $(C_OUT)/seal_namesake.c $(C_OUT)/seal_namesake.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/seal_namesake.c tests/seal/accept_seam_namesake.exl >/dev/null 2>&1 \
	  || { echo "selfhost-seal: ACCEPT — T4 widened from the emitted SYMBOL into a ban on a NAME"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/seal_namesake.c -o $(C_OUT)/seal_namesake.o \
	  || { echo "selfhost-seal: namesake C is not clean C89 at -O2"; exit 1; }; \
	sig="$$sig a same-NAME non-extern still accepted and still compiling;"; \
	rm -f $(C_OUT)/seal_bl.c $(C_OUT)/seal_bl.o $(C_OUT)/seal_bl.seq; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/seal_bl.c tests/seal/blitter_setup.exl >/dev/null 2>&1 \
	  || { echo "selfhost-seal: port rejected the composed consumer (sigil+ward+rune+seal)"; exit 1; }; \
	if [ ! -s $(C_OUT)/seal_bl.c ]; then echo "selfhost-seal: EMPTY consumer C (floor)"; exit 1; fi; \
	sed -n '/sys_seal_enter();/,/sys_seal_exit(/p' $(C_OUT)/seal_bl.c | sed 's/^[ \t]*//' > $(C_OUT)/seal_bl.seq; \
	if ! diff -q tests/seal/blitter_setup.golden $(C_OUT)/seal_bl.seq >/dev/null; then \
	  echo "selfhost-seal: the sealed BLITTER SEQUENCE changed (order, address or seam placement):"; \
	  diff tests/seal/blitter_setup.golden $(C_OUT)/seal_bl.seq | head -10; exit 1; fi; \
	grep -q '\*size = v;' $(C_OUT)/seal_bl.c \
	  || { echo "selfhost-seal: the borrowed rune's write did not emit (BLTSIZE crosses the call boundary)"; exit 1; }; \
	if grep -qE 'Blitter|DmaControl|Custom' $(C_OUT)/seal_bl.c; then \
	  echo "selfhost-seal: a sigil/ward name leaked into the consumer's C (zero-cost)"; exit 1; fi; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/seal_bl.c -o $(C_OUT)/seal_bl.o \
	  || { echo "selfhost-seal: consumer C is not clean C89 at -O2"; exit 1; }; \
	sig="$$sig the composed consumer emits its HRM sequence byte for byte;"; \
	rm -f $(C_OUT)/seal_cr.c $(HOST_OUT)/seal_cr $(C_OUT)/seal_cr.out; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/seal_cr.c tests/seal/consumer_ram.exl >/dev/null 2>&1 \
	  || { echo "selfhost-seal: port rejected the runnable consumer"; exit 1; }; \
	cc -O2 -fno-strict-aliasing -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/seal_cr \
	   $(C_OUT)/seal_cr.c tests/seal/consumer_ram_stub.c $(SYS_HOST) \
	  || { echo "selfhost-seal: runnable consumer C is not clean at -O2 (-fno-strict-aliasing: MMIO overlays untyped memory)"; exit 1; }; \
	$(HOST_OUT)/seal_cr > $(C_OUT)/seal_cr.out 2>&1; \
	if ! diff -q tests/seal/consumer_ram.expected $(C_OUT)/seal_cr.out >/dev/null; then \
	  echo "selfhost-seal: the sealed sequence RAN wrong (a store missed, or the DMACON restore miscomputed):"; \
	  diff tests/seal/consumer_ram.expected $(C_OUT)/seal_cr.out | head -8; exit 1; fi; \
	sig="$$sig and RUNS `tr '\n' '/' < tests/seal/consumer_ram.expected | sed 's|/$$||'`;"; \
	for lim in accept_limit_forgotten accept_limit_blanket accept_limit_race accept_limit_latency ; do \
	  rm -f $(C_OUT)/seal_$$lim.c $(C_OUT)/seal_$$lim.o; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/seal_$$lim.c tests/seal/$$lim.exl >/dev/null 2>&1 \
	    || { echo "selfhost-seal: LIMIT CONTRACT BROKEN — tests/seal/$$lim.exl was REJECTED; a limit is a boundary the language states, not one it enforces"; exit 1; }; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/seal_$$lim.c -o $(C_OUT)/seal_$$lim.o \
	    || { echo "selfhost-seal: limit contract $$lim emits C that is not clean at -O2"; exit 1; }; \
	done; \
	rm -f $(C_OUT)/seal_inc.c $(C_OUT)/seal_inc.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/seal_inc.c tests/seal/accept_seal_builtin_include.exl >/dev/null 2>&1 \
	  || { echo "selfhost-seal: the sealed-builtin fixture was REJECTED"; exit 1; }; \
	grep -q '#include <string.h>' $(C_OUT)/seal_inc.c \
	  || { echo "selfhost-seal: a builtin used only INSIDE a region lost its libc include - the emitted C will not compile"; exit 1; }; \
	cc -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/seal_inc.c -o $(C_OUT)/seal_inc.o \
	  || { echo "selfhost-seal: the sealed-builtin C is not clean at the standard every fixture meets"; exit 1; }; \
	sig="$$sig a builtin used only inside a region keeps its include;"; \
	rm -f $(C_OUT)/seal_poc.c $(HOST_OUT)/seal_poc $(C_OUT)/seal_poc.out; \
	$(EXILC_BIN) --target host --c-out $(C_OUT)/seal_poc.c --link $(SYS_HOST) -o $(HOST_OUT)/seal_poc \
	   tests/seal/accept_seal_prelude_only_call.exl >/dev/null 2>&1; \
	test -x $(HOST_OUT)/seal_poc \
	  || { echo "selfhost-seal: a PRELUDE method called only inside a region did not BUILD - the dead-code query cannot see into a seal, so the definition was dropped from under its own call"; exit 1; }; \
	$(HOST_OUT)/seal_poc > $(C_OUT)/seal_poc.out 2>&1; \
	if ! diff -q tests/seal/accept_seal_prelude_only_call.expected $(C_OUT)/seal_poc.out >/dev/null; then \
	  echo "selfhost-seal: the sealed prelude call ran to the wrong value:"; \
	  diff tests/seal/accept_seal_prelude_only_call.expected $(C_OUT)/seal_poc.out | head -6; exit 1; fi; \
	sig="$$sig a prelude method called only inside a region survives dead-code removal, LINKED and RUN;"; \
	rm -f $(C_OUT)/seal_own.c $(HOST_OUT)/seal_own $(C_OUT)/seal_own.out; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/seal_own.c tests/seal/accept_seal_owner_freed.exl >/dev/null 2>&1 \
	  || { echo "selfhost-seal: the sealed-owner fixture was REJECTED"; exit 1; }; \
	sed -n '/^int main/,/^}/p' $(C_OUT)/seal_own.c | grep -q 'free_fn' \
	  || { echo "selfhost-seal: an owner created INSIDE a region is never freed - the drop walker has no arm for a seal, so the binding was never registered"; exit 1; }; \
	$(EXILC_BIN) --target host --c-out $(C_OUT)/seal_own_h.c --link $(SYS_HOST) -o $(HOST_OUT)/seal_own \
	   tests/seal/accept_seal_owner_freed.exl >/dev/null 2>&1; \
	test -x $(HOST_OUT)/seal_own || { echo "selfhost-seal: the sealed-owner fixture did not build"; exit 1; }; \
	$(HOST_OUT)/seal_own > $(C_OUT)/seal_own.out 2>&1; \
	if ! diff -q tests/seal/accept_seal_owner_freed.expected $(C_OUT)/seal_own.out >/dev/null; then \
	  echo "selfhost-seal: the sealed-owner fixture ran to the wrong value:"; \
	  diff tests/seal/accept_seal_owner_freed.expected $(C_OUT)/seal_own.out | head -6; exit 1; fi; \
	sig="$$sig an owner created inside a region is freed at its end, compiled and RUN;"; \
	test ! -e tests/seal/accept_limit_wrong_region.exl \
	  || { echo "selfhost-seal: the fifth limit is back in the corpus as an ACCEPT fixture - it was closed, and one place must answer whether it is open"; exit 1; }; \
	sig="$$sig four limits pinned as CONTRACTS, the fifth CLOSED and its shape now rejected in the ward corpus;"; \
	rm -f $(C_OUT)/seal_ret.c $(HOST_OUT)/seal_ret $(C_OUT)/seal_ret.out; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/seal_ret.c tests/seal/accept_seal_returns.exl >/dev/null 2>&1 \
	  || { echo "selfhost-seal: a seal whose body RETURNS was rejected — the region runs inline and unconditionally, so it answers for the enclosing fn's exhaustive-return check (port-only, the oracle cannot parse seal at all)"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/seal_ret $(C_OUT)/seal_ret.c $(SYS_HOST) \
	  || { echo "selfhost-seal: accept_seal_returns C is not clean at -O2"; exit 1; }; \
	$(HOST_OUT)/seal_ret > $(C_OUT)/seal_ret.out 2>&1; \
	if ! diff -q tests/seal/accept_seal_returns.expected $(C_OUT)/seal_ret.out >/dev/null; then \
	  echo "selfhost-seal: a returning seal region ran to the wrong value:"; \
	  diff tests/seal/accept_seal_returns.expected $(C_OUT)/seal_ret.out | head -6; exit 1; fi; \
	sig="$$sig a seal that RETURNS answers for its function (bare and inside an if arm), compiled and RUN;"; \
	for m in arm_return_after_seal arm_sibling_return accept_arm_seal arm_nested_returns \
	         try_propagation ; do \
	  rm -f $(C_OUT)/seal_$$m.c $(HOST_OUT)/seal_$$m $(C_OUT)/seal_$$m.out; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/seal_$$m.c tests/seal/$$m.exl >/dev/null 2>&1 \
	    || { echo "selfhost-seal: port rejected tests/seal/$$m.exl (a region in a match arm)"; exit 1; }; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/seal_$$m $(C_OUT)/seal_$$m.c $(SYS_HOST) \
	    || { echo "selfhost-seal: $$m C is not clean at -O2 (a spent or unassigned token reaches the seam)"; exit 1; }; \
	  $(HOST_OUT)/seal_$$m > $(C_OUT)/seal_$$m.out 2>&1; \
	  if ! diff -q tests/seal/$$m.expected $(C_OUT)/seal_$$m.out >/dev/null; then \
	    echo "selfhost-seal: $$m RAN unbalanced (the region's exit outlived the region):"; \
	    diff tests/seal/$$m.expected $(C_OUT)/seal_$$m.out | head -8; exit 1; fi; \
	done; \
	sig="$$sig a region in a diverging match arm does not leak its exit into the arm's return or into a sibling arm that never sealed, and try-propagation is gated rather than inherited;"; \
	nj=0; \
	for j in arm_break_in_seal arm_break_in_if_in_seal arm_break_in_seal_loop arm_break_in_seal_two_deep \
	         arm_break_in_seal_int_scrutinee arm_continue_in_seal break_in_seal_no_match arm_seal_without_break ; do \
	  test -s tests/seal/$$j.expected || { echo "selfhost-seal: MISSING/EMPTY tests/seal/$$j.expected"; exit 1; }; \
	  rm -f $(C_OUT)/seal_$$j.c $(HOST_OUT)/seal_$$j $(C_OUT)/seal_$$j.out; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/seal_$$j.c tests/seal/$$j.exl >/dev/null 2>&1 \
	    || { echo "selfhost-seal: port rejected tests/seal/$$j.exl (a jump in a region)"; exit 1; }; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/seal_$$j $(C_OUT)/seal_$$j.c $(SYS_HOST) \
	    || { echo "selfhost-seal: $$j C is not clean at -O2"; exit 1; }; \
	  $(HOST_OUT)/seal_$$j > $(C_OUT)/seal_$$j.out 2>&1; \
	  if ! diff -q tests/seal/$$j.expected $(C_OUT)/seal_$$j.out >/dev/null; then \
	    echo "selfhost-seal: $$j RAN to another count (a jump in a region left the C switch, not the loop):"; \
	    diff tests/seal/$$j.expected $(C_OUT)/seal_$$j.out | head -6; exit 1; fi; \
	  nj=$$((nj+1)); \
	done; \
	sig="$$sig a break in a region in a match arm leaves the loop, in $$nj fixtures with their controls, RUN;"; \
	nb=0; \
	for b in arm_bind_only_in_seal arm_bind_only_in_seal_in_while ; do \
	  test -f tests/seal/$$b.exl || { echo "selfhost-seal: MISSING tests/seal/$$b.exl"; exit 1; }; \
	  test -s tests/seal/$$b.expected || { echo "selfhost-seal: MISSING/EMPTY tests/seal/$$b.expected"; exit 1; }; \
	  rm -f $(C_OUT)/seal_$$b.c $(HOST_OUT)/seal_$$b $(C_OUT)/seal_$$b.out; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/seal_$$b.c tests/seal/$$b.exl >/dev/null 2>&1 \
	    || { echo "selfhost-seal: port rejected tests/seal/$$b.exl (a binding read in a region)"; exit 1; }; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/seal_$$b $(C_OUT)/seal_$$b.c $(SYS_HOST) \
	    || { echo "selfhost-seal: $$b C does not build (an arm's binding read only in a region was not declared)"; exit 1; }; \
	  $(HOST_OUT)/seal_$$b > $(C_OUT)/seal_$$b.out 2>&1; \
	  if ! diff -q tests/seal/$$b.expected $(C_OUT)/seal_$$b.out >/dev/null; then \
	    echo "selfhost-seal: $$b RAN to something else:"; \
	    diff tests/seal/$$b.expected $(C_OUT)/seal_$$b.out | head -6; exit 1; fi; \
	  nb=$$((nb+1)); \
	done; \
	sig="$$sig an arm's binding read only inside a region is declared, in $$nb fixtures, RUN;"; \
	for k in defer_in_seal seal_in_defer cross_nest ; do \
	  test -s tests/seal/$$k.golden || { echo "selfhost-seal: MISSING/EMPTY tests/seal/$$k.golden"; exit 1; }; \
	  rm -f $(C_OUT)/seal_$$k.c $(HOST_OUT)/seal_$$k $(C_OUT)/seal_$$k.out $(C_OUT)/seal_$$k.seq; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/seal_$$k.c tests/seal/$$k.exl >/dev/null 2>&1 \
	    || { echo "selfhost-seal: port rejected tests/seal/$$k.exl (defer x seal composition)"; exit 1; }; \
	  if [ ! -s $(C_OUT)/seal_$$k.c ]; then echo "selfhost-seal: EMPTY C for $$k (floor)"; exit 1; fi; \
	  sed -n '/sys_seal_enter();/,/^}/p' $(C_OUT)/seal_$$k.c | sed 's/^[ \t]*//' \
	    | grep -E 'sys_seal|printf' > $(C_OUT)/seal_$$k.seq; \
	  if ! diff -q tests/seal/$$k.golden $(C_OUT)/seal_$$k.seq >/dev/null; then \
	    echo "selfhost-seal: $$k ORDER changed (a defer body crossed the seam call, or a region moved):"; \
	    diff tests/seal/$$k.golden $(C_OUT)/seal_$$k.seq | head -10; exit 1; fi; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -o $(HOST_OUT)/seal_$$k $(C_OUT)/seal_$$k.c $(SYS_HOST) \
	    || { echo "selfhost-seal: $$k C is not clean C89 at -O2"; exit 1; }; \
	  $(HOST_OUT)/seal_$$k > $(C_OUT)/seal_$$k.out 2>&1; \
	  if ! diff -q tests/seal/$$k.expected $(C_OUT)/seal_$$k.out >/dev/null; then \
	    echo "selfhost-seal: $$k RAN in the wrong order (or left a region unbalanced):"; \
	    diff tests/seal/$$k.expected $(C_OUT)/seal_$$k.out | head -8; exit 1; fi; \
	done; \
	sig="$$sig defer x seal both ways and the seal->defer->seal crossing hold their ORDER in artifact and in execution;"; \
	rm -f $(C_OUT)/seal_theft.err; \
	$(EXILC_BIN) --target c --c-out /dev/null tests/seal/reject_sealed_theft.exl > $(C_OUT)/seal_theft.err 2>&1; \
	if [ $$? -eq 0 ]; then \
	  echo "selfhost-seal: a NON-OWNER sealed its way to a covered address (seal shadowed the sigil claim)"; exit 1; fi; \
	grep -q "belongs to resource 'Blitter', claimed by 'gfx'" $(C_OUT)/seal_theft.err \
	  || { echo "selfhost-seal: the sealed theft was rejected, but not by S2:"; head -2 $(C_OUT)/seal_theft.err; exit 1; }; \
	sig="$$sig a non-owner cannot seal its way past S2;"; \
	for q in exits nested amiga_callpath accept_seam_namesake blitter_setup consumer_ram \
	         defer_in_seal seal_in_defer cross_nest \
	         arm_return_after_seal arm_sibling_return accept_arm_seal arm_nested_returns \
	         accept_limit_forgotten accept_limit_blanket accept_limit_race accept_limit_latency \
	         try_propagation ; do \
	  rm -f $(C_OUT)/seal_q.msg; \
	  $(EXILC_BIN) --target c --c-out /dev/null tests/seal/$$q.exl 2>&1 | grep -v '^wrote ' > $(C_OUT)/seal_q.msg; \
	  if [ -s $(C_OUT)/seal_q.msg ]; then \
	    echo "selfhost-seal: tests/seal/$$q.exl is not DIAGNOSTIC-FREE (a seal must not make the linter blind):"; \
	    head -3 $(C_OUT)/seal_q.msg; exit 1; fi; \
	done; \
	sig="$$sig every accepting fixture DIAGNOSTIC-FREE."; \
	echo "selfhost-seal: clean —$$sig"

selfhost-sigil: $(EXILC_BIN)
	@test -s tests/sigil/ndk/mod.exl || { echo "selfhost-sigil: MISSING/EMPTY tests/sigil/ndk/mod.exl"; exit 1; }; \
	rm -f $(C_OUT)/sig_ok.c $(C_OUT)/sig_ok.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/sig_ok.c tests/sigil/accept_owner.exl >/dev/null 2>&1 \
	  || { echo "selfhost-sigil: port rejected the owner's own materialisation"; exit 1; }; \
	if [ ! -s $(C_OUT)/sig_ok.c ]; then echo "selfhost-sigil: EMPTY emitted C (floor)"; exit 1; fi; \
	if grep -qE 'Blitter|Sprite0' $(C_OUT)/sig_ok.c; then \
	  echo "selfhost-sigil: a sigil/claim leaked into the emitted C (zero-cost violated)"; exit 1; fi; \
	grep -q '\*gfx__bltsize = 64;' $(C_OUT)/sig_ok.c \
	  || { echo "selfhost-sigil: the owner's covered access did not emit (gate must not break the owner)"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/sig_ok.c -o $(C_OUT)/sig_ok.o \
	  || { echo "selfhost-sigil: emitted C is not clean C89 at -O2"; exit 1; }; \
	rm -f $(C_OUT)/sig_ab.c; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/sig_ab.c tests/sigil/accept_boundary.exl >/dev/null 2>&1 \
	  || { echo "selfhost-sigil: ACCEPT-probe — port REJECTED a boundary-adjacent materialisation (ranges are half-open)"; exit 1; }; \
	rm -f $(C_OUT)/sig_ow.c $(C_OUT)/sig_ow.o; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/sig_ow.c tests/sigil/accept_owner_ward.exl >/dev/null 2>&1 \
	  || { echo "selfhost-sigil: the OWNER's ward-field access was rejected (the gate must not break the owner)"; exit 1; }; \
	grep -q '(14675968UL + 88UL)) = 64;' $(C_OUT)/sig_ow.c \
	  || { echo "selfhost-sigil: the owner's ward-field access did not emit its volatile store"; exit 1; }; \
	cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/sig_ow.c -o $(C_OUT)/sig_ow.o \
	  || { echo "selfhost-sigil: owner ward-field C is not clean C89 at -O2"; exit 1; }; \
	for ok in accept_ndk_shape accept_delegation accept_ndk_ward accept_owner_descendant \
	          accept_limit_rawcast accept_delegation_by_a_pub_rune accept_limit_redelegation \
	          accept_limit_mint_narrow accept_limit_intra_owner ; do \
	  rm -f $(C_OUT)/sig_$$ok.c $(C_OUT)/sig_$$ok.o; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/sig_$$ok.c tests/sigil/$$ok.exl >/dev/null 2>&1 \
	    || { echo "selfhost-sigil: ACCEPT — port REJECTED tests/sigil/$$ok.exl"; exit 1; }; \
	  if grep -qE 'Blitter|Copper|Audio0' $(C_OUT)/sig_$$ok.c; then \
	    echo "selfhost-sigil: a sigil/claim leaked into the C of $$ok"; exit 1; fi; \
	  cc -O2 -ansi -pedantic -Wall -Werror -I src -c $(C_OUT)/sig_$$ok.c -o $(C_OUT)/sig_$$ok.o \
	    || { echo "selfhost-sigil: $$ok C is not clean C89 at -O2"; exit 1; }; \
	done; \
	grep -q 'volatile unsigned short \*gfx__lend_size(void)' $(C_OUT)/sig_accept_delegation.c \
	  || { echo "selfhost-sigil: the owner does not hand the handle out (delegation must cross the boundary as volatile T*)"; exit 1; }; \
	grep -q '\*r = 64;' $(C_OUT)/sig_accept_delegation.c \
	  || { echo "selfhost-sigil: the non-owner does not write THROUGH the borrowed handle (that is what delegation is)"; exit 1; }; \
	grep -q 'fx__burst(gfx__bltcon0);' $(C_OUT)/sig_accept_delegation.c \
	  || { echo "selfhost-sigil: attenuation at the call site did not emit (readwrite lent as write)"; exit 1; }; \
	grep -q '(14675968UL + 88UL)) = 64;' $(C_OUT)/sig_accept_ndk_ward.c \
	  || { echo "selfhost-sigil: the NDK ward field access did not emit at base+offset"; exit 1; }; \
	rm -f $(C_OUT)/sig_sa.c; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/sig_sa.c tests/sigil/accept_sigil_adjacent.exl >/dev/null 2>&1 \
	  || { echo "selfhost-sigil: ACCEPT-probe — port REJECTED two TOUCHING resources (S3 ranges are half-open on both sides)"; exit 1; }; \
	rm -f $(C_OUT)/sig_fa.c; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/sig_fa.c tests/sigil/accept_file_adjacent.exl >/dev/null 2>&1 \
	  || { echo "selfhost-sigil: ACCEPT-probe — port REJECTED a register file ending exactly at the resource's lower bound (half-open on the SPAN side)"; exit 1; }; \
	for row in \
	  "S2|reject_non_owner|address 0xDFF058 belongs to resource 'Blitter', claimed by 'gfx'" \
	  "S2-span|reject_span_below|address 0xDFF03E belongs to resource 'Blitter', claimed by 'gfx'" \
	  "claim|reject_unknown_claim|unknown resource 'Blittter'" \
	  "S2-ward|reject_ward_field|address 0xDFF058 belongs to resource 'Blitter', claimed by 'gfx'" \
	  "S2-wardfile|reject_ward_file_span|address 0xDFF038 belongs to resource 'Blitter', claimed by 'gfx'" \
	  "S2-file|reject_file_below|address 0xDFF038 belongs to resource 'Blitter', claimed by 'gfx'" \
	  "S1|reject_double_claim|resource 'Blitter' is already claimed by 'gfx'; 'sound' cannot claim it too" \
	  "S3|reject_sigil_overlap|resources 'Sprite0' [0xDFF140, 0xDFF148) and 'Other' [0xDFF144, 0xDFF150) overlap" \
	  "S5-empty|reject_empty_range|sigil 'Bad' has an EMPTY range [0xDFF080, 0xDFF080)" \
	  "S5-inv|reject_inverted_range|sigil 'Bad' has an INVERTED range [0xDFF05A, 0xDFF040)" \
	  "A-toplevel|reject_toplevel_rune|address 0xDFF058 belongs to resource 'Blitter', claimed by 'gfx'" \
	  "A-ndkward|reject_ndk_ward_outside|address 0xDFF058 belongs to resource 'Blitter', claimed by 'gfx'" ; do \
	  id=`echo "$$row" | cut -d'|' -f1`; fx=`echo "$$row" | cut -d'|' -f2`; msg=`echo "$$row" | cut -d'|' -f3`; \
	  rm -f $(C_OUT)/srow.c $(C_OUT)/srow.err; \
	  if $(EXILC_BIN) --target c --c-out $(C_OUT)/srow.c tests/sigil/$$fx.exl >/dev/null 2>$(C_OUT)/srow.err; then \
	    echo "selfhost-sigil: $$id — port ACCEPTED tests/sigil/$$fx.exl"; exit 1; fi; \
	  if [ ! -s $(C_OUT)/srow.err ]; then echo "selfhost-sigil: $$id empty diagnostic (floor)"; exit 1; fi; \
	  if grep -q 'internal:' $(C_OUT)/srow.err; then echo "selfhost-sigil: $$id is ICE-enforced, not a clean diagnostic"; exit 1; fi; \
	  grep -qF "$$msg" $(C_OUT)/srow.err \
	    || { echo "selfhost-sigil: $$id wrong message: `head -1 $(C_OUT)/srow.err`"; exit 1; }; \
	done; \
	rm -f $(C_OUT)/sig_eq_g.c $(C_OUT)/sig_eq_u.c; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/sig_eq_g.c tests/sigil/equality/gated.exl >/dev/null 2>&1 \
	  || { echo "selfhost-sigil: equality witness — the GATED half did not compile"; exit 1; }; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/sig_eq_u.c tests/sigil/equality/ungated.exl >/dev/null 2>&1 \
	  || { echo "selfhost-sigil: equality witness — the UNGATED half did not compile"; exit 1; }; \
	if [ ! -s $(C_OUT)/sig_eq_g.c ]; then echo "selfhost-sigil: equality witness EMPTY C (floor)"; exit 1; fi; \
	grep -q '\*gfx__bltsize = 64;' $(C_OUT)/sig_eq_g.c \
	  || { echo "selfhost-sigil: equality witness does not exercise a COVERED access"; exit 1; }; \
	if ! cmp -s $(C_OUT)/sig_eq_g.c $(C_OUT)/sig_eq_u.c; then \
	  echo "selfhost-sigil: a claim changed the emitted C:"; diff $(C_OUT)/sig_eq_g.c $(C_OUT)/sig_eq_u.c | head -6; exit 1; fi; \
	echo "selfhost-sigil: clean (owner materialises + uses, bare rune AND ward field; rejection table S1/S2 x5/S3/S5 x2/owner-gated x2 + unknown-claim; ACCEPT x12 (4 boundary/owner probes + NDK shape, delegation+attenuation, NDK ward, descendant module + the five limits) + artifact equality (gated == ungated, byte for byte); zero emission for sigil/claim; cc -Wall -Werror)"

# ===== The escape pass — the port's differential gate =====
#
# The escape pass emits no code: its entire observable behaviour is its
# diagnostics.  So the gate runs BOTH compilers over each probe and byte-compares
# the message (position included) — and over every example, where both must stay
# silent.  `escape_corpus` prints the first diagnostic in the oracle's format, or
# "escape: ok".
.PHONY: host-selfhost-escape selfhost-port-escape

host-selfhost-escape: src/escape_corpus.exl src/escape.exl src/typecheck.exl src/parser.exl src/loader.exl src/lexer.exl src/token.exl src/pos.exl src/ast.exl src/ir.exl src/error.exl $(SYS_HOST) $(EXILC_BIN)
	$(EXILC_BIN) --target host --c-out $(C_OUT)/selfhost_escape.c --link $(SYS_HOST) -o $(HOST_OUT)/selfhost_escape $<

# The programs on which the port's escape pass and the reference's disagree, on
# purpose.  The port's pass tells a parameter's address from what lies under it,
# follows what is stored into a container and read back out, keeps the
# first-level fields of a struct apart, treats a `str` as a borrow, and counts
# every argument of a callee it cannot see - a function pointer, a field, a
# closure - as what its result may carry; the reference does none of that.  Both sides of every fixture are pinned:
#   refuse_*  the port refuses with exactly the line in .expected and writes no
#             C; the reference accepts it and writes C
#   accept_*  the port builds it and its run prints .expected; the reference
#             refuses it, in its escape words
#   .reference  the reference's side, captured: `accepts` (and `asan
#             stack-use-after-return` where its program reads a dead frame), or
#             `refuses` and its first error line
# A fixture whose reference side moves is a divergence that closed: it belongs
# in tests/escape, where the two must agree.
.PHONY: selfhost-escape-divergence
ESCDIV_WORDS := embeds the address of a local binding
# Programs the reference accepts whose run reads a dead frame: a refusal of the
# port's that has no reference line to compare against carries its reason here.
ESCDIV_ASAN := refuse_149_fn_pointer_parameter refuse_149_fn_pointer_field refuse_149_closure \
  refuse_174_address_of_pattern_binding refuse_174_pattern_binding_through_identity \
  refuse_174_pattern_binding_method_returns_self
selfhost-escape-divergence: $(EXILC_BIN)
	@$(CAPTURE) check escape-divergence || exit 1; \
	nr=0; na=0; fail=0; \
	ls tests/escape-divergence/*.exl >/dev/null 2>&1 || { echo "selfhost-escape-divergence: MISSING tests/escape-divergence fixtures"; exit 1; }; \
	for f in tests/escape-divergence/*.exl; do \
	  b=`basename $$f .exl`; exp=tests/escape-divergence/$$b.expected; ref=tests/escape-divergence/$$b.reference; \
	  test -s $$exp || { echo "selfhost-escape-divergence: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  rm -f $(C_OUT)/ed_p.c $(C_OUT)/ed_p.err $(C_OUT)/ed_p_host.c $(C_OUT)/ed_run.txt $(HOST_OUT)/ed_p; \
	  case "$$b" in \
	    refuse_*) \
	      nr=$$((nr+1)); \
	      test "`head -1 $$ref`" = accepts || { echo "selfhost-escape-divergence: $$b - the reference refuses it now, so the divergence closed; it belongs in tests/escape"; fail=1; continue; }; \
	      $(EXILC_BIN) --target c --c-out $(C_OUT)/ed_p.c $$f >/dev/null 2>$(C_OUT)/ed_p.err; \
	      test ! -f $(C_OUT)/ed_p.c || { echo "selfhost-escape-divergence: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/ed_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-escape-divergence: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    accept_*) \
	      na=$$((na+1)); \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-escape-divergence: $$b - the reference accepts it now, so the divergence closed; it belongs in tests/escape"; fail=1; continue; }; \
	      sed -n 2p $$ref | grep -q '$(ESCDIV_WORDS)' || { echo "selfhost-escape-divergence: $$b - the reference refuses it for another reason: `sed -n 2p $$ref`"; fail=1; continue; }; \
	      $(EXILC_BIN) --target host --c-out $(C_OUT)/ed_p_host.c --link $(SYS_HOST) -o $(HOST_OUT)/ed_p $$f >/dev/null 2>&1; \
	      test -x $(HOST_OUT)/ed_p || { echo "selfhost-escape-divergence: $$b - the port did not build it"; fail=1; continue; }; \
	      $(HOST_OUT)/ed_p > $(C_OUT)/ed_run.txt 2>&1; \
	      cmp -s $(C_OUT)/ed_run.txt $$exp || { echo "selfhost-escape-divergence: $$b - OUTPUT"; diff $$exp $(C_OUT)/ed_run.txt | head -4; fail=1; }; \
	      ;; \
	    *) echo "selfhost-escape-divergence: $$b has no class prefix (refuse_ or accept_) - nothing would walk it"; fail=1;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/ed_p.c $(C_OUT)/ed_p_host.c $(HOST_OUT)/ed_p; \
	if [ $$nr -lt 1 ] || [ $$na -lt 1 ]; then echo "selfhost-escape-divergence: $$nr refuse_ and $$na accept_ fixtures - each direction needs one"; exit 1; fi; \
	asan=""; \
	for w in $(ESCDIV_ASAN); do \
	  test -f tests/escape-divergence/$$w.exl || { echo "selfhost-escape-divergence: MISSING the witness tests/escape-divergence/$$w.exl"; exit 1; }; \
	  grep -qx 'asan stack-use-after-return' tests/escape-divergence/$$w.reference \
	    || { echo "selfhost-escape-divergence: $$w - the reference's program no longer reads a dead frame under AddressSanitizer, by its capture"; exit 1; }; \
	  asan="$$asan $$w"; \
	done; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-escape-divergence: clean ($$nr refused by the port with its line pinned while the reference writes C, $$na built and run by the port while the reference refuses in its escape words; under AddressSanitizer the reference's$$asan read a dead frame)"; \
	else exit 1; fi

# The programs on which the port's ownership and the reference's disagree, on
# purpose.  The port moves an array of owners, as it moves any owner, and refuses
# to move an owner out of one of its elements; the reference copies both and
# releases the storage twice.  The port refuses a tuple that holds an owner, and
# releases what a `let ... else` with several bindings hands over when one of them
# is moved on (bindings only read are views since round B, in tests/letview); the reference
# leaks or frees twice.  The port also takes an array of a generic instance,
# which the reference refuses after naming its element type two ways.  Both
# sides of every fixture are pinned:
#   moves_*   both write C; the port's program runs clean under AddressSanitizer,
#             prints .expected and ends at alloc-balance 0; the reference's
#             frees twice - or leaks, for a fixture named in OWNDIV_LEAKS
#   refuse_*  the port refuses with exactly the line in .expected and writes no
#             C; the reference writes C whose program frees twice - or leaks, in
#             OWNDIV_LEAKS
#   rule_*    the port refuses with exactly the line in .expected, by an
#             ownership rule alone; the reference writes C whose program runs
#             clean
#   owns_*    both write C and both programs run clean to alloc-balance 0, the
#             port's printing .expected; the C differs, because the port releases
#             an array where the aggregate holding it dies and the reference
#             where the binding it was built in does - the same C means the
#             divergence closed, and the fixture belongs in tests/xprod
# A leak is read from OWNDIV_BALANCE, a default allocator that counts its blocks
# and prints the balance at exit - LeakSanitizer counts a block a stack slot
# still names as reachable, and that depends on the compiler that built it.
#   accept_*  the port builds it, its program runs clean and prints .expected;
#             the reference refuses it in OWNDIV_WORDS, or in the words of a
#             NAME.words beside it (#158's faces in a field, found by #235)
#   reworded_* both refuse: the port with exactly the line in .expected, as a
#             moved array; the reference in OWNDIV_REWORDED, as one it drops
#   relined_* both refuse, in other lines: the port with exactly the line in
#             .expected, the reference in the words of the NAME.words beside it
#             (#411: an inner value's arms where the reference splits the
#             statement's branches)
# A fixture whose reference side moves is a divergence that closed: it belongs
# with the fixtures where the two must agree.
#   .reference  the reference's side, captured: `refuses` and its first error line,
#             or `accepts`, the md5 of its C, its program's exit and first
#             AddressSanitizer report, and the balance OWNDIV_BALANCE prints
.PHONY: selfhost-owner-divergence
OWNDIV_WORDS := but initializer has type [Vec_i32; 2]
OWNDIV_REWORDED := is auto-dropped before deferred code runs
OWNDIV_BALANCE := tests/ownerdiv/alloc_balance_stub.c
OWNDIV_UAF := moves_178_struct_outlives_its_array
OWNDIV_LEAKS := refuse_156_tuple_returned_from_call refuse_156_tuple_in_struct_field \
  refuse_155_tuple_copied_twice refuse_156_tuple_let_in_loop refuse_156_tuple_let_annotation \
  refuse_156_tuple_parameter refuse_156_tuple_type_argument refuse_156_tuple_alias \
  refuse_156_tuple_with_owning_enum refuse_156_nested_tuple refuse_156_generic_function_tuple \
  refuse_156_generic_struct_tuple_field refuse_156_tuple_in_enum_payload \
  moves_156_let_else_one_owner_returned
selfhost-owner-divergence: $(EXILC_BIN)
	@$(CAPTURE) check owner-divergence || exit 1; \
	nm=0; nr=0; na=0; nw=0; nu=0; no=0; nx=0; ndf=0; nlk=0; nuf=0; fail=0; \
	ls tests/ownerdiv/*.exl >/dev/null 2>&1 || { echo "selfhost-owner-divergence: MISSING tests/ownerdiv fixtures"; exit 1; }; \
	test -s $(OWNDIV_BALANCE) || { echo "selfhost-owner-divergence: MISSING/EMPTY $(OWNDIV_BALANCE)"; exit 1; }; \
	for w in $(OWNDIV_LEAKS) $(OWNDIV_UAF); do \
	  test -f tests/ownerdiv/$$w.exl || { echo "selfhost-owner-divergence: MISSING tests/ownerdiv/$$w.exl, named in OWNDIV_LEAKS or OWNDIV_UAF"; exit 1; }; \
	done; \
	for f in tests/ownerdiv/*.exl; do \
	  b=`basename $$f .exl`; exp=tests/ownerdiv/$$b.expected; ref=tests/ownerdiv/$$b.reference; \
	  test -s $$exp || { echo "selfhost-owner-divergence: MISSING/EMPTY $$exp - a gate comparing against nothing reads as clean"; fail=1; continue; }; \
	  rm -f $(C_OUT)/od_p.c $(C_OUT)/od_p.err $(C_OUT)/od_p.txt $(HOST_OUT)/od_p $(HOST_OUT)/od_pb; \
	  case "$$b" in \
	    moves_*|refuse_*|rule_*|owns_*) \
	      test "`head -1 $$ref`" = accepts || { echo "selfhost-owner-divergence: $$b - the reference refuses it now, so the divergence closed: `sed -n 2p $$ref`"; fail=1; continue; }; \
	      case "$$b" in \
	        rule_*|owns_*) \
	          if [ "`sed -n 3,5p $$ref | tr '\n' ' '`" != "exit 0 sanitizer none alloc-balance 0 " ]; then echo "selfhost-owner-divergence: $$b - the reference's program no longer runs clean: `sed -n 3,5p $$ref | tr '\n' ' '`"; fail=1; continue; fi; \
	          ;; \
	        *) \
	          if echo " $(OWNDIV_UAF) " | grep -q " $$b "; then \
	            grep -qx 'sanitizer heap-use-after-free' $$ref \
	              || { echo "selfhost-owner-divergence: $$b - the reference's program no longer reads freed memory: `sed -n 4p $$ref`"; fail=1; continue; }; \
	            nuf=$$((nuf+1)); \
	          elif echo " $(OWNDIV_LEAKS) " | grep -q " $$b "; then \
	            case "`sed -n 5p $$ref`" in "alloc-balance "[1-9]*) ;; \
	              *) echo "selfhost-owner-divergence: $$b - the reference's program no longer leaks: '`sed -n 5p $$ref`'"; fail=1; continue;; esac; \
	            nlk=$$((nlk+1)); \
	          else \
	            grep -qx 'sanitizer attempting double-free' $$ref \
	              || { echo "selfhost-owner-divergence: $$b - the reference's program no longer frees twice: `sed -n 4p $$ref`"; fail=1; continue; }; \
	            ndf=$$((ndf+1)); \
	          fi; \
	          ;; \
	      esac; \
	      ;; \
	    accept_*) \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-owner-divergence: $$b - the reference accepts it now, so the divergence closed"; fail=1; continue; }; \
	      words='$(OWNDIV_WORDS)'; \
	      if [ -f tests/ownerdiv/$$b.words ]; then words=`cat tests/ownerdiv/$$b.words`; \
	        test -n "$$words" || { echo "selfhost-owner-divergence: $$b - EMPTY tests/ownerdiv/$$b.words - a reference that refuses for any reason would read as clean"; fail=1; continue; }; fi; \
	      sed -n 2p $$ref | grep -qF "$$words" || { echo "selfhost-owner-divergence: $$b - the reference refuses it for another reason: `sed -n 2p $$ref`"; fail=1; continue; }; \
	      ;; \
	    reworded_*) \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-owner-divergence: $$b - the reference accepts it now"; fail=1; continue; }; \
	      sed -n 2p $$ref | grep -qF '$(OWNDIV_REWORDED)' || { echo "selfhost-owner-divergence: $$b - the reference refuses it in other words: `sed -n 2p $$ref`"; fail=1; continue; }; \
	      ;; \
	    relined_*) \
	      test "`head -1 $$ref`" = refuses || { echo "selfhost-owner-divergence: $$b - the reference accepts it now"; fail=1; continue; }; \
	      test -s tests/ownerdiv/$$b.words || { echo "selfhost-owner-divergence: $$b - MISSING/EMPTY tests/ownerdiv/$$b.words - a reference that refuses for any reason would read as clean"; fail=1; continue; }; \
	      words=`cat tests/ownerdiv/$$b.words`; \
	      sed -n 2p $$ref | grep -qF "$$words" || { echo "selfhost-owner-divergence: $$b - the reference refuses it in other words: `sed -n 2p $$ref`"; fail=1; continue; }; \
	      test "`cat $$exp`" != "`sed -n 2p $$ref`" || { echo "selfhost-owner-divergence: $$b - .expected is the reference's line: no divergence"; fail=1; continue; }; \
	      ;; \
	    *) echo "selfhost-owner-divergence: $$b has no class prefix (moves_, refuse_, rule_, owns_, accept_, reworded_ or relined_) - nothing would walk it"; fail=1; continue;; \
	  esac; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/od_p.c $$f >/dev/null 2>$(C_OUT)/od_p.err; \
	  case "$$b" in \
	    refuse_*|rule_*|reworded_*|relined_*) \
	      case "$$b" in refuse_*) nr=$$((nr+1));; rule_*) nu=$$((nu+1));; relined_*) nx=$$((nx+1));; *) nw=$$((nw+1));; esac; \
	      test ! -f $(C_OUT)/od_p.c || { echo "selfhost-owner-divergence: $$b - the port wrote C for a program it must refuse"; fail=1; continue; }; \
	      got=`grep -m1 'error:' $(C_OUT)/od_p.err`; want=`cat $$exp`; \
	      if [ "$$got" != "$$want" ]; then \
	        echo "selfhost-owner-divergence: $$b - the port's line"; echo "  want: $$want"; echo "  got:  $$got"; fail=1; fi; \
	      ;; \
	    *) \
	      case "$$b" in moves_*) nm=$$((nm+1));; owns_*) no=$$((no+1));; *) na=$$((na+1));; esac; \
	      test -s $(C_OUT)/od_p.c || { echo "selfhost-owner-divergence: $$b - the port refused it: `grep -m1 'error:' $(C_OUT)/od_p.err`"; fail=1; continue; }; \
	      case "$$b" in owns_*) \
	        test "c `md5sum < $(C_OUT)/od_p.c | cut -c1-32`" != "`sed -n 2p $$ref`" || { echo "selfhost-owner-divergence: $$b - the port's C is the reference's now, so the divergence closed; it belongs in tests/xprod"; fail=1; continue; };; \
	      esac; \
	      cc -g -fsanitize=address -I src -w -o $(HOST_OUT)/od_p $(C_OUT)/od_p.c $(SYS_HOST) \
	        || { echo "selfhost-owner-divergence: $$b - the port's C does not build under AddressSanitizer"; fail=1; continue; }; \
	      ASAN_OPTIONS=detect_leaks=0 $(HOST_OUT)/od_p > $(C_OUT)/od_p.txt 2>&1 \
	        || { ! grep -q 'AddressSanitizer failed to allocate' $(C_OUT)/od_p.txt || { echo "selfhost-owner-divergence: AddressSanitizer cannot map its shadow memory under a virtual-memory limit (ulimit -v); run this gate without one"; exit 1; }; echo "selfhost-owner-divergence: $$b - the port's program fails under AddressSanitizer: `grep -m1 'Sanitizer' $(C_OUT)/od_p.txt`"; fail=1; continue; }; \
	      cmp -s $(C_OUT)/od_p.txt $$exp || { echo "selfhost-owner-divergence: $$b - OUTPUT"; diff $$exp $(C_OUT)/od_p.txt | head -4; fail=1; continue; }; \
	      cc -I src -w -o $(HOST_OUT)/od_pb $(C_OUT)/od_p.c $(OWNDIV_BALANCE) \
	        || { echo "selfhost-owner-divergence: $$b - the port's C does not build over the counting allocator"; fail=1; continue; }; \
	      pbal=`$(HOST_OUT)/od_pb 2>/dev/null | grep '^alloc-balance ' | tail -1`; \
	      [ "$$pbal" = "alloc-balance 0" ] || { echo "selfhost-owner-divergence: $$b - the port's program does not release everything: '$$pbal'"; fail=1; }; \
	      ;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/od_p.c $(C_OUT)/od_p.txt $(HOST_OUT)/od_p $(HOST_OUT)/od_pb; \
	if [ $$nm -lt 1 ] || [ $$nr -lt 1 ] || [ $$nu -lt 1 ] || [ $$no -lt 1 ] || [ $$na -lt 1 ] || [ $$nw -lt 1 ] || [ $$nx -lt 1 ]; then echo "selfhost-owner-divergence: $$nm moves_, $$nr refuse_, $$nu rule_, $$no owns_, $$na accept_, $$nw reworded_ and $$nx relined_ fixtures - each class needs one"; exit 1; fi; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-owner-divergence: clean ($$nm moved by the port and run clean under AddressSanitizer to alloc-balance 0, $$nr refused by the port with its line pinned - across those $$((nm+nr)) the reference's program frees twice on $$ndf, leaks on $$nlk and reads freed memory on $$nuf; $$nu refused by an ownership rule alone where the reference's program runs clean, $$no run clean by both to alloc-balance 0 with the port's C releasing where the aggregate dies, $$na built and run clean by the port to alloc-balance 0 while the reference refuses in its own words, $$nw refused by both with the port's line pinned as a moved array and the reference's words as a dropped one, $$nx refused by both in other lines with the port's pinned and the reference's words beside it)"; \
	else exit 1; fi

# The escape pass holds its borrow list to the summaries its fixpoint computes,
# and a disagreement is the compiler's fault.  Nothing a user writes can reach
# it, so this builds a compiler whose list lost one entry and asks what it says:
# it must abort naming the method, and write no C - a mute abort reads as a
# check that never fired.  The real compiler takes the same program.
.PHONY: selfhost-borrow-list-ice
BLICE_INPUT := tests/xprod/c77_slice_length_method.exl
BLICE_ENTRY := mangled_has_prefix("Vec__as_slice", m) { return true; }
selfhost-borrow-list-ice: $(EXILC_BIN)
	@test -s $(BLICE_INPUT) || { echo "selfhost-borrow-list-ice: MISSING $(BLICE_INPUT)"; exit 1; }; \
	rm -rf $(C_OUT)/bl; mkdir -p $(C_OUT)/bl/src; rm -f $(HOST_OUT)/bl_exilc; \
	cp src/*.exl $(C_OUT)/bl/src/; \
	grep -qF '$(BLICE_ENTRY)' $(C_OUT)/bl/src/escape.exl || { echo "selfhost-borrow-list-ice: MISSING the list entry the perturbation removes"; exit 1; }; \
	grep -vF '$(BLICE_ENTRY)' src/escape.exl > $(C_OUT)/bl/src/escape.exl; \
	! grep -qF '$(BLICE_ENTRY)' $(C_OUT)/bl/src/escape.exl || { echo "selfhost-borrow-list-ice: the entry is still there"; exit 1; }; \
	$(EXILC_BIN) --target host --c-out $(C_OUT)/bl/exilc.c --link $(SYS_HOST) -o $(HOST_OUT)/bl_exilc $(C_OUT)/bl/src/exilc.exl >/dev/null 2>&1; \
	test -x $(HOST_OUT)/bl_exilc || { echo "selfhost-borrow-list-ice: the perturbed compiler did not build"; exit 1; }; \
	rm -f $(C_OUT)/bl/ok.c $(C_OUT)/bl/bad.c; \
	$(EXILC_BIN) --target c --c-out $(C_OUT)/bl/ok.c $(BLICE_INPUT) >/dev/null 2>&1; \
	test -s $(C_OUT)/bl/ok.c || { echo "selfhost-borrow-list-ice: the real compiler refused $(BLICE_INPUT) - the control is gone"; exit 1; }; \
	( ulimit -c 0; $(HOST_OUT)/bl_exilc --target c --c-out $(C_OUT)/bl/bad.c $(BLICE_INPUT) ) >/dev/null 2>$(C_OUT)/bl/err; rc=$$?; \
	[ $$rc -ne 0 ] || { echo "selfhost-borrow-list-ice: the perturbed compiler exited 0 - the check did not fire"; exit 1; }; \
	test ! -f $(C_OUT)/bl/bad.c || { echo "selfhost-borrow-list-ice: the perturbed compiler wrote C"; exit 1; }; \
	grep -q "internal: the escape pass's borrow list and its summaries disagree about 'Vec__as_slice" $(C_OUT)/bl/err \
	  || { echo "selfhost-borrow-list-ice: exit $$rc without the words - an abort that says nothing reads as a check that never fired:"; head -2 $(C_OUT)/bl/err; exit 1; }; \
	rm -rf $(C_OUT)/bl; rm -f $(HOST_OUT)/bl_exilc; \
	echo "selfhost-borrow-list-ice: clean (a compiler whose borrow list lost Vec::as_slice aborts with exit $$rc naming it and writes no C; the real one takes the same program)"

selfhost-port-escape: host-selfhost-escape $(EXILC_BIN)
	@$(CAPTURE) check port-escape port-escape-examples || exit 1; \
	fail=0; n=0; \
	for f in $(patsubst %,examples/%.exl,$(EXAMPLE_NAMES)) tests/escape/*.exl; do \
	  case $$f in examples/*) cap=tests/golden/escape/`basename $$f .exl`.reference; \
	    if $(call capture_dropped,tests/golden/escape/capture.keys,`basename $$f .exl`); then continue; fi;; \
	    *) cap=$${f%.exl}.reference;; esac; \
	  n=$$((n+1)); \
	  port=$$(echo $$f | $(HOST_OUT)/selfhost_escape 2>&1 | head -1); \
	  orac=`sed -n 2p $$cap`; \
	  rm -f $(C_OUT)/escgate_x.c; \
	  viax=$$($(EXILC_BIN) --target c --c-out $(C_OUT)/escgate_x.c $$f 2>&1 \
	          | grep -m1 'embeds the address\|use of borrow' || echo 'escape: ok'); \
	  if [ "$$viax" != "$$orac" ]; then \
	    fail=$$((fail+1)); echo "selfhost-port-escape: DIVERGE through $(EXILC_BIN) $$f"; \
	    echo "  port:   $$viax"; echo "  oracle: $$orac"; continue; \
	  fi; \
	  if [ -z "$$port" ]; then \
	    fail=$$((fail+1)); echo "selfhost-port-escape: EMPTY port line for $$f"; \
	  elif [ "$$port" != "$$orac" ]; then \
	    fail=$$((fail+1)); echo "selfhost-port-escape: DIVERGE $$f"; \
	    echo "  port:   $$port"; echo "  oracle: $$orac"; \
	  fi; \
	done; \
	rm -f $(C_OUT)/escgate_x.c; \
	want=$(call tracked_present,tests/escape/*.exl); \
	if [ $$n -lt $$want ]; then echo "selfhost-port-escape: walked $$n files, fewer than the $$want tracked escape fixtures"; exit 1; fi; \
	echo "selfhost-port-escape: $$((n-fail))/$$n agree on the whole line, position included, through the escape root and $(EXILC_BIN); $$fail diverge"; \
	[ $$fail -eq 0 ]

# ===== feature cross-product =====
#
# The self-host proof and the corpus are both correlated with the port's own
# blind spots: exilc's source declares no generic type, no generic fn and no
# trait of its own (it consumes the prelude's heavily), and the examples
# demonstrate features one at a time.  Every bug of the module-generics family
# lived in a CROSSING neither of them touched.  This gate is the foreign
# fixture set: one program per pair of features, checked for build status, run
# output and byte-exact C.
#
# A fixture needing a C companion (an allocator bridge, say) gets
# `tests/xprod/<name>_stub.c`, linked automatically — the same convention the
# examples use.
#
# Named, not globbed — and the list is deliberately short of the cells that do
# NOT agree yet; those are named in the worklog with their repro, not silently
# absent.  `c13_bare_lambda_to_bound` used to live here as a known divergence
# kept for the fabrication scan (the port wrongly accepted it, so it emitted C);
# bound conformance now rejects it, so it moved to src/tc_errors as a parity
# fixture.  c23 is the marker-trait acceptance twin of that closure — an empty
# `impl Marker for P {}` satisfying a `<T: Marker>` bound.
#
# XPROD_RELEASED names the fixtures holding an enum whose payload owns, which
# the port releases by its tag and the reference never does (#128): the port's
# C, struck of its __drop_enum_ glue (DROP_ENUM_GLUE), must be the reference's
# byte for byte, and must have the glue - a fixture whose port C has none is
# red, as is one naming __drop_enum_ anywhere else. Its run prints what the
# reference's prints, but where the reference's ends at a balance above zero
# (its stub counts the blocks) the port's ends at `alloc-balance 0`. One whose
# answer is written by hand - its `// answer:` lines, the C the port's (#531) -
# is held to that and is not named here.
XPROD_RELEASED := option_of_arena_only_none
XPROD_FIXTURES :=generic_instance_of_a_pointer_breaks_no_cycle vec_of_itself_is_no_cycle \
                  let_else_head_of_a_module_enum let_else_head_of_a_user_generic_instance \
                  let_else_root_head_beside_a_module_namesake let_else_in_a_generic_fn \
                  let_else_in_a_module_bare_head let_else_foreign_head_in_an_uncalled_generic_fn \
                  trait_default_named_main_in_a_module \
                  alias_named_f32 alias_named_like_a_builtin_but_capitalised \
                  for_variable_named_like_a_c_keyword for_iter_variable_named_like_a_c_keyword \
                  with_name_named_like_a_c_keyword enum_variant_named_like_a_c_keyword \
                  struct_named_like_a_c_keyword enum_named_like_a_c_keyword const_named_like_a_c_keyword \
                  module_named_like_a_c_keyword method_named_like_a_c_keyword \
                  trait_method_named_like_a_c_keyword trait_named_like_a_c_keyword \
                  type_alias_named_like_a_c_keyword type_parameter_named_like_a_c_keyword \
                  module_fn_named_like_a_c_keyword view_case_named_like_a_c_keyword \
                  binding_named_like_a_c_keyword_in_an_uninstantiated_generic_fn \
                  extern_struct_field_named_like_a_c_keyword extern_type_named_like_a_c_keyword \
                  integer_literal_63_bit_edges generic_aggregate_fields generic_fields_recovered_from_instance large_integer_literals pattern_binding_buffers minted_name_counters c01_trait_in_mod c02_trait_top_impl_in_mod \
                  c04_trait_impl_for_generic c05_generic_fn_bound \
                  c07_generic_in_generic c10_generic_ty_in_mod_with_impl \
                  c11_trait_generic_both_in_mod \
                  c12_closure_capture_annotated \
                  c14_enum_generic_in_mod_match_outside \
                  c16_generic_fn_over_generic_type c17_tuple_param_inference \
                  c18_relative_path_in_middle_module \
                  c19_callee_tparam_shadows_caller \
                  c20_own_param_in_generic_struct c21_generic_owner_nested_in_owner \
                  c22_capture_untyped_let c23_marker_bound_satisfied \
                  c24_generic_impl_method_tparams \
                  c25_mono_impl_method_tparams \
                  c26_generic_impl_plain_method \
                  c27_method_arg_autoref \
                  c28_generic_method_arg_autoref \
                  c29_generic_impl_mono_slot_autoref \
                  c30_binop_operand_order \
                  c31_binop_operand_order_annotated \
                  c32_assoc_slot_autoref \
                  c33_assoc_slot_generic_method \
                  c34_self_in_impl_signature \
                  c35_self_under_pointer_chain \
                  c36_void_call_in_statement_position \
                  c37_orelse_void_in_statement \
                  c38_or_pattern_wildcard_covers \
                  c39_variant_constructors_accepted \
                  c40_generic_struct_variant \
                  c41_variant_field_order \
                  c42_debug_printer_in_module \
                  c43_debug_generic_annotated \
                  c44_debug_generic_in_module \
                  c45_debug_generic_two_instances \
                  c46_debug_generic_struct \
                  c47_debug_fields_all_debugable \
                  c48_debug_name_shared_across_scopes \
                  c49_type_name_resolves_by_scope \
                  c50_generic_type_name_by_scope \
                  c51_nested_module_parent_struct_literal \
                  c52_nested_module_parent_enum_ctor \
                  c53_nested_module_parent_fn_call \
                  c54_nested_module_parent_static_method \
                  c55_nested_module_parent_pattern \
                  c56_scope_walk_picks_the_kind \
                  c57_field_only_instance_keeps_its_args \
                  c58_generic_enum_as_a_struct_field \
                  c59_variant_payload_is_an_instance \
                  c60_debug_enum_over_a_generic_payload \
                  c61_nested_printer_emission_order \
                  c62_enum_container_follows_its_payload \
                  c63_self_referential_generic_struct \
                  c64_enum_application_as_a_type_argument \
                  c65_generic_cycle_two_ways \
                  c66_generic_cycle_of_three \
                  c67_enum_cycle_demanded_by_annotation \
                  c68_enum_cycle_demanded_by_inference \
                  c69_enum_cycle_demanded_by_argument \
                  c70_call_shapes_its_arguments \
                  c71_variant_infers_from_its_payload \
                  c72_assoc_sig_substituted \
                  c73_assoc_generic_impl_binding \
                  c74_prelude_iterator_conforms \
                  c75_module_impl_conforms \
                  c76_prelude_table_traits_conform \
                  c77_slice_length_method \
                  arm_generic_payload \
                  enum_match_no_collision \
                  trait_default_sig_assoc trait_default_body_assoc \
                  trait_default_assoc_in_app trait_default_assoc_ptr \
                  trait_default_assoc_app_called trait_default_assoc_app_uncalled \
                  trait_default_assoc_enum_called trait_default_assoc_enum_uncalled \
                  trait_default_generic_impl trait_default_generic_impl_assoc \
                  trait_default_concrete_impl \
                  type_alias_generic type_alias_of_alias type_alias_plain \
                  nested_instance_order \
                  field_chain_pulls_allocator \
                  field_instance_names_nested \
                  unused_enum_stays_dropped \
                   extern_var_index_assign \
                   arm_let_mut_tuple \
                   lift_array_of_struct_lits lift_array_repeat_struct_lit \
                   lift_tuple_with_struct_lit lift_new_struct_with_struct_lit_field \
                   lift_new_enum_with_struct_lit_arg lift_fnptr_field_call_if_arg \
                   derive_field_dispatch derive_clone_enum derive_debug_fields \
                   eq_default_ne derive_after_closures derive_debug_empty_struct \
                   module_signatures_from_outside static_generic_methods \
                   callee_signature_own_tparams module_trait_defaults \
                   trait_path_picks_the_declaration trait_default_signature_in_impl_module \
                   visibility_scope_of_a_method signature_return_registers_first \
                   type_param_name_shared_with_types impl_phase_before_signatures \
                   method_signatures_impl_by_impl iterator_footprint_at_its_impl \
                   let_else_return_live_owner defer_consumes_then_return \
                   with_body_trailing_statement let_else_defer \
                   discarded_values_with_effect continue_in_match_arm \
                   array_of_strings_released array_of_owning_structs_released \
                   array_of_strings_returned array_element_of_string_borrowed \
                   tuple_of_plain_values_destructured_and_copied tuple_with_str_member \
                   tuple_with_borrow_member owner_keyed_map_pairs_destructured \
                   let_else_two_owners_each_consumed let_else_one_owner \
                   plain_let_of_returned_owner plain_let_moves_owner \
                   move_mark_borrowed_then_consumed move_mark_stays_with_its_module \
                   closure_in_arm closure_in_arm_value closure_in_else_body \
                   closure_in_if_value closure_in_letelse_value closure_in_tuple_let \
                   closure_in_for_body closure_two_lambdas_scrutinee_and_arm closure_two_lambdas_cond_and_branch \
                   closure_two_lambdas_both_branches closure_two_lambdas_two_arms closure_in_with_body \
                   closure_in_if_stmt_body closure_two_lambdas_arm_and_after closure_in_for_body_const_arg \
                   closure_in_with_body_const_arg closure_control_plain closure_in_while_body \
                   closure_in_defer_body closure_order_binop_operands closure_order_index_store \
                   closure_order_if_three closure_order_while_cond_body closure_order_for_range_body \
                   closure_order_with_target_body closure_order_letelse_value_else closure_order_field_store_index_target \
                   closure_order_enum_tuple_args closure_order_orelse closure_order_method_receiver_args \
                   closure_order_struct_base closure_order_store_through_pointer closure_order_index_expr \
                   closure_order_letelse_value_and_else defer_body_inner_loop_break defer_body_inner_for_continue \
                   enum_payload_allocator_never_built option_of_allocator_only_none option_of_arena_only_none \
                   generic_struct_string_field_never_built generic_enum_string_payload_never_built \
                   for_bounds_lifted_lower_first for_bounds_closures_lifted_lower_first for_inclusive_bounds_lifted_lower_first \
                   for_nested_bounds_lifted_in_order for_in_arm_bounds_lifted_lower_first for_in_defer_bounds_lifted_lower_first \
                   for_in_while_with_lifted_cond for_lower_bound_alone_lifts for_returning_from_body for_over_range_value \
                   for_over_inclusive_range_value for_over_range_returned_by_call for_over_range_value_whose_expr_lifts \
                   for_over_range_field for_if_expressions_in_bounds for_matches_in_bounds \
                   closure_inside_closure_captures_through_it closure_capture_read_in_if_expression closure_capture_read_in_match \
                   closure_capture_read_in_match_guard closure_arm_binding_shadows_capture closure_capture_read_after_let_in_arm \
                   closure_let_shadows_capture closure_capture_bounds_a_for closure_capture_read_in_while \
                   closure_for_variable_shadows_capture closure_two_inner_closures closure_three_deep \
                   closure_inner_bound_by_let_in_arm closure_inner_captures_by_reference closure_inner_parameter_shadows_capture \
                   closure_capture_in_enum_literal closure_capture_as_struct_base \
                   closure_envs_before_hoisted_slice closure_env_before_string_slice closure_env_beside_vec_slice closure_captures_a_slice_u8 \
                   phantom_param_static_method_from_annotation phantom_param_generic_fn_from_annotation phantom_param_enum \
                   phantom_param_method_receiver phantom_param_inferred_from_argument phantom_param_inside_option \
                   phantom_param_static_and_method phantom_param_two_instances \
                   prelude_name_module_string_holds_arena \
                   prelude_name_module_allocator_named \
                   prelude_name_module_string_reached_through_a_field \
                   prelude_name_module_enum_range_in_a_field prelude_name_module_enum_range_breaks_a_cycle \
                   prelude_name_module_enum_range_let_annotated prelude_name_module_enum_vec_beside_vec_with_capacity \
                   prelude_name_module_enum_vec_unused_beside_vec_with_capacity prelude_name_module_generic_enum_vec_annotated \
                   prelude_name_module_generic_struct_vec_annotated prelude_name_module_struct_vec_beside_prelude_vec \
                   prelude_name_module_generic_struct_arena_beside_arena same_name_generic_structs_two_arities_annotated \
                   same_name_generic_structs_two_arities_inferred same_name_generic_enums_two_arities_annotated \
                   same_name_generic_enums_two_arities_inferred same_name_generic_struct_beside_plain_struct \
                   same_name_plain_struct_beside_generic_struct same_name_generic_struct_unified_through_a_generic_fn \
                   same_name_generic_enum_beside_plain_enum same_name_generic_impls_two_arities \
                   same_name_generic_struct_root_and_module same_name_generic_structs_built_by_new \
                   prelude_name_module_generic_enum_option_annotated same_name_plain_enum_unit_beside_root_generic \
                   same_name_generic_instance_through_a_field same_name_phantom_param_inferred_from_argument \
                   prelude_name_module_generic_option_in_a_field prelude_name_module_generic_option_in_a_field_beside_prelude_option \
                   prelude_name_module_generic_option_inferred prelude_name_module_generic_option_inferred_beside_prelude_option \
                   prelude_name_module_generic_result_in_a_field prelude_name_module_generic_result_in_a_field_beside_prelude_result \
                   prelude_name_module_generic_result_inferred \
                   instance_prefix_module_option_m_generic_enum instance_prefix_module_option_m_plain_enum \
                   instance_prefix_module_g_k_generic_enum_beside_generic_g instance_prefix_root_generic_g_q_beside_generic_g \
                   instance_prefix_module_generic_g_q_beside_module_generic_g instance_prefix_root_plain_g_q_beside_generic_g \
                   instance_prefix_nested_module_g_k_enum_beside_module_generic_g instance_prefix_debug_root_generics_g_and_g_q \
                   instance_prefix_move_generic_beside_a_module_g_k_struct instance_prefix_move_generic_beside_root_g_q \
                   instance_prefix_move_module_generic_beside_module_g_q \
                   impl_target_module_type_trait_with_assoc_two_modules impl_target_module_type_trait_with_assoc \
                   impl_target_module_types_same_name_two_impls impl_target_module_type_supertrait_satisfied \
                   impl_target_module_iterator_in_for impl_target_module_iterators_same_name \
                   impl_target_nested_module_type impl_target_module_generic_self_param \
                   impl_target_module_types_trait_default impl_target_relative_path_in_module \
                   impl_target_module_generic_iterator_projection impl_target_root_type_from_module_trait_impl \
                   impl_target_root_type_from_module_inherent_impl impl_target_assoc_two_modules_same_name \
                   impl_target_assoc_module_type_named_like_an_instance \
                   impl_target_root_type_bound_met_from_module_impl impl_target_root_type_generic_method_from_module_impl \
                   impl_target_root_type_generic_trait_default_from_module_impl \
                   impl_target_root_type_marker_bound_from_module_impl impl_target_root_type_generic_method_private_field \
                   impl_target_sibling_module_generic_method impl_target_sibling_module_method \
                   view_module_view_matched_in_its_module view_module_view_beside_root_plain_enum view_module_view_unused \
                   view_module_view_before_root_generic_enum_unmatched view_nested_module_view_matched_in_child \
                   view_module_view_only_in_or_pattern view_module_view_called_from_root_matched_by_path \
                   view_two_modules_views_same_name view_root_and_module_views_same_name view_module_view_in_impl_method \
                   view_module_fn_before_view_and_nested_view view_module_view_over_module_struct \
                   view_module_view_body_defer view_module_view_body_lambda view_module_view_body_names_module_items \
                   view_module_view_over_owned_struct view_module_view_result_dropped view_module_view_body_reaches_private_submodule \
                   closure_param_names_user_instance_first uncalled_closure_param_names_user_instance_first \
                   array_sub_slice_of_i16_indexed closure_return_names_a_user_instance_first closure_param_enum_instance_and_return_struct_instance c_keyword_module_fn_name c_keyword_trait_required_param \
                   c_keyword_trait_default_param_not_taken c_keyword_for_var c_keyword_with_name \
                   lambda_in_a_called_generic_fn lambda_in_a_generic_fn_of_two_instances \
                   lambda_in_a_generic_fn_before_a_plain_fns_lambda lambda_in_a_plain_fn_before_a_generic_fns_lambda \
                   lambda_in_a_generic_fn_called_through_another two_lambdas_in_a_generic_fn_of_two_instances \
                   lambda_as_an_argument_in_a_generic_fn lambda_in_a_module_generic_fn lambda_in_a_for_body_in_a_generic_fn \
                   lambda_in_an_uncalled_generic_fn_before_mains lambda_in_a_generic_fn_beside_mains_of_two_instances \
                   lambda_beside_a_let_else_in_a_generic_fn lambda_unused_in_a_called_generic_fn \
                   lambda_in_a_lambda_numbered_first lambda_in_a_lambda_in_a_plain_fn lambda_in_a_lambda_in_a_generic_fn \
                   lifted_fn_before_a_closures_call lifted_fn_naming_an_instance_before_a_closures_call \
                   lifted_fn_inside_a_closure_before_its_call lifted_fns_around_a_closure_before_its_call \
                   lifted_fn_before_a_user_method lifted_fn_before_a_trait_impl_method \
                   lifted_fn_before_a_synthesised_drop lifted_fn_of_a_generic_fn_before_a_trait_impl_method \
                   lifted_fn_of_a_generic_fn_before_a_closures_call lifted_fn_of_a_generic_fn_before_a_synthesised_drop \
                   lifted_fn_before_derived_methods lifted_fn_in_a_module_before_its_method \
                   lifted_fn_body_before_a_methods_for_loop lifted_fn_instance_before_a_methods \
                   lifted_fn_instance_before_a_methods_other_fn lifted_fn_before_a_trait_default_method \
                   nested_lifted_fns_before_a_method lifted_fns_of_two_fns_before_a_method \
                   lifted_fn_and_closure_beside_a_method lifted_fn_in_a_view_before_a_method \
                   lambda_in_a_view_numbered_before_a_later_fns lambda_in_a_module_view_numbered_before_a_root_fns \
                   closure_in_a_view_body closure_in_a_view_captures_its_param \
                   closure_in_a_view_numbered_before_a_later_fns closure_and_lambda_in_a_view_beside_a_method \
                   lambda_in_a_lambda_in_a_view lambda_in_a_view_instance_before_a_methods \
                   lambda_in_a_for_body_in_a_view lambda_and_closure_in_two_views \
                   closure_and_lambda_outputs_name_instances_first closure_arg_names_an_enum_instance_first \
                   closure_output_names_an_instance_first closure_output_names_an_instance_before_a_methods \
                   closure_output_names_a_nested_instance_first lifted_fn_output_names_an_instance_before_a_methods \
                   extern_fn_named_auto_renamed_to_abs \
                   plain_recursion_behind_a_pointer \
                   generic_impl_closure_in_a_method_nothing_instantiates_is_not_emitted \
                   generic_impl_closure_never_instantiated_takes_no_number_before_a_fns \
                   fn_closure_before_a_never_instantiated_generic_impl_closure \
                   generic_impl_closure_never_instantiated_calling_an_unknown_fn \
                   generic_impl_closure_never_instantiated_with_an_unknown_parameter_type \
                   generic_impl_closure_never_instantiated_naming_its_type_parameter \
                   generic_impl_closure_never_instantiated_naming_its_type_parameter_beside_a_module_type \
                   generic_method_closure_never_instantiated_beside_a_fns_closure \
                   generic_impl_lambda_never_instantiated_with_a_c_keyword_parameter \
                   generic_impl_closure_never_instantiated_with_an_unused_by_ref_capture \
                   generic_impl_nested_closures_never_instantiated \
                   nul_in_line_comment nul_in_block_comment nul_between_star_and_slash nul_char_literal \
                   array_literal_fitting_after_a_narrow_element \
                   array_literal_cast_literal_after_a_narrow_element mixed_width_sum_into_the_wide_type \
                   mixed_width_operators_printed narrow_operand_beside_an_unfitting_literal \
                   mixed_width_sum_returned_wide mixed_width_bitwise_passed_wide \
                   generic_variant_payload_of_a_mixed_width_sum alias_parameter_named_like_the_fns \
                   alias_parameter_named_like_the_fns_in_a_parameter \
                   alias_parameter_named_like_the_fns_in_a_return \
                   alias_parameter_named_like_the_fns_through_an_alias \
                   alias_parameter_named_like_the_fns_of_a_struct alias_parameter_named_like_the_fns_in_a_cast \
                   alias_parameter_named_like_the_impls alias_parameter_named_like_the_methods \
                   mut_receivers_on_mutable_places \
                  closure_with_a_local_named_like_a_renamed_sibling deref_store_of_a_fitting_literal \
                  lambda_parameter_named_like_a_renamed_sibling let_else_after_a_block_binding_its_name \
                  mixed_width_operators_wider_on_the_left_into_a_bare_let names_near_the_reserved_spellings \
                  sibling_let_captured_by_a_closure sibling_let_captured_by_a_closure_in_a_while \
                  sibling_let_captured_by_reference sibling_let_else_in_match_arms \
                  sibling_let_else_of_a_struct_payload sibling_let_else_of_a_struct_variant_field \
                  sibling_let_else_of_two_tuple_fields sibling_let_else_read_in_loops_and_a_with \
                  sibling_let_else_reads_its_own_payload sibling_let_mut_captured_after_its_assignment \
                  two_sibling_let_elses_of_two_payload_types \
                  closure_capturing_two_renamed_siblings closure_with_a_let_else_named_like_a_renamed_sibling \
                  closure_with_a_tuple_named_like_a_renamed_sibling closure_with_a_with_named_like_a_renamed_sibling \
                  closure_with_an_arm_binding_named_like_a_renamed_sibling closure_with_a_guarded_arm_binding_named_like_a_renamed_sibling \
                  closure_with_a_for_named_like_a_renamed_sibling \
                  closure_body_siblings_of_two_widths closure_in_a_closure_body_siblings_of_two_widths \
                  generic_fn_lambda_body_siblings_of_two_widths \
                  lambda_body_arms_binding_one_name_at_two_widths lambda_body_let_else_siblings_of_two_widths \
                  lambda_body_mut_siblings_of_two_widths lambda_body_sibling_then_a_let_of_its_name \
                  lambda_body_siblings_named_like_a_let_mut_of_its_fn lambda_body_siblings_of_a_u16_and_a_u32 \
                  lambda_body_siblings_of_an_int_and_a_struct lambda_body_siblings_of_two_widths \
                  lambda_body_tuple_siblings_of_two_widths \
                  lambda_body_two_siblings_each_consuming_their_own_owner \
                  lambda_body_while_siblings_of_two_widths lambda_in_a_lambda_body_siblings_of_two_widths \
                  module_closure_body_siblings_of_two_widths module_lambda_body_siblings_of_two_widths \
                  view_body_siblings_of_two_widths view_body_two_siblings_each_consuming_their_own_owner \
                  view_lambda_body_siblings_of_two_widths \
                  closure_binds_its_captures_name_in_two_sibling_blocks closure_by_reference_capture_beside_siblings_of_its_name closure_captures_a_renamed_sibling_and_binds_its_name_twice closure_in_a_renamed_sibling_binds_its_name_in_two_blocks \
                  generic_enum_null_payload_typed_by_the_return \
                  generic_fn_null_argument_typed_by_the_lets_annotation \
                  generic_fn_null_argument_typed_by_the_return generic_fn_pointer_then_null \
                  option_some_null_typed_by_the_lets_annotation \
                  lambdas_in_a_guard_and_in_its_arms_body value_if_null_first_assigned \
                  value_if_null_first_into_an_annotated_let \
                  associated_type_through_renamed_impl_parameters \
                  associated_type_through_swapped_impl_parameters \
                  generic_enum_as_a_generic_structs_argument_in_a_field \
                  generic_enum_as_a_payload_read_before_anything_builds_it \
                  generic_enum_as_a_variants_second_payload \
                  generic_enum_behind_a_pointer_field_read_before_anything_builds_it \
                  generic_enum_behind_a_pointer_payload_matched_through_it \
                  generic_enum_behind_a_pointer_payload_never_read \
                  generic_enum_in_a_field_built_by_a_fn_ahead_of_its_reader \
                  generic_enum_in_a_field_declared_ahead_of_the_enum generic_enum_in_a_field_never_built \
                  generic_enum_in_a_field_of_a_modules_struct \
                  generic_enum_in_a_field_read_before_anything_builds_it \
                  generic_enum_in_a_generic_struct_in_a_generic_enum_built_first \
                  generic_enum_in_a_payload_declared_ahead_of_the_enum \
                  generic_enum_in_a_result_field_read_before_anything_builds_it \
                  generic_enum_in_a_struct_like_variants_field \
                  generic_enum_in_a_tuple_field_read_before_anything_builds_it \
                  generic_enum_in_an_option_field_read_before_anything_builds_it \
                  generic_enum_in_another_generic_enums_payload_built_first \
                  generic_enum_in_the_field_of_a_struct_held_in_a_field \
                  generic_enum_of_a_generic_enum_in_a_field generic_enum_of_a_generic_enum_in_a_payload \
                  generic_enum_of_two_parameters_in_a_field generic_enum_through_an_alias_in_a_field \
                  generic_enum_through_an_alias_in_a_payload \
                  generic_enum_whose_payload_instance_a_signature_reads \
                  generic_enum_whose_payload_is_an_instance_beside_a_signatures_instance \
                  generic_enum_with_an_instance_payload_in_a_field \
                  generic_enum_with_an_instance_payload_never_built generic_fn_value_in_an_uncalled_generic_fn \
                  impl_in_a_module_with_swapped_parameters impl_parameter_one_renamed \
                  impl_parameters_of_three_renamed impl_parameters_of_three_reversed \
                  impl_parameters_of_three_rotated impl_parameters_of_three_rotated_the_other_way \
                  impl_parameters_overlapping_the_structs_names impl_parameters_renamed_read_by_a_method \
                  impl_parameters_renamed_read_by_the_second_field \
                  impl_parameters_swapped_beside_the_methods_own_parameter \
                  impl_parameters_swapped_calling_another_method impl_parameters_swapped_in_a_parameter \
                  impl_parameters_swapped_in_a_static_constructor impl_parameters_swapped_in_an_annotated_let \
                  impl_parameters_swapped_printing_the_value impl_parameters_swapped_read_by_a_method \
                  impl_parameters_swapped_read_through_a_pointer_self \
                  impl_parameters_swapped_returning_the_target_swapped \
                  method_called_by_its_path_with_renamed_impl_parameters \
                  method_called_by_its_path_with_swapped_impl_parameters \
                  method_from_a_generic_fn_with_swapped_impl_parameters \
                  method_writing_through_self_with_swapped_impl_parameters option_of_a_generic_enum_in_a_field \
                  option_of_a_parameter_in_a_generic_enums_payload_built_first \
                  option_of_a_parameter_in_a_generic_structs_field recursive_generic_enum_in_a_field \
                  static_method_given_an_expected_type_with_renamed_impl_parameters \
                  static_method_given_an_expected_type_with_swapped_impl_parameters \
                  trait_impl_parameters_renamed trait_impl_parameters_swapped \
                  two_impls_naming_the_parameters_apart two_instances_of_a_generic_enum_in_one_struct \
                  associated_type_projected_through_an_impl_naming_its_parameters_alike trait_default_method_with_swapped_impl_parameters \
                  method_returning_a_tuple_with_renamed_impl_parameters \
                  enum_instance_in_a_generic_named_first_by_a_variant_matched \
                  two_parameter_enums_in_a_generic_named_first_by_a_generic_enums_payload \
                  struct_like_enum_in_an_argument_of_a_generic_named_first_by_a_variant \
                  recursive_enum_in_a_generic_named_first_by_a_generic_enums_payload_through_a_pointer \
                  nested_enums_in_an_argument_of_a_generic_named_first_by_a_generic_enums_payload \
                  enum_instance_behind_a_pointer_in_a_generic_named_first_by_a_variant \
                  enum_of_an_instance_in_an_argument_of_a_generic_named_first_by_a_generic_enums_payload \
                  payload_instance_behind_a_pointer_declared_before_a_signatures_instance_read \
                  payload_instance_behind_a_pointer_declared_before_a_signatures_instance \
                  c_void_read_only_by_its_address \
                  c_void_generic_instance_behind_pointers \
                  c_void_vec_behind_a_pointer_measured \
                  builtin_name_of_a_local \
                  builtin_name_of_a_module_fn \
                  builtin_name_of_a_trait_method \
                  builtin_name_of_methods \
                  builtin_name_of_a_module_view \
                  extern_var_assigned_by_its_bare_name \
                  extern_var_assigned_by_its_bare_name_from_a_module \
                  extern_var_assigned_by_its_path \
                  own_binding_from_a_value_if_of_nulls \
                  arm_block_own_binding_as_its_tail \
                  arm_block_own_binding_in_a_value_if \
                  returned_value_if_of_a_holder_or_a_call \
                  value_if_of_a_tail_or_a_call_moving_it \
                  value_if_of_a_tail_or_a_literal_passed_on \
                  value_match_of_a_call_or_a_tail_moving_a_string \
                  value_match_of_a_tail_or_a_take_in_an_arm \
                  value_match_of_an_own_pointer_or_its_free \
                  assigned_value_if_of_a_tail_or_a_call \
                  deref_store_of_a_value_if_of_a_tail_or_a_call \
                  field_store_of_a_value_if_of_a_tail_or_a_call \
                  impl_bound_iterator_on_a_prelude_iterator \
                  fn_bound_iterator_met_by_a_prelude_vec_iter \
                  fn_bound_iterator_walked_over_a_prelude_vec_iter \
                  fn_bound_iterator_met_by_a_prelude_take \
                  fn_bound_iterator_met_by_a_prelude_enumerate \
                  fn_bound_iterator_met_by_a_prelude_hashmap_iter \
                  fn_bound_iterator_met_by_a_prelude_map_of_a_closure \
                  fn_bound_eq_met_by_a_prelude_string \
                  fn_bound_hash_met_by_a_prelude_string \
                  fn_bound_clone_met_by_a_prelude_string \
                  string_eqeq_lowers_through_the_preludes_eq \
                  for_over_a_vec_iter_value \
                  for_over_a_vec_iter_through_a_parameter \
                  for_over_a_range_value \
                  for_over_a_users_iterator_value \
                  for_over_a_generic_iterator_instance \
                  for_in_a_generic_fn_after_a_users_iterator \
                  two_fors_in_a_generic_fn_after_a_users_iterator \
                  range_for_then_iterator_for_in_a_generic_fn \
                  main_for_then_a_generic_instance \
                  generic_fn_with_a_range_for_after_a_users_iterator \
                  generic_fn_declared_after_main \
                  two_users_iterators_before_a_generic_fn \
                  impl_method_for_after_a_users_iterator \
                  impl_method_for_before_a_users_iterator \
                  users_iterator_in_a_module_before_a_generic_fn \
                  nested_for_in_a_generic_instance_after_a_users_iterator \
                  generic_fn_nested_for_after_a_users_iterator \
                  bound_closure_met_by_its_impl \
                  bound_impl_closure_met_by_its_impl \
                  for_inclusive_to_a_literal_wrapping_below_the_maximum \
                  for_inclusive_to_a_constant_below_the_maximum \
                  orelse_default_built_in_place \
                  map_of_a_capturing_lambda_under_a_bound \
                  or_patterns_of_a_views_disjoint_cases \
                  orelse_default_not_an_owner \
                  for_inclusive_to_a_constant_of_a_wider_counter \
                  for_exclusive_to_a_constant_at_the_maximum \
                  hashmap_iter_take_adapter \
                  hashmap_iter_enumerate_adapter \
                  hashmap_iter_filter_adapter_of_a_closure \
                  hashmap_iter_fold_adapter_of_a_closure \
                  hashmap_iter_collect_adapter \
                  hashmap_iter_take_adapter_under_a_bound \
                  for_inclusive_to_a_local_shadowing_a_constant_at_the_maximum \
                  for_inclusive_to_a_parameter_shadowing_a_constant_at_the_maximum \
                  int_or_pattern_of_a_wildcard_then_a_literal \
                  guard_alone_asks_the_runtime \
                  a_text_with_question_marks_in_a_row \
                  new_and_free_name_the_default_allocator_twice

selfhost-xprod: $(EXILC_BIN)
	@$(CAPTURE) check xprod || exit 1; \
	fail=0; n=0; nrel=0; nbal=0; \
	for name in $(XPROD_RELEASED); do \
	  echo " $(XPROD_FIXTURES) " | grep -q " $$name " \
	    || { echo "selfhost-xprod: $$name is in XPROD_RELEASED and not in XPROD_FIXTURES - a release nothing walks"; exit 1; }; \
	done; \
	for f in tests/xprod/*.exl; do \
	  b=`basename $$f .exl`; \
	  echo " $(XPROD_FIXTURES) " | grep -q " $$b " \
	    || { echo "selfhost-xprod: $$b is a fixture with NO ROW in XPROD_FIXTURES - it sits in the corpus unwalked, which is a fixture that pins nothing"; exit 1; }; \
	done; \
	for name in $(XPROD_FIXTURES); do \
	  f=tests/xprod/$$name.exl; \
	  if [ ! -f $$f ]; then \
	    echo "selfhost-xprod: MISSING fixture $$f"; fail=$$((fail+1)); continue; \
	  fi; \
	  n=$$((n+1)); \
	  rm -f $(C_OUT)/xp_p.c $(C_OUT)/xp_ps.c $(C_OUT)/xp_p_host.c \
	        $(HOST_OUT)/xp_p \
	        $(C_OUT)/xp_o.run $(C_OUT)/xp_p.run; \
	  ref=$${f%.exl}.reference; oe=`sed -n '1s/^exit //p' $$ref`; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/xp_p.c $$f >/dev/null 2>&1; pe=$$?; \
	  if [ "`sed -n 2p $$ref`" = "c none" ]; then \
	    echo "selfhost-xprod: EMPTY reference C for $$f (fixture floor)"; fail=$$((fail+1)); continue; \
	  fi; \
	  if [ "$$oe" != "$$pe" ] || [ "$$oe" != "0" ]; then \
	    echo "selfhost-xprod: STATUS $$f oracle=$$oe port=$$pe"; fail=$$((fail+1)); continue; \
	  fi; \
	  pc=$(C_OUT)/xp_p.c; rel=0; \
	  if echo " $(XPROD_RELEASED) " | grep -q " $$name "; then \
	    rel=1; \
	    grep -q '__drop_enum_' $$pc || { echo "selfhost-xprod: $$f is in XPROD_RELEASED, but the port's C has no __drop_enum_ glue - it no longer releases the enum the reference leaks (#128), so the release went missing or the fixture leaves the list"; fail=$$((fail+1)); continue; }; \
	    awk '$(DROP_ENUM_GLUE)' $$pc > $(C_OUT)/xp_ps.c; pc=$(C_OUT)/xp_ps.c; \
	    if grep -q '__drop_enum_' $$pc; then echo "selfhost-xprod: $$f - the port names __drop_enum_ outside a declaration, a body or a call statement of the glue"; fail=$$((fail+1)); continue; fi; \
	  fi; \
	  if [ "c `md5sum < $$pc | cut -c1-32`" != "`sed -n 2p $$ref`" ]; then \
	    echo "selfhost-xprod: C DIVERGE $$f"; \
	    echo "  md5 `md5sum < $$pc | cut -c1-32`, the capture's `sed -n 2p $$ref`"; \
	    if [ $$rel -eq 0 ] && grep -q '__drop_enum_' $$pc \
	       && [ "c `awk '$(DROP_ENUM_GLUE)' $$pc | md5sum | cut -c1-32`" = "`sed -n 2p $$ref`" ]; then \
	      echo "  struck of its __drop_enum_ glue the C is the reference's: the port releases an enum the reference leaks (#128) - name the fixture in XPROD_RELEASED"; \
	    fi; \
	    fail=$$((fail+1)); continue; \
	  fi; \
	  nrel=$$((nrel+rel)); \
	  stub=""; \
	  if [ -f tests/xprod/$${name}_stub.c ]; then stub="--no-runtime --link tests/xprod/$${name}_stub.c"; fi; \
	  $(EXILC_BIN) --target host --c-out $(C_OUT)/xp_p_host.c $$stub -o $(HOST_OUT)/xp_p $$f >/dev/null 2>&1; \
	  if [ "`sed -n 3p $$ref`" != runs ] || [ ! -x $(HOST_OUT)/xp_p ]; then \
	    echo "selfhost-xprod: BUILD $$f"; fail=$$((fail+1)); continue; \
	  fi; \
	  tail -n +4 $$ref > $(C_OUT)/xp_o.run; \
	  $(HOST_OUT)/xp_p > $(C_OUT)/xp_p.run 2>&1; \
	  if [ ! -s $(C_OUT)/xp_o.run ]; then \
	    echo "selfhost-xprod: SILENT reference run for $$f (fixture must observe something)"; \
	    fail=$$((fail+1)); continue; \
	  fi; \
	  if ! cmp -s $(C_OUT)/xp_o.run $(C_OUT)/xp_p.run; then \
	    if [ $$rel -eq 1 ] \
	       && [ "`grep -v '^alloc-balance ' $(C_OUT)/xp_o.run`" = "`grep -v '^alloc-balance ' $(C_OUT)/xp_p.run`" ] \
	       && grep -q '^alloc-balance [1-9]' $(C_OUT)/xp_o.run \
	       && [ "`grep '^alloc-balance ' $(C_OUT)/xp_p.run | sort -u`" = "alloc-balance 0" ]; then \
	      nbal=$$((nbal+1)); \
	    else \
	      echo "selfhost-xprod: RUN DIVERGE $$f"; \
	      diff $(C_OUT)/xp_o.run $(C_OUT)/xp_p.run | head -6; fail=$$((fail+1)); \
	    fi; \
	  fi; \
	done; \
	echo "selfhost-xprod: $$((n-fail))/$$n agree, $$nrel of them with the port's C the reference's and its enum-release glue (#128), $$nbal of those ending at alloc-balance 0 where the reference leaks; $$fail diverge"; \
	[ $$fail -eq 0 ]

# ===== mono instances of module-scoped generics =====
#
# A generic declared inside a `mod` must instantiate under the DECLARATION's
# path, so `Box<i32>` written inside `mod inner` is `inner::Box_i32`.  Under an
# unqualified instance path the failure has a loud face (a type that will not
# unify with itself, a pattern that will not match its own value) and a SILENT
# one: two modules' instances collapse into one C type emitted without its data
# union, dropping the payload on a clean exit-0 compile.
#
# The silent face is why this gate byte-compares the emitted C and not just the
# exit status: the evidence is the struct layout, and both compilers succeed.
# Run-output parity is checked too, so a divergence that survives the layout is
# still caught.  Fixtures are named, not globbed — a deleted one is MISSING.
#
# An enum's literal is of the enum it names (#214): the type a place asks for gives
# a generic one its instance and answers for no other enum, one of the same name in
# another module among them. The wrong ones are refused (src/tc_errors); the
# `enum_literals_` rows are the right ones, their answers written by hand.
#
# So are the `enum_payload` rows, of values held to the payload the literal's
# instance has - each by its place or its name, an owner lent into it (#578) -,
# `enum_variants_that_hold_nothing_written_bare`, beside a variant that holds a
# value and is refused without it (#577), and the two `generic_types_` rows: a
# generic type is named with its arguments wherever a type is asked of it (#579).
MONO_FIXTURES := enum_two_modules struct_two_modules enum_mixed_qualification \
                 enum_literals_take_the_instance_asked_for enum_literals_of_a_module_by_the_name_and_by_the_path \
                 enum_literals_of_two_enums_of_one_name \
                 enum_payloads_take_their_instances_types enum_payload_pointers_read_an_owner_and_a_variable \
                 enum_payload_literal_of_a_part_that_names_no_parameter enum_variants_that_hold_nothing_written_bare \
                 generic_types_with_their_arguments_in_each_place \
                 generic_types_named_bare_where_no_type_is_asked_of_them \
                 enum_silent_layout struct_nested_module \
                 impl_in_module impl_two_modules impl_wrong_body \
                 genfn_in_module genfn_two_modules genfn_bare_in_module \
                 genfn_nested_module \
                 genfn_instance_named_in_parameter_order genfn_instances_of_one_shape_in_two_orders \
                 method_instance_named_in_parameter_order struct_literal_instance_named_in_parameter_order \
                 struct_literal_instances_in_two_orders struct_literal_beside_an_annotated_instance_of_the_other_order \
                 struct_literal_reads_its_field_beside_the_other_order genfn_in_module_by_path_in_parameter_order \
                 genfn_seeded_from_the_expected_return module_and_root_generic_structs_of_one_name \
                 genfn_instance_calls_a_genfn_instance struct_literal_in_a_genfn_instance \
                 enum_variant_instance_named_in_parameter_order static_method_instance_named_in_parameter_order \
                 generic_structs_method_instance_named_in_parameter_order

selfhost-mono-modules: $(EXILC_BIN)
	@$(CAPTURE) check mono-modules || exit 1; \
	fail=0; n=0; \
	for name in $(MONO_FIXTURES); do \
	  f=tests/mono/$$name.exl; \
	  if [ ! -f $$f ]; then \
	    echo "selfhost-mono-modules: MISSING fixture $$f"; fail=$$((fail+1)); continue; \
	  fi; \
	  n=$$((n+1)); \
	  rm -f $(C_OUT)/mono_p.c $(C_OUT)/mono_p_host.c \
	        $(HOST_OUT)/mono_p \
	        $(C_OUT)/mono_o.run $(C_OUT)/mono_p.run; \
	  ref=$${f%.exl}.reference; oe=`sed -n '1s/^exit //p' $$ref`; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/mono_p.c $$f >/dev/null 2>&1; pe=$$?; \
	  if [ "`sed -n 2p $$ref`" = "c none" ]; then \
	    echo "selfhost-mono-modules: EMPTY reference C for $$f (fixture floor)"; fail=$$((fail+1)); continue; \
	  fi; \
	  if [ "$$oe" != "$$pe" ]; then \
	    echo "selfhost-mono-modules: STATUS $$f oracle=$$oe port=$$pe"; fail=$$((fail+1)); continue; \
	  fi; \
	  if [ "c `md5sum < $(C_OUT)/mono_p.c | cut -c1-32`" != "`sed -n 2p $$ref`" ]; then \
	    echo "selfhost-mono-modules: C DIVERGE $$f"; \
	    echo "  md5 `md5sum < $(C_OUT)/mono_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=$$((fail+1)); continue; \
	  fi; \
	  $(EXILC_BIN) --target host --c-out $(C_OUT)/mono_p_host.c -o $(HOST_OUT)/mono_p $$f >/dev/null 2>&1; \
	  if [ "`sed -n 3p $$ref`" != runs ] || [ ! -x $(HOST_OUT)/mono_p ]; then \
	    echo "selfhost-mono-modules: BUILD $$f (oracle or port produced no binary)"; fail=$$((fail+1)); continue; \
	  fi; \
	  tail -n +4 $$ref > $(C_OUT)/mono_o.run; \
	  $(HOST_OUT)/mono_p > $(C_OUT)/mono_p.run 2>&1; \
	  if [ ! -s $(C_OUT)/mono_o.run ]; then \
	    echo "selfhost-mono-modules: SILENT reference run for $$f (fixture must observe its payload)"; \
	    fail=$$((fail+1)); continue; \
	  fi; \
	  if ! cmp -s $(C_OUT)/mono_o.run $(C_OUT)/mono_p.run; then \
	    echo "selfhost-mono-modules: RUN DIVERGE $$f"; \
	    diff $(C_OUT)/mono_o.run $(C_OUT)/mono_p.run | head -6; fail=$$((fail+1)); \
	  fi; \
	done; \
	echo "selfhost-mono-modules: $$((n-fail))/$$n agree; $$fail diverge"; \
	[ $$fail -eq 0 ]

# ===== lint — the WHOLE stderr, not its first line =====
#
# Unlike move / escape, lint emits every warning it finds rather than the first,
# so the ORDER the six category slots are concatenated in is as much a part of
# the contract as the texts.  This gate therefore byte-diffs the entire warning
# stream (only the `wrote ...` build line is dropped) and asserts exit-status
# parity — warnings must never fail a build.
#
# Two populations: the corpus proves no false positives on 95 real programs, the
# fixtures cover the categories the corpus never exercises.  Fixtures are listed
# by name, not globbed, so a deleted one is a hard MISSING rather than a silent
# skip, and each is required to produce a NON-EMPTY reference stream — a fixture
# that quietly stopped warning would otherwise agree with a port that also says
# nothing.
LINT_FIXTURES := must_use_prelude must_use_attr must_use_order must_use_modules slot_order \
                 must_use_beside_a_module_named_like_its_skeleton \
                 div_names_read_only_in_a_guard \
                 div_name_read_only_in_a_later_arms_guard \
                 view_body_unused_renamed_sibling \
                 tuple_let_unused_name_warned_at_its_let \
                 tuple_let_unused_names_in_a_loop_warned_at_their_let

selfhost-port-lint: $(EXILC_BIN)
	@$(CAPTURE) check port-lint port-lint-examples || exit 1; \
	fail=0; n=0; dv=0; nd=0; dropped=; \
	for name in $(LINT_FIXTURES); do \
	  if [ ! -f tests/lint/$$name.exl ]; then \
	    echo "selfhost-port-lint: MISSING fixture tests/lint/$$name.exl"; fail=$$((fail+1)); \
	  fi; \
	done; \
	for f in $(patsubst %,examples/%.exl,$(EXAMPLE_NAMES)) $(patsubst %,tests/lint/%.exl,$(LINT_FIXTURES)); do \
	  [ -f $$f ] || continue; \
	  case $$f in examples/*) if $(call capture_dropped,tests/golden/lint/capture.keys,`basename $$f .exl`); then nd=$$((nd+1)); dropped="$$dropped `basename $$f .exl`"; continue; fi;; esac; \
	  n=$$((n+1)); \
	  rm -f $(C_OUT)/lint_p.c $(C_OUT)/lint_o.raw $(C_OUT)/lint_p.raw \
	        $(C_OUT)/lint_o.err $(C_OUT)/lint_p.err $(C_OUT)/lint_x.err; \
	  case $$f in tests/lint/*) ref=$${f%.exl}.lint;; *) ref=tests/golden/lint/`basename $$f .exl`.reference;; esac; oe=`sed -n '1s/^exit //p' $$ref`; tail -n +3 $$ref > $(C_OUT)/lint_o.raw; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/lint_p.c $$f > $(C_OUT)/lint_p.raw 2>&1; pe=$$?; \
	  grep -v '^wrote ' $(C_OUT)/lint_o.raw > $(C_OUT)/lint_o.err || true; \
	  grep -v '^wrote ' $(C_OUT)/lint_p.raw > $(C_OUT)/lint_p.err || true; \
	  case $$f in tests/lint/*) \
	    if [ ! -s $(C_OUT)/lint_o.err ]; then \
	      echo "selfhost-port-lint: EMPTY reference $$f (fixture floor)"; fail=$$((fail+1)); continue; \
	    fi;; \
	  esac; \
	  case $$f in tests/lint/div_*) \
	    exp=$${f%.exl}.expected; \
	    if [ ! -s $$exp ]; then \
	      echo "selfhost-port-lint: MISSING/EMPTY $$exp - a divergence row compares the port with its own answer"; fail=$$((fail+1)); continue; \
	    fi; \
	    if cmp -s $(C_OUT)/lint_o.err $$exp; then \
	      echo "selfhost-port-lint: $$f - the reference's warnings are the port's; a divergence row with no divergence pins nothing"; fail=$$((fail+1)); continue; \
	    fi; \
	    dv=$$((dv+1)); cp $$exp $(C_OUT)/lint_x.err; cp $(C_OUT)/lint_x.err $(C_OUT)/lint_o.err;; \
	  esac; \
	  if [ "$$oe" != "$$pe" ] || [ "$$oe" != "0" ]; then \
	    echo "selfhost-port-lint: STATUS $$f oracle=$$oe port=$$pe (warnings must not fail a build)"; \
	    fail=$$((fail+1)); continue; \
	  fi; \
	  if ! cmp -s $(C_OUT)/lint_o.err $(C_OUT)/lint_p.err; then \
	    echo "selfhost-port-lint: DIVERGE $$f"; \
	    diff $(C_OUT)/lint_o.err $(C_OUT)/lint_p.err | head -8; fail=$$((fail+1)); continue; \
	  fi; \
	  if [ "`sed -n 2p $$ref`" = "c none" ] || [ "c `md5sum < $(C_OUT)/lint_p.c | cut -c1-32`" != "`sed -n 2p $$ref`" ]; then \
	    echo "selfhost-port-lint: C DIVERGE $$f (or no reference C)"; \
	    echo "  md5 `md5sum < $(C_OUT)/lint_p.c | cut -c1-32`, the capture's `sed -n 2p $$ref`"; fail=$$((fail+1)); \
	  fi; \
	done; \
	echo "selfhost-port-lint: $$((n-fail))/$$n agree on the warnings and the C, $$dv of them with the port's own warnings where the reference's are registered wrong; $$fail diverge; $$nd dropped:$${dropped:- none}"; \
	[ $$fail -eq 0 ]

selfhost-port-errors: host-selfhost-lexer $(EXILC_BIN)
	@$(CAPTURE) check port-errors || exit 1; \
	fail=0; n=0; \
	for f in src/lex_errors/*.exl; do \
		n=$$((n+1)); \
		oc=$$(cat $${f%.exl}.reference); \
		pt=$$(echo $$f | $(HOST_OUT)/selfhost_lexer 2>&1 >/dev/null | head -1); \
		px=$$($(EXILC_BIN) --emit-tokens $$f 2>&1 >/dev/null | head -1); \
		if [ "$$px" != "$$oc" ]; then \
			echo "selfhost-port-errors: MISMATCH through $(EXILC_BIN) $$(basename $$f)"; \
			echo "  oracle: $$oc"; echo "  port:   $$px"; fail=1; \
		fi; \
		if [ "$$oc" = "$$pt" ] && [ -n "$$pt" ]; then \
			: ; \
		else \
			echo "selfhost-port-errors: MISMATCH $$(basename $$f)"; \
			echo "  oracle: $$oc"; \
			echo "  port:   $$pt"; \
			fail=1; \
		fi; \
	done; \
	want=$(call tracked_present,src/lex_errors/*.exl); \
	if [ $$n -lt $$want ] || [ $$n -lt 1 ]; then echo "selfhost-port-errors: walked $$n fixtures, $$want are tracked"; exit 1; fi; \
	if [ $$fail -eq 0 ]; then echo "selfhost-port-errors: clean ($$n fixtures, the lexer root and $(EXILC_BIN) == oracle line 1)"; else exit 1; fi

# The lexer's registered divergences (register #319). A NUL byte in a string
# literal: the reference keeps it and its C string ends there, the truncation it
# refuses for `\0`; the port refuses it in its own words. A NUL after a
# backslash: both refuse `unknown escape`, the reference printing the byte, and a
# port message is a `str` - the reference's line less the NUL. A NUL in a string
# of a file the reference refuses for another reason: the port's line is the
# NUL's, the reference's its own. A fixture is `string_*`, `escape_*` or
# `refused_*`; its capture holds the reference's status, C, the NUL bytes in its
# first line and that line without them, so a reference that stops doing what
# the register says is named, not read as agreement.
selfhost-port-lex-divergence: $(EXILC_BIN)
	@$(CAPTURE) check port-lex-divergence || exit 1; \
	fail=0; n=0; \
	ls src/lex_divergence/*.exl >/dev/null 2>&1 || { echo "selfhost-port-lex-divergence: MISSING src/lex_divergence fixtures"; exit 1; }; \
	for f in src/lex_divergence/*.exl; do \
	  n=$$((n+1)); b=`basename $$f .exl`; ref=src/lex_divergence/$$b.reference; exp=src/lex_divergence/$$b.expected; \
	  if [ ! -s $$exp ]; then echo "selfhost-port-lex-divergence: MISSING/EMPTY $$exp"; fail=1; continue; fi; \
	  rm -f $(C_OUT)/ld_p.c $(C_OUT)/ld_p.err; \
	  $(EXILC_BIN) --target c --c-out $(C_OUT)/ld_p.c $$f >/dev/null 2>$(C_OUT)/ld_p.err; pe=$$?; \
	  if [ $$pe -ne 1 ] || [ -f $(C_OUT)/ld_p.c ]; then \
	    echo "selfhost-port-lex-divergence: the port does not refuse $$b (status $$pe`[ -f $(C_OUT)/ld_p.c ] && echo ', C written'`)"; fail=1; continue; \
	  fi; \
	  if [ "`head -1 $(C_OUT)/ld_p.err`" != "`cat $$exp`" ]; then \
	    echo "selfhost-port-lex-divergence: TEXT $$b"; \
	    echo "  expected: `cat $$exp`"; echo "  port:     `head -1 $(C_OUT)/ld_p.err`"; fail=1; continue; \
	  fi; \
	  oe=`sed -n '1s/^exit //p' $$ref`; oc=`sed -n 2p $$ref`; nul=`sed -n '3s/^nul //p' $$ref`; line=`sed -n '4s/^line //p' $$ref`; \
	  case $$b in \
	    string_*) \
	      if [ "$$oe" != 0 ] || [ "$$oc" = "c none" ] || [ "$$nul" != 0 ]; then \
	        echo "selfhost-port-lex-divergence: the reference no longer accepts $$b with C (exit $$oe, $$oc, nul $$nul) - re-measure register #319"; fail=1; \
	      fi ;; \
	    escape_*) \
	      if [ "$$oe" != 1 ] || [ "$$nul" != 1 ] || [ -z "$$line" ]; then \
	        echo "selfhost-port-lex-divergence: the reference no longer refuses $$b in a line holding a NUL (exit $$oe, nul $$nul) - re-measure register #319"; fail=1; \
	      elif [ "$$line" != "`cat $$exp`" ]; then \
	        echo "selfhost-port-lex-divergence: $$b - the port's line is not the reference's less its NUL"; \
	        echo "  the reference's less its NUL: $$line"; echo "  expected:                     `cat $$exp`"; fail=1; \
	      fi ;; \
	    refused_*) \
	      if [ "$$oe" != 1 ] || [ "$$oc" != "c none" ] || [ "$$nul" != 0 ] || [ -z "$$line" ]; then \
	        echo "selfhost-port-lex-divergence: the reference no longer refuses $$b in a line of its own (exit $$oe, $$oc, nul $$nul) - re-measure register #319"; fail=1; \
	      elif [ "$$line" = "`cat $$exp`" ]; then \
	        echo "selfhost-port-lex-divergence: $$b - the reference's line is the port's, so the two agree and the fixture belongs in src/lex_errors"; fail=1; \
	      fi ;; \
	    *) echo "selfhost-port-lex-divergence: $$b is none of string_, escape_, refused_ - no arm checks it"; fail=1 ;; \
	  esac; \
	done; \
	rm -f $(C_OUT)/ld_p.c $(C_OUT)/ld_p.err; \
	want=$(call tracked_present,src/lex_divergence/*.exl); \
	if [ $$n -lt $$want ]; then echo "selfhost-port-lex-divergence: walked $$n fixtures, $$want are tracked"; exit 1; fi; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-port-lex-divergence: clean ($$n fixtures: the port refuses each in its registered words; the reference accepts each string_ one with C, refuses each escape_ one in a line holding a NUL that the port's line is less, and each refused_ one in a line of its own)"; \
	else exit 1; fi

# Run the PORTED parser (`parser::parse_program`) over the corpus and diff
# its `--emit-ast` dump against the golden.  Honest bucketing — an example
# falls into exactly one of:
#   - byte-identical (the port's AST == oracle)
#   - float-value deferred (only `(float ?? w)` vs OCaml's `%h`, masked)
#   - explicit deferral: the port stopped on a documented "not yet ported"
#     marker (a declaration item, or generic trait bounds) — a tracked
#     sub-stage boundary, NOT a regression
#   - REGRESSION: a parse error WITHOUT that marker (the ported grammar
#     choked mid-expr/stmt = incompleteness/bug), or a non-float AST diff
# The marker test is what stops a swallowed expression gap from hiding in
# the "not yet ported" bucket (REVIEW CHECKPOINT 2).  String literals are
# masked in the DEFERRAL comparison only (not the byte-identical check),
# so a raw-vs-decoded escape difference reads as the documented
# string-escape-decode deferral, while clean examples still verify their
# string content exactly.
selfhost-port-ast: $(SEEDC_PARSER)
	@mask='s/\(float [^ ]+ /(float /g; s/\(string "(\\.|[^"\\])*"\)/(string)/g'; \
	clean=0; defer=""; notp=0; mf=0; fail=0; \
	for name in $(EXAMPLE_NAMES); do \
		if [ ! -f $(SELFHOST_AST)/$$name.ast ]; then \
			echo "selfhost-port-ast: MISSING $(SELFHOST_AST)/$$name.ast"; \
			echo "  This used to skip. A new example's dumps: make expect SET=golden-ast NAME=$$name (tests/README.md)."; \
			fail=1; continue; \
		fi; \
		if [ "$$name" = "reexport" ]; then mf=$$((mf+1)); continue; fi; \
		actual=$$(mktemp); errf=$$(mktemp); \
		echo "examples/$$name.exl" | $(SEEDC_PARSER) > $$actual 2>$$errf; \
		if [ -s $$errf ]; then \
			if grep -q "not yet ported" $$errf; then notp=$$((notp+1)); \
			else echo "selfhost-port-ast: REGRESSION (parse error) $$name"; cat $$errf; fail=1; fi; \
		elif diff -q $(SELFHOST_AST)/$$name.ast $$actual >/dev/null; then clean=$$((clean+1)); \
		elif diff <(sed -E "$$mask" $(SELFHOST_AST)/$$name.ast) <(sed -E "$$mask" $$actual) >/dev/null; then defer="$$defer $$name"; \
		else echo "selfhost-port-ast: REGRESSION (AST diff) $$name"; diff $(SELFHOST_AST)/$$name.ast $$actual | head -6; fail=1; fi; \
		rm $$actual $$errf; \
	done; \
	echo "selfhost-port-ast: $$clean byte-identical; float/string-deferred:$$defer; explicit-deferral (decl/bounds not-yet-ported): $$notp; multi-file (needs loader): $$mf"; \
	if [ $$fail -eq 0 ]; then echo "selfhost-port-ast: clean (no expr/stmt regressions)"; else exit 1; fi

# Parser error parity with the lexer's `selfhost-port-errors`: each fixture
# in parse_errors/ holds one malformed construct (expr/stmt/type/pattern or
# declaration — extern/attribute/generic-bound/duplicate-key), reachable by
# the ported grammar.  Compare the port's diagnostic against the first line
# of the OCaml `show_error` output.  The dynamic token spelling (`got
# identifier 'x'` / `integer N` / `string "s"`) is built into the message,
# so these match byte-for-byte.
selfhost-port-parse-errors: host-selfhost-parser $(EXILC_BIN)
	@$(CAPTURE) check port-parse-errors || exit 1; \
	fail=0; n=0; \
	for f in src/parse_errors/*.exl; do \
		n=$$((n+1)); \
		oc=$$(cat $${f%.exl}.reference); \
		pt=$$(echo $$f | $(HOST_OUT)/selfhost_parser 2>&1 >/dev/null | head -1); \
		px=$$($(EXILC_BIN) --emit-ast $$f 2>&1 >/dev/null | head -1); \
		if [ "$$px" != "$$oc" ]; then \
			echo "selfhost-port-parse-errors: MISMATCH through $(EXILC_BIN) $$(basename $$f)"; \
			echo "  oracle: $$oc"; echo "  port:   $$px"; fail=1; \
		fi; \
		if [ "$$oc" = "$$pt" ] && [ -n "$$pt" ]; then \
			: ; \
		else \
			echo "selfhost-port-parse-errors: MISMATCH $$(basename $$f)"; \
			echo "  oracle: $$oc"; \
			echo "  port:   $$pt"; \
			fail=1; \
		fi; \
	done; \
	want=$(call tracked_present,src/parse_errors/*.exl); \
	if [ $$n -lt $$want ] || [ $$n -lt 1 ]; then echo "selfhost-port-parse-errors: walked $$n fixtures, $$want are tracked"; exit 1; fi; \
	if [ $$fail -eq 0 ]; then echo "selfhost-port-parse-errors: clean ($$n fixtures, the parser root and $(EXILC_BIN) == oracle line 1)"; else exit 1; fi

# Typed-IR port gate (staged).  Compare the port's typecheck output against
# the live oracle `--emit-typed-ir --user-only` (user `(tfn ...)` lines +
# the fixed prelude `mono-instances` footprint).  The gate is SELF-HONEST
# about which dimension diverges, by also comparing against a body-masked
# oracle (`(body ...)` collapsed to `(body )` per tfn line — bodies are the
# one dimension the elaborator fills in last):
#   clean       — port == oracle verbatim (signature + footprint + body).
#   body-pending — port == body-masked oracle: signature + mono-footprint
#                  are byte-identical, only the (empty) body is unfilled.
#                  This is the honest "ready modulo body" count.
#   SIG-DIVERGE — port differs even after body-masking: the name (mangling),
#                 a param/return type, or the mono-instances footprint is
#                 wrong, OR the port emitted a non-empty body that does not
#                 match — a real regression, NOT deferred work.  Printed.
# Every unsupported construct — expression OR statement — lowers to a
# visible deferral marker (`null :ty c_void`, or `(float ??` for the
# consciously-deferred hex-float value format), so incompleteness is visible.  That
# makes body-divergence honestly classifiable: when the signature/footprint
# match (masked-both) but the bodies differ, the port output MUST carry a
# marker for the divergence to be deferred work.  A body that differs with
# NO marker is a real elaboration bug (a dropped/mis-elaborated statement
# that looks complete) — flagged BODY-REGRESSION, not hidden in body-pending.
# Buckets: clean / body-pending (sig+footprint identical, body differs but
# every gap is a visible marker) / BODY-REGRESSION (sig identical, body
# differs, NO marker) / SIG-DIVERGE (differs after body-masking).  Examples
# whose oracle dump is empty (amiga-only / typecheck-rejected) are skipped.
selfhost-port-ir: host-selfhost-tc $(EXILC_BIN)
	@$(CAPTURE) check golden-ir || exit 1; \
	clean=0; defer=0; bodyregr=0; sig=0; skip=0; fail=0; xd=0; \
	mask='s/(body .*$$/(body ))/'; \
	for name in $(EXAMPLE_NAMES); do \
		[ -f examples/$$name.exl ] || continue; \
		oc=$$(mktemp); pt=$$(mktemp); ocm=$$(mktemp); ptm=$$(mktemp); px=$$(mktemp); \
		cp $(SELFHOST_IR)/$$name.ir $$oc; \
		echo "examples/$$name.exl" | $(HOST_OUT)/selfhost_tc >$$pt 2>/dev/null; \
		$(EXILC_BIN) --emit-typed-ir --user-only examples/$$name.exl >$$px 2>/dev/null; \
		if [ ! -s $$oc ]; then skip=$$((skip+1)); rm $$oc $$pt $$ocm $$ptm $$px; continue; fi; \
		if ! cmp -s $$oc $$px; then xd=$$((xd+1)); fail=1; \
			echo "selfhost-port-ir: DIVERGE through $(EXILC_BIN) $$name"; diff $$oc $$px | head -4; fi; \
		rm $$px; \
		sed "$$mask" $$oc >$$ocm; sed "$$mask" $$pt >$$ptm; \
		if diff -q $$oc $$pt >/dev/null; then clean=$$((clean+1)); \
		elif diff -q $$ocm $$ptm >/dev/null; then \
			if grep -qE 'null :ty c_void|\(float \?\?' $$pt; then defer=$$((defer+1)); \
			else bodyregr=$$((bodyregr+1)); fail=1; \
				echo "selfhost-port-ir: BODY-REGRESSION $$name (sig OK, body differs, no deferral marker)"; \
				diff $$oc $$pt | head -4; fi; \
		else sig=$$((sig+1)); fail=1; \
			echo "selfhost-port-ir: SIG-DIVERGE $$name"; \
			diff $$ocm $$ptm | head -4; fi; \
		rm $$oc $$pt $$ocm $$ptm; \
	done; \
	echo "selfhost-port-ir: $$clean clean; $$defer body-pending (marked); $$bodyregr BODY-REGRESSION; $$sig SIG-DIVERGE; $$xd differ through $(EXILC_BIN); $$skip skipped (oracle empty)"; \
	if [ $$((clean+defer)) -lt 1 ]; then echo "selfhost-port-ir: nothing compared"; exit 1; fi; \
	if [ $$fail -ne 0 ]; then exit 1; fi

# Staged differential for the ported Drop pass.  The oracle runs
# `--after-drop` (post Move/Escape/Drop); the port binary is `selfhost_drop`
# (tc pipeline + ported Drop).  Drop has no deferral-marker mechanism — an
# unported body is simply the valid pre-drop body missing its auto-drop
# insertions — so the buckets are plain:
#   clean       — port == oracle (drop insertion reproduced byte-for-byte).
#   unported    — signature/footprint identical (body-masked equal), body
#                 differs: drop insertion not yet reproduced (staged work).
#   SIG-DIVERGE — differs even after body-masking: a real bug (wrong name,
#                 type, or footprint, or a mangled body).  Printed.
# The drop pass's DIAGNOSTIC half, which the port had none of: fourteen
# `Error.failf` sites in the reference against zero here. These fixtures compare
# the first line through the drop-running drivers on both sides - `tc-errors`
# cannot host them, because its port driver stops before drop and would compare
# the oracle's rejection against the port's silence.
selfhost-port-drop-errors: host-selfhost-drop $(EXILC_BIN)
	@$(CAPTURE) check port-drop-errors port-drop-accepts || exit 1; \
	fail=0; n=0; \
	for f in src/drop_errors/*.exl; do \
		n=$$((n+1)); \
		oc=$$(cat $${f%.exl}.reference); \
		pt=$$(echo $$f | $(HOST_OUT)/selfhost_drop 2>&1 >/dev/null | head -1); \
		px=$$($(EXILC_BIN) --emit-typed-ir --after-drop --user-only $$f 2>&1 >/dev/null | head -1); \
		if [ "$$px" != "$$oc" ]; then \
			echo "selfhost-port-drop-errors: MISMATCH through $(EXILC_BIN) $$(basename $$f)"; \
			echo "  oracle: $$oc"; echo "  port:   $$px"; fail=1; fi; \
		if [ "$$oc" = "$$pt" ] && [ -n "$$pt" ]; then : ; else \
			echo "selfhost-port-drop-errors: MISMATCH $$(basename $$f)"; \
			echo "  oracle: $$oc"; echo "  port:   $$pt"; fail=1; fi; \
	done; \
	want=$(call tracked_present,src/drop_errors/*.exl); if [ $$n -lt $$want ]; then echo "selfhost-port-drop-errors: walked $$n fixtures, $$want are tracked"; exit 1; fi; \
	if [ $$n -lt 4 ]; then \
	  echo "selfhost-port-drop-errors: only $$n fixtures — the corpus is missing files."; exit 1; fi; \
	an=0; \
	for f in src/drop_accepts/*.exl; do \
		an=$$((an+1)); \
		sed -n 2p $${f%.exl}.reference > $(C_OUT)/dacc_o.err; test "`head -1 $${f%.exl}.reference`" = accepts; ro=$$?; \
		echo $$f | $(HOST_OUT)/selfhost_drop >/dev/null 2>$(C_OUT)/dacc_p.err; rp=$$?; \
		$(EXILC_BIN) --emit-typed-ir --after-drop --user-only $$f >/dev/null 2>$(C_OUT)/dacc_x.err; rx=$$?; \
		if [ $$rx -ne 0 ]; then \
			echo "selfhost-port-drop-errors: NARROWING through $(EXILC_BIN) - it rejects $$(basename $$f)"; \
			head -1 $(C_OUT)/dacc_x.err; fail=1; fi; \
		if [ $$ro -ne 0 ]; then \
			echo "selfhost-port-drop-errors: the REFERENCE rejects $$(basename $$f) — an accept fixture must be accepted by both"; \
			head -1 $(C_OUT)/dacc_o.err; fail=1; \
		elif [ -s $(C_OUT)/dacc_p.err ]; then \
			echo "selfhost-port-drop-errors: NARROWING — the port rejects $$(basename $$f), which the reference accepts"; \
			head -1 $(C_OUT)/dacc_p.err; fail=1; \
		fi; \
	done; \
	want=$(call tracked_present,src/drop_accepts/*.exl); if [ $$an -lt $$want ]; then echo "selfhost-port-drop-errors: walked $$an fixtures, $$want are tracked"; exit 1; fi; \
	if [ $$an -lt 4 ]; then \
	  echo "selfhost-port-drop-errors: only $$an accept fixtures — the rule's non-narrowing side is unmeasured."; exit 1; fi; \
	if [ $$fail -eq 0 ]; then \
	  echo "selfhost-port-drop-errors: clean ($$n rejections + $$an accepts, port == oracle line 1; the accepts pin that the rule does not narrow the language)"; \
	else exit 1; fi

selfhost-port-drop-ir: host-selfhost-drop $(EXILC_BIN)
	@$(CAPTURE) check golden-ir-drop || exit 1; \
	clean=0; unported=0; sig=0; skip=0; xd=0; \
	mask='s/(body .*$$/(body ))/'; \
	for name in $(EXAMPLE_NAMES); do \
		[ -f examples/$$name.exl ] || continue; \
		oc=$$(mktemp); pt=$$(mktemp); ocm=$$(mktemp); ptm=$$(mktemp); px=$$(mktemp); \
		cp $(SELFHOST_IR_DROP)/$$name.ir $$oc; \
		echo "examples/$$name.exl" | $(HOST_OUT)/selfhost_drop >$$pt 2>/dev/null; \
		$(EXILC_BIN) --emit-typed-ir --after-drop --user-only examples/$$name.exl >$$px 2>/dev/null; \
		if [ ! -s $$oc ]; then skip=$$((skip+1)); rm $$oc $$pt $$ocm $$ptm $$px; continue; fi; \
		if ! cmp -s $$oc $$px; then xd=$$((xd+1)); \
			echo "selfhost-port-drop-ir: DIVERGE through $(EXILC_BIN) $$name"; diff $$oc $$px | head -4; fi; \
		rm $$px; \
		sed "$$mask" $$oc >$$ocm; sed "$$mask" $$pt >$$ptm; \
		if diff -q $$oc $$pt >/dev/null; then clean=$$((clean+1)); \
		elif diff -q $$ocm $$ptm >/dev/null; then unported=$$((unported+1)); \
		else sig=$$((sig+1)); \
			echo "selfhost-port-drop-ir: SIG-DIVERGE $$name"; \
			diff $$ocm $$ptm | head -4; fi; \
		rm $$oc $$pt $$ocm $$ptm; \
	done; \
	echo "selfhost-port-drop-ir: $$clean clean; $$unported unported; $$sig SIG-DIVERGE; $$xd differ through $(EXILC_BIN); $$skip skipped (oracle empty)"; \
	if [ $$clean -lt 1 ]; then echo "selfhost-port-drop-ir: nothing compared"; exit 1; fi; \
	if [ $$sig -ne 0 ] || [ $$xd -ne 0 ]; then exit 1; fi

# The port against the goldens the reference wrote: its typed IR and its IR after
# drop, every example.  The port's IR gates compare with the live reference; this
# one compares with what the reference left on disk, which is what holds the
# answer once the reference is retired.
.PHONY: selfhost-port-golden-ir
selfhost-port-golden-ir: $(EXILC_BIN)
	@n=0; fail=0; \
	for name in $(EXAMPLE_NAMES); do \
	  n=$$((n+1)); \
	  for kind in ir ir-drop; do \
	    g=$(SELFHOST_GOLDEN)/$$kind/$$name.ir; \
	    test -s $$g || { echo "selfhost-port-golden-ir: MISSING/EMPTY $$g"; fail=1; continue; }; \
	    rm -f $(C_OUT)/pgi.ir; \
	    case $$kind in \
	      ir) $(EXILC_BIN) --emit-typed-ir --user-only examples/$$name.exl > $(C_OUT)/pgi.ir 2>/dev/null;; \
	      *) $(EXILC_BIN) --emit-typed-ir --after-drop --user-only examples/$$name.exl > $(C_OUT)/pgi.ir 2>/dev/null;; \
	    esac; \
	    cmp -s $$g $(C_OUT)/pgi.ir || { echo "selfhost-port-golden-ir: $$kind drift $$name"; diff $$g $(C_OUT)/pgi.ir | head -4; fail=1; }; \
	  done; \
	done; \
	rm -f $(C_OUT)/pgi.ir; \
	want=$(call tracked_present,$(SELFHOST_IR)/*.ir); \
	if [ $$n -lt $$want ] || [ $$n -lt 1 ]; then echo "selfhost-port-golden-ir: walked $$n examples, $$want typed goldens are tracked"; exit 1; fi; \
	if [ $$fail -eq 0 ]; then echo "selfhost-port-golden-ir: clean ($$n examples, the port's typed IR and IR after drop byte for byte the goldens)"; else exit 1; fi

# The port's own binaries run against `.expected`, on the host catalogue.  The
# reference's builds are checked by verify-host; the port's were compared for a
# handful of examples only.  Each runs under the path the reference's build has,
# because an example may print its argv[0].
.PHONY: selfhost-port-host-run
PORT_RUN_EXAMPLES := $(filter-out multi_file selfhost,$(HOST_EXAMPLES))
selfhost-port-host-run: $(EXILC_BIN) $(SYS_HOST)
	@n=0; fail=0; \
	for name in $(PORT_RUN_EXAMPLES); do \
	  n=$$((n+1)); \
	  exp=examples/$$name.expected; \
	  test -f $$exp || { echo "selfhost-port-host-run: MISSING $$exp"; fail=1; continue; }; \
	  stub=""; [ -f examples/$${name}_stub.c ] && stub="--link examples/$${name}_stub.c"; \
	  rm -f $(HOST_OUT)/phr_bin $(C_OUT)/phr.c; \
	  $(EXILC_BIN) --target host --c-out $(C_OUT)/phr.c --link $(SYS_HOST) $$stub -o $(HOST_OUT)/phr_bin examples/$$name.exl >/dev/null 2>&1; \
	  test -x $(HOST_OUT)/phr_bin || { echo "selfhost-port-host-run: the port did not build $$name"; fail=1; continue; }; \
	  actual=$$(bash -c 'exec -a "$$0" "$$1"' $(HOST_OUT)/$$name $(HOST_OUT)/phr_bin); \
	  expected=$$(cat $$exp); \
	  if [ "$$actual" != "$$expected" ]; then echo "selfhost-port-host-run: OUTPUT $$name"; diff <(echo "$$expected") <(echo "$$actual") | head -4; fail=1; fi; \
	done; \
	rm -f $(HOST_OUT)/phr_bin $(C_OUT)/phr.c; \
	if [ $$n -lt 1 ]; then echo "selfhost-port-host-run: no example walked"; exit 1; fi; \
	if [ $$fail -eq 0 ]; then echo "selfhost-port-host-run: clean ($$n examples built by the port and run, stdout == .expected)"; else exit 1; fi

# Build CI image locally and push to GHCR.  Requires
# `docker login ghcr.io` (e.g. `gh auth token | docker login ghcr.io
# -u <user> --password-stdin`).  Override owner/tag via env, e.g.
# `GHCR_OWNER=foo make build-image` or `CI_IMAGE=... make build-image`.
build-image:
	docker buildx build -f Dockerfile.ci -t $(CI_IMAGE) --push .

clean:
	rm -rf $(OUT)

# Note: `clean` does NOT touch the toolchain or examples/*.expected.
# Use `toolchain-clean` for the cross-compiler.
