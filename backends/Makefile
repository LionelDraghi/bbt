# bbt, the black box tester (https://github.com/LionelDraghi/bbt)
# SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
# SPDX-FileCopyrightText: 2026 Lionel Draghi
#
# Makefile for the GUI backend crates (cf. docs/backends.md and the
# crate restructuring proposal). Builds the backend crates and runs
# the GUI suite of the application under test (cf. APPLICATION below):
# the scenarios of its own specification document, in
# Apps/<APPLICATION>/, against the implementation that backend drives.
#
# The bbt core must be built first at the repository root (make
# build): the backends link its static libbbt.a, and their test runs
# go through its --gui launcher. Adding a backend is a matter of
# adding its parameter lines below (the build-%, check-% and
# witness-% pattern rules do the rest) and, once implemented, of
# adding it to IMPLEMENTED.
#
# Run from the backends directory (make -C backends or cd backends).

ROOT := $(abspath ..)

ifeq ($(OS), Windows_NT)
CORE := $(ROOT)/bbt.exe
else
CORE := $(ROOT)/bbt
endif

# Implemented backends (cf. the restructuring plan: step 2 gtk4,
# step 3 webapp, step 4 adi2)
IMPLEMENTED := gtk4 webapp adi2

# The application under test is the second axis: each backend drives
# the witness app of its kind in Apps/<APPLICATION>/, so a backend
# serves more than one application (cf. Apps/README.md). The name is
# not APP, which the witness Makefiles use for their own binary.
#   make check-gtk4                          # Apps/ToDoMVC, the default
#   make check-gtk4 APPLICATION=Mixer        # Apps/Mixer
APPLICATION ?= ToDoMVC

# RESULTS_ROOT is repository-root-relative; RESULTS_DIR is relative to
# this Makefile. The root and tests Makefiles pass both when delegating.
RESULTS_ROOT ?= tests/results
RESULTS_DIR ?= ../$(RESULTS_ROOT)

# Per-backend parameters: the project file (each one withs the
# common library project transitively), the witness application
# directory, and the built executable path (Exec_Dir ./. in each
# .gpr). Witness apps live in Apps/, are CI-bound test targets, not
# products. The application sub-directory name is per backend: the
# webapp backend drives the `web/` projection.
gtk4_SUBDIR   := gtk4
webapp_SUBDIR := web
adi2_SUBDIR   := adi2

gtk4_GPR     := gtk4/bbt_gtk4.gpr
gtk4_WITNESS := $(ROOT)/Apps/$(APPLICATION)/$(gtk4_SUBDIR)
gtk4_EXE     := gtk4/bbt_gtk4

# The webapp backend drives the witness through a browser: it needs a
# chromedriver and a chromium/chrome binary in the PATH, and no display
# (headless by default).
webapp_GPR     := webapp/bbt_webapp.gpr
webapp_WITNESS := $(ROOT)/Apps/$(APPLICATION)/$(webapp_SUBDIR)
webapp_EXE     := webapp/bbt_webapp

# The adi2 backend drives its witness through Adi2's own development
# bridge (Adi.MCP, file IPC): no driver, no accessibility bus, but the
# witness itself needs a display, and a development-profile build of
# Adi2 (the bridge is compiled in that profile only).
adi2_GPR     := adi2/bbt_adi2.gpr
adi2_WITNESS := $(ROOT)/Apps/$(APPLICATION)/$(adi2_SUBDIR)
adi2_EXE     := adi2/bbt_adi2

# The per-backend targets are matched by the pattern rules below:
# they must NOT be phony, as GNU make skips the implicit rule search
# (including explicit pattern rules) for phony targets. They are
# nevertheless always run, as no file of these names is ever created.
.PHONY: all check build clean help

help:
	@echo "Usage: make [target]  (in backends/)"
	@echo ""
	@echo "Targets:"
	@echo "  check, all  : build, then check every implemented backend"
	@echo "                ($(IMPLEMENTED))"
	@echo "  build       : build every implemented backend (the common"
	@echo "                library is built transitively by each .gpr)"
	@echo "  check-<b>   : build backend <b> and run the application's"
	@echo "                suite against its witness (local session"
	@echo "                with display and AT-SPI bus for gtk4)"
	@echo "  APPLICATION=<app>"
	@echo "              : the witness application under test, an Apps/"
	@echo "                sub-directory ($(APPLICATION) by default)"
	@echo "  build-<b>   : build backend <b> only"
	@echo "  witness-<b> : build the witness app of backend <b>"
	@echo "  clean       : remove the backend build and test residues"
	@echo ""
	@echo "The backends take their parameter lines from IMPLEMENTED:"
	@echo "  build-<b>, check-<b>, witness-<b> for $(IMPLEMENTED)"

build: $(foreach b,$(IMPLEMENTED),build-$(b))
	@:

check: $(foreach b,$(IMPLEMENTED),check-$(b))
	@:

all: check
	@:

# Each check-<b> records the run in the selected results directory:
# tests/results locally, or docs/tests_results/<platform>/<profile>/
# when CI overrides RESULTS_DIR. The witness Makefile names the reports
# after the backend. This doc target keeps the doc chain uniform (the
# root make doc calls it like the tests/ one) and is the place holder
# for the future generated docs of the backend crates.
doc:
	echo === doc prod
	echo OK

build-%:
	@ if [ ! -x $(CORE) ]; then \
	    echo "Error: no bbt core build at the repository root:"; \
	    echo "run 'make build' at the repository root first"; \
	    exit 1; \
	  fi
	@ if [ -z "$($*_GPR)" ]; then \
	    echo "Error: no '$*' backend (implemented: $(IMPLEMENTED))"; \
	    exit 1; \
	  fi
	alr exec -- gprbuild -q -P $($*_GPR)

# The suite entry point of each backend: build, then run the witness
# check (the Makefile of Apps/<APPLICATION>/<kind>/), with the freshly
# built core and backend executable first in PATH, so that the
# witness 'bbt --backend=<kind>' finds the backend built here. Extra bbt
# options (e.g. BBT_OPTIONS=--keep_going) are forwarded.
check-%: build-%
	@ if [ -z "$($*_WITNESS)" ]; then \
	    echo "Error: no witness configured for backend '$*'"; \
	    exit 1; \
	  fi
	@ echo "=== checking the $* backend"
	export PATH="$(ROOT):$(ROOT)/backends/$*:$$PATH"; \
	$(MAKE) -s check --directory=$($*_WITNESS) \
	  RESULTS_DIR=../../../$(RESULTS_ROOT)

witness-%:
	@ if [ -z "$($*_WITNESS)" ]; then \
	    echo "Error: no witness configured for backend '$*'"; \
	    exit 1; \
	  fi
	$(MAKE) -C $($*_WITNESS) build

clean:
	@ - rm -rf common/obj common/lib \
	  $(foreach b,$(IMPLEMENTED),$(b)/obj $($(b)_EXE))
	@ - rm -rf $(foreach b,$(IMPLEMENTED),$(b)/html $(b)/js $(b)/css)
	@echo OK
