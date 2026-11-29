# bbt, the black box tester (https://github.com/LionelDraghi/bbt)
# SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
# SPDX-FileCopyrightText: 2026 Lionel Draghi
#
# Local Makefile for the ToDoMVC Adi2 witness app.
# `make help` lists the targets.

APP := todomvc

# The backend under test, and where its runs are recorded: one flat
# directory per platform and profile, the same as the CLI suites
# (tests/Makefile). The backend names its report instead of taking a
# subdirectory of its own, so that every result of a platform shows in
# one listing: <Platform>/<profile>/<backend>_gui_results.xml.
BACKEND := adi2
PROFILE ?= validation
PLATFORM := $(shell uname -s)
ifeq ($(OS), Windows_NT)
	# cf. tests/Makefile: uname gives MSYS_NT-10.0-* here, and the
	# directory name must not follow the MSYS or Windows version.
	PLATFORM := Windows
endif
RESULTS_DIR ?= ../../../docs/tests_results/$(PLATFORM)/$(PROFILE)

# The suite is the specification itself: its Features chapter holds the
# scenarios, one bbt document for the three backends.
SPEC := ../ToDoMVC.md

# Optional GUI=1 variable: run the scenarios under the interactive bbt
# --gui debugger window. A debug session is not a check: it writes no
# test report.

.PHONY: all help build run check clean

all: build

help:
	@echo "Targets:"
	@echo "  all   - build the app (default target)"
	@echo "  build - build ./$(APP) with Alire"
	@echo "  run   - build then run the app"
	@echo "  check - run the specification scenarios ($(SPEC)) with"
	@echo "          --backend=$(BACKEND), and record the run in"
	@echo "          $(RESULTS_DIR)/$(BACKEND)_gui_results.*"
	@echo "          add GUI=1 to run under the interactive bbt --gui"
	@echo "          debugger window"
	@echo "  clean - remove everything that can be rebuilt, and run residues"

build:
	alr build

run: build
	./$(APP)

check:
	@if [ ! -x ./$(APP) ]; then \
	   echo "No $(APP) binary: run 'make build' first."; \
	   exit 1; \
	fi
	@mkdir -p $(RESULTS_DIR)
	bbt --yes $(BBT_OPTIONS) $(if $(GUI),--gui,) --backend=$(BACKEND) \
	  $(if $(GUI),,--junit $(RESULTS_DIR)/$(BACKEND)_gui_results.xml) \
	  $(if $(GUI),,--index $(RESULTS_DIR)/$(BACKEND)_gui_results.md) \
	  $(SPEC)

clean:
	alr clean
	rm -f todos.state
