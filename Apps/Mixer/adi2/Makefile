# bbt, the black box tester (https://github.com/LionelDraghi/bbt)
# SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
# SPDX-FileCopyrightText: 2026 Lionel Draghi
#
# Local Makefile for the Mixer adi2 witness app.
# `make help` lists the targets.

APP := mixer

# The backend under test: the Adi2 development bridge, the same
# instance the ToDoMVC adi2 app runs on (cf. alire.toml, the pinned
# commit and the development build profile). The bridge serializes no
# value, so the spec's valued steps (G085, G090) are what the adi2
# column of docs/gui_matrix.md declares unsupported.
#
# Local results go to tests/results/; CI can override RESULTS_DIR with
# the published docs/tests_results/<platform>/<profile>/ directory.
BACKEND := adi2
PROFILE ?= validation
PLATFORM := $(shell uname -s)
ifeq ($(OS), Windows_NT)
	PLATFORM := Windows
endif
RESULTS_DIR ?= ../../../tests/results
REPORT := $(APP)_$(BACKEND)_gui_results

# The suite is the specification itself: its Features chapter holds the
# scenarios, one bbt document for the three backends.
SPEC := ../Mixer.md

.PHONY: all help build run check clean

all: build

help:
	@echo "Targets:"
	@echo "  all   - build the app (default target)"
	@echo "  build - build ./$(APP) with Alire"
	@echo "  run   - build then start the app (the Adi2 window)"
	@echo "  check - run the specification scenarios ($(SPEC)) on"
	@echo "          the Adi2 bridge, and record the run in"
	@echo "          $(RESULTS_DIR)/$(REPORT).*"
	@echo "          BBT_OPTIONS is forwarded (e.g. --keep_going)"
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
	bbt --yes $(BBT_OPTIONS) --backend=$(BACKEND) \
	  --junit $(RESULTS_DIR)/$(REPORT).xml \
	  --index $(RESULTS_DIR)/$(REPORT).md \
	  $(SPEC)

clean:
	alr clean
	rm -f $(APP).state
