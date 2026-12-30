#  ----------------------------------------------------------------------------
#  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
#  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
#  SPDX-FileCopyrightText: 2026, Lionel Draghi
#  ----------------------------------------------------------------------------

.PHONY : all build check clean

all: check

build:
	@ alr -C ../.. -q exec -- gprbuild -P $(CURDIR)/execution_control_tests.gpr

check: build
	@ ./test_execution_control$(EXE_SUFFIX)
	@ ./test_remote_control$(EXE_SUFFIX)

clean:
	@ - alr -C ../.. -q exec -- gprclean -P $(CURDIR)/execution_control_tests.gpr
