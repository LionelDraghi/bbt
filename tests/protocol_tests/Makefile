#  ----------------------------------------------------------------------------
#  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
#  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
#  SPDX-FileCopyrightText: 2026, Lionel Draghi
#  ----------------------------------------------------------------------------

.PHONY : all build check clean

all: check

build:
	@ alr -q build

check: build
	@ ./test_control_protocol$(EXE_SUFFIX)

clean:
	@ - alr clean
