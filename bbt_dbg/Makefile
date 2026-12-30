#  ----------------------------------------------------------------------------
#  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
#  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
#  SPDX-FileCopyrightText: 2026, Lionel Draghi
#  ----------------------------------------------------------------------------

.PHONY : all build check clean

all: build

build:
	@ alr -C .. -q exec -- gprbuild -aP $(CURDIR)/dev_config -P $(CURDIR)/bbt_dbg.gpr

check: build
	@ python3 -m unittest discover -s tests -p 'test_*.py' -v

clean:
	@ - alr -C .. -q exec -- gprclean -aP $(CURDIR)/dev_config -P $(CURDIR)/bbt_dbg.gpr
