# Alex FORTH for 6502
#
# Copyright (C) 2021-2023 Alexandre Dumont <adumont@gmail.com>
#
# SPDX-License-Identifier: GPL-3.0-only

# build tools & options
CL65 = cl65
CLFLAGS  = -v -d -t none -O --cpu 65c02 -C $(LIB)/sbc.cfg\
  -l  $(basename $@).lst\
  -m  $(basename $@).map\
  -Ln $(basename $@).lbl

LIB=lib

.DEFAULT_GOAL := run

### Version file ###

# we compare the output with the version saved.
# if not the same we update it
version.dat: version.sh .force
	./version.sh | cmp -s - $@ || ./version.sh > $@

### STAGE 1

# Builds forth-stage1.bin
%-stage1.bin: %.s version.dat
	$(CL65) $(CLFLAGS) -o $@ $<

FPPFLAGS ?=

# Stamp file that tracks FPPFLAGS — forces rebuild when flags change
.f.ppflags: .force
	@echo "$(FPPFLAGS)" | cmp -s - $@ || echo "$(FPPFLAGS)" > $@

# Preprocess .f files with cpp (expand #include, #ifdef, etc.)
%.f.p: %.f .f.ppflags
	cpp -P -traditional-cpp $(FPPFLAGS) $< > $@

# Files included by bootstrap.f
bootstrap.f.p: lisp.f ski.f

# Minify the bootstrap code (remove \ comments and empty lines)
%.f.min: %.f.p
	sed -e 's/ \\ .*//; s/^\\ .*//; s/^\s*//' $< | grep -v '^\s*$$' > $@

# Builds the 3 .dat files, cross-compiling the bootstrap.f code
%.dat: forth-stage1.bin bootstrap.f.min
	uv run xcompiler.py -r forth-stage1.bin -l bootstrap.f.min -s forth-stage1.lbl

stage1: rom.dat ram.dat last.dat

### STAGE 2

# At the moment, LINKING <=> STAGE2
# TODO: replace with STAGE1 flag and invert logic (ifdef => ifndef)

## For the Emulator

# Builds the emulator image, using LINKING flag!
forth-emu.bin: forth.s rom.dat ram.dat last.dat
	$(CL65) $(CLFLAGS) --asm-define LINKING -o $@ $<

emu: forth-emu.bin

run: forth-emu.bin
	uv run py65forth.py -r $<

debug: forth-emu.bin
	uv run debugger.py -r $<

lisp: FPPFLAGS = -DBOOTSTRAP_LISP
lisp: run

test: FPPFLAGS = -DBOOTSTRAP_LISP -DBOOTSTRAP_SKI -DBOOTSTRAP_TEST_SKI
test: forth-emu.bin
	uv run python -m pytest

## For the HW 6502 computer

# Builds the hw image (using ACIA flag!)
forth-hw.bin: forth.s rom.dat ram.dat last.dat
	$(CL65) $(CLFLAGS) --asm-define ACIA --asm-define LINKING -o $@ $<

hw: forth-hw.bin

flash: forth-hw.bin
	minipro -p AT28C256 -w $<

## HELP

help:
	@echo "usage: make [run | lisp | debug | test | flash]"
	@echo ""
	@echo "  run:    build and execute the rom in 6502 emulator"
	@echo "  lisp:   same as run, with the LISP included in the rom"
	@echo "  debug:  build and debug the rom in 6502 debugger"
	@echo "  test:   build and run pytest test suite"
	@echo "  flash:  build and flash the rom for 6502 hw computer"

clean:
	-rm -f lib/*.o *.o *.hex *.map *.bin *.h *.lbl *.dat *.f.p *.f.min *.lst .f.ppflags

.PHONY: .force test lisp
