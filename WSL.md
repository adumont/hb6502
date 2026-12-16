# WSL Development Guide for Testing

This guide provides instructions for running tests in the AlexForth 6502 development environment using WSL (Windows Subsystem for Linux).

## Prerequisites

### Working Directory Setup
- The Forth project is located at `/home/adumont/projects/hb6502/forth`
- All commands should be executed from this directory or its subdirectories

### WSL Configuration
Commands should be run using WSL with the Ubuntu-22.04 distribution and login shell (`-l`) to properly source the shell profile:

```bash
wsl -d Ubuntu-22.04 -e bash -l -c 'command'
```

### Key WSL Command Pattern
- `-d Ubuntu-22.04` specifies the WSL distribution
- `-e bash` uses `exec` mode for proper shell handling
- `-l` uses a login shell to source `.bashrc`/`.profile`
- `-c` executes the command string

## Quick Start

### 1. Set PATH for Tools
Ensure `uv` (Python tool installer) is in your PATH. Login shell automatically sources the proper profile which adds `$HOME/.local/bin` to PATH.

### 2. Environment Check
```bash
wsl -d Ubuntu-22.04 -e bash -l -c 'cd /home/adumont/projects/hb6502/forth && which uv && uv --version'
```

## Building Forth Emulator with SKI Combinators

### Build Forth Binary
```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
rm -f rom.dat ram.dat last.dat forth-emu.bin bootstrap.f.p bootstrap.f.min .f.ppflags
export FPPFLAGS="-DBOOTSTRAP_SKI -DBOOTSTRAP_TEST_SKI"
make emu
echo "Build completed. Forth emulator ready at forth-emu.bin"
'
```

### Environment Variables for Testing
- `FPPFLAGS="-DBOOTSTRAP_SKI -DBOOTSTRAP_TEST_SKI"` enables both SKI and test features
- `make emu` builds the emulator binary

## Running Tests

### Method 1: Using make test
```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
rm -f rom.dat ram.dat last.dat forth-emu.bin bootstrap.f.p bootstrap.f.min .f.ppflags
make test
'
```

### Method 2: Manual Build + Test Execution
```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
# Preprocessing with SKI flags
export FPPFLAGS="-DBOOTSTRAP_SKI -DBOOTSTRAP_TEST_SKI"
make bootstrap.f.min

# Build ROM with new SKI combinators  
make rom.dat

# Build emulator
make forth-emu.bin

# Run pytest
uv run pytest -v
'
```

## Detailed Test Execution Steps

### Step 1: Preprocess with CPP
The Makefile uses `cpp` to preprocess Forth source files (`.f` → `.f.p`) with `#include`, `#ifdef`, etc.

```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
export FPPFLAGS="-DBOOTSTRAP_SKI -DBOOTSTRAP_TEST_SKI"
make bootstrap.f.min
'
```

### Step 2: Compile ROM
`xcompiler.py` compiles the Forth code in the ROM:

```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
uv run xcompiler.py -r forth-stage1.bin -l bootstrap.f.min -s forth-stage1.lbl
'
```

### Step 3: Build Emulator
`cl65` (CC65) assembles the Forth emulator:

```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
export FPPFLAGS="-DBOOTSTRAP_SKI -DBOOTSTRAP_TEST_SKI"
make forth-emu.bin
'
```

### Step 4: Run Tests
```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
uv run pytest -v
'
```

## Common Commands

### Clean Build
```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
make clean
'
```

### View Test Results
```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
uv run pytest tests/ -v --tb=short
'
```

### Specific Test Category
```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
uv run pytest tests/test_ski_FACTORIAL.py -v
'
```

## Troubleshooting

### Issue: `make test` hangs
**Cause**: Usually the cross-compilation is stuck: an SKI expression in `ski.f` that never ends, or a source line longer than 128 characters. A normal build takes a few seconds.
**Solution**:
```bash
wsl -d Ubuntu-22.04 -e bash -l -c '
cd /home/adumont/projects/hb6502/forth
export FPPFLAGS="-DBOOTSTRAP_SKI -DBOOTSTRAP_TEST_SKI"
make clean
make emu
timeout 60 make test || echo "Build timed out - check build logs"
'
```

### Issue: PATH doesn't contain `uv`
**Cause**: Login shell might not be properly set up.
**Solution**: Ensure you're using `-l` flag for login shells.

### Issue: Version of Python Tools
**Solution**: Use `uv` which manages Python environments automatically:
```bash
wsl -d Ubuntu-22.04 -e bash -l -c 'cd /home/adumont/projects/hb6502/forth && uv --version'
```

## WSL Command Variations

Different ways to run the same command:

### Direct WSL Command (without login shell)
```bash
wsl -d Ubuntu-22.04 -- bash -c 'cd /home/adumont/projects/hb6502/forth && make test'
```

### With `wsl --user` (if needed)
```bash
wsl -d Ubuntu-22.04 --user adumont -- bash -c 'cd /home/adumont/projects/hb6502/forth && make test'
```

## Development Workflow

1. **Development**:
```bash
wsl -d Ubuntu-22.04 -e bash -l -c 'cd /home/adumont/projects/hb6502/forth && FPPFLAGS="-DBOOTSTRAP_SKI -DBOOTSTRAP_TEST_SKI" make emu'
```

2. **Testing**:
```bash
wsl -d Ubuntu-22.04 -e bash -l -c 'cd /home/adumont/projects/hb6502/forth && uv run pytest -v'
```

3. **Debugging**:
```bash
wsl -d Ubuntu-22.04 -e bash -l -c 'cd /home/adumont/projects/hb6502/forth && make clean && make emu && uv run pytest -v --pdb'
```

## Notes

- All commands should be run in WSL, not PowerShell, as specified by the project requirements
- The `-l` (login) flag is crucial for proper PATH setup and environment sourcing
- `uv run` ensures Python packages are installed in the correct environment
- `make clean` is helpful when troubleshooting build issues
- Building the Forth emulator is necessary before running SKI tests