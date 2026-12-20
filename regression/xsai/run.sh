#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
export NOOP_HOME=$PWD
REF_SO=${REF_SO:-"$PWD/NEMU/build/riscv64-nemu-interpreter-so"}

prefix=build/xsai-fs
riscv64-unknown-elf-gcc -march=rv64imafd_zicsr -mabi=lp64d -nostdlib -Ttext=0x80000000 \
  regression/xsai/fs.S -o "$prefix.elf"
riscv64-unknown-elf-objcopy -O binary "$prefix.elf" "$prefix.bin"
good=$(riscv64-unknown-elf-nm "$prefix.elf" | awk '$3 == "good" {sub(/^0+/, "", $1); print $1}')
test -n "$good"
build/emu -F bootrom/bootrom.img -i "$prefix.bin" --diff "$REF_SO" -C 100000 | tee "$prefix.log"
grep -q 'Difftest enabled' "$prefix.log"
grep -Eq "HIT GOOD TRAP at pc = 0x0*$good([^[:xdigit:]]|$)" "$prefix.log"
