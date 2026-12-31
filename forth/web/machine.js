// The computer: RAM, ROM, VIA and the console of the AlexForth emulator image
//
// SPDX-License-Identifier: GPL-3.0-only

import { CPU65C02 } from "./cpu65c02.js";
import { VIA65C22 } from "./via65c22.js";

export const CLOCK = 1843200; // Hz, same as the real board

// Same addresses as in py65forth.py
const PUTC = 0xf001;
const GETC = 0xf004;
const ROM = 0x8000;
// The same address as in the real board
const VIA = 0x6000;
const isVia = (addr) => (addr & 0xfff0) === VIA;

export class Machine {
  constructor(rom, onOutput) {
    this.mem = new Uint8Array(0x10000);
    this.mem.set(rom, ROM);
    this.onOutput = onOutput;
    this.input = [];
    this.lastPoll = 0;
    this.idle = false;
    this.cpu = new CPU65C02(this);
    this.cpu.reset();
    this.rested = 0; // cycles spent waiting for a key, not run by the CPU
    this.via = new VIA65C22(() => this.cpu.cycles + this.rested);
  }

  read(addr) {
    if (isVia(addr)) return this.via.read(addr & 0x0f);
    return addr === GETC ? this.getc() : this.mem[addr];
  }

  write(addr, value) {
    if (isVia(addr)) this.via.write(addr & 0x0f, value);
    else if (addr < ROM) this.mem[addr] = value;
    else if (addr === PUTC) this.onOutput(value);
  }

  // The ROM polls GETC until it's not 0. When it does it in a tight loop there's
  // nothing else to do, so we can stop until a key is pressed
  getc() {
    if (this.input.length) return this.input.shift();
    const now = this.cpu.cycles;
    this.idle = now - this.lastPoll < 10;
    this.lastPoll = now;
    return 0;
  }

  send(text) {
    for (const char of text) {
      const code = char.charCodeAt(0);
      if (code > 0 && code < 0x80) this.input.push(code);
    }
    this.idle = false;
  }

  /** Back to the prompt, keeping the memory, like the NMI button in the board */
  nmi() {
    this.input.length = 0;
    this.idle = false;
    this.cpu.nmi();
  }

  /** Runs until it waits for input or that many cycles pass. Returns the cycles run */
  run(cycles) {
    const { cpu, via } = this;
    if (via.ier && via.irq()) this.idle = false;
    const start = cpu.cycles;
    const end = start + cycles;
    while (!this.idle && cpu.cycles < end) {
      if (via.ier && via.irq()) cpu.irq();
      cpu.step();
    }
    return cpu.cycles - start;
  }

  /** While it waits for input the CPU is stopped, but the timers of the VIA go on */
  rest(cycles) {
    if (this.idle && cycles > 0) this.rested += Math.floor(cycles);
  }
}
