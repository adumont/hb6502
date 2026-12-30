// WDC 65C02 emulator
//
// SPDX-License-Identifier: GPL-3.0-only

const C = 0x01, Z = 0x02, I = 0x04, D = 0x08, B = 0x10, U = 0x20, V = 0x40, N = 0x80;

// Base cycles. Page crossings, taken branches and decimal mode are added in step()
const CYCLES = [
  7, 6, 2, 1, 5, 3, 5, 5, 3, 2, 2, 1, 6, 4, 6, 5, 2, 5, 5, 1, 5, 4, 6, 5, 2, 4, 2, 1, 6, 4, 6, 5,
  6, 6, 2, 1, 3, 3, 5, 5, 4, 2, 2, 1, 4, 4, 6, 5, 2, 5, 5, 1, 4, 4, 6, 5, 2, 4, 2, 1, 4, 4, 6, 5,
  6, 6, 2, 1, 3, 3, 5, 5, 3, 2, 2, 1, 3, 4, 6, 5, 2, 5, 5, 1, 4, 4, 6, 5, 2, 4, 3, 1, 8, 4, 6, 5,
  6, 6, 2, 1, 3, 3, 5, 5, 4, 2, 2, 1, 6, 4, 6, 5, 2, 5, 5, 1, 4, 4, 6, 5, 2, 4, 4, 1, 6, 4, 6, 5,
  2, 6, 2, 1, 3, 3, 3, 5, 2, 2, 2, 1, 4, 4, 4, 5, 2, 6, 5, 1, 4, 4, 4, 5, 2, 5, 2, 1, 4, 5, 5, 5,
  2, 6, 2, 1, 3, 3, 3, 5, 2, 2, 2, 1, 4, 4, 4, 5, 2, 5, 5, 1, 4, 4, 4, 5, 2, 4, 2, 1, 4, 4, 4, 5,
  2, 6, 2, 1, 3, 3, 5, 5, 2, 2, 2, 3, 4, 4, 6, 5, 2, 5, 5, 1, 4, 4, 6, 5, 2, 4, 3, 3, 4, 4, 7, 5,
  2, 6, 2, 1, 3, 3, 5, 5, 2, 2, 2, 1, 4, 4, 6, 5, 2, 5, 5, 1, 4, 4, 6, 5, 2, 4, 4, 1, 4, 4, 7, 5,
];

export class CPU65C02 {
  /** @param bus an object with read(addr) and write(addr, value) */
  constructor(bus) {
    this.bus = bus;
    this.a = this.x = this.y = 0;
    this.sp = 0xff;
    this.p = U | I;
    this.pc = 0;
    this.cycles = 0;
    this.waiting = false; // WAI
    this.stopped = false; // STP
  }

  reset() {
    this.sp = 0xfd;
    this.p = U | I;
    this.waiting = this.stopped = false;
    this.pc = this.word(0xfffc);
    this.cycles += 7;
  }

  nmi() {
    this.interrupt(0xfffa, false);
    this.cycles += 7;
  }

  irq() {
    this.waiting = false;
    if (this.p & I) return;
    this.interrupt(0xfffe, false);
    this.cycles += 7;
  }

  interrupt(vector, brk) {
    this.waiting = false;
    this.push(this.pc >> 8);
    this.push(this.pc & 0xff);
    this.push(brk ? this.p | U | B : (this.p | U) & ~B);
    this.p = (this.p | I) & ~D;
    this.pc = this.word(vector);
  }

  // Memory
  word(addr) {
    return this.bus.read(addr) | (this.bus.read((addr + 1) & 0xffff) << 8);
  }
  zword(addr) {
    return this.bus.read(addr & 0xff) | (this.bus.read((addr + 1) & 0xff) << 8);
  }
  push(v) {
    this.bus.write(0x100 | this.sp, v);
    this.sp = (this.sp - 1) & 0xff;
  }
  pull() {
    this.sp = (this.sp + 1) & 0xff;
    return this.bus.read(0x100 | this.sp);
  }
  fetch() {
    const v = this.bus.read(this.pc);
    this.pc = (this.pc + 1) & 0xffff;
    return v;
  }
  fetchWord() {
    const lo = this.fetch();
    return lo | (this.fetch() << 8);
  }

  // Address modes. They return the effective address
  imm() {
    const addr = this.pc;
    this.pc = (this.pc + 1) & 0xffff;
    return addr;
  }
  zpx() { return (this.fetch() + this.x) & 0xff; }
  zpy() { return (this.fetch() + this.y) & 0xff; }
  index(base, i, penalty) {
    const addr = (base + i) & 0xffff;
    if (penalty && (addr ^ base) & 0xff00) this.cycles++;
    return addr;
  }
  absx(penalty) { return this.index(this.fetchWord(), this.x, penalty); }
  absy(penalty) { return this.index(this.fetchWord(), this.y, penalty); }
  indx() { return this.zword(this.fetch() + this.x); }
  indy(penalty) { return this.index(this.zword(this.fetch()), this.y, penalty); }
  ind() { return this.zword(this.fetch()); }

  // Operand address of the opcodes xxxx xx01, plus the (zp) ones: ORA AND EOR ADC STA LDA CMP SBC
  alu(op, penalty) {
    switch (op & 0x1f) {
      case 0x01: return this.indx();
      case 0x05: return this.fetch();
      case 0x09: return this.imm();
      case 0x0d: return this.fetchWord();
      case 0x11: return this.indy(penalty);
      case 0x12: return this.ind();
      case 0x15: return this.zpx();
      case 0x19: return this.absy(penalty);
      default: return this.absx(penalty);
    }
  }

  // Operand address of the read-modify-write opcodes: ASL ROL LSR ROR DEC INC
  rmw(op, penalty) {
    switch (op & 0x1f) {
      case 0x06: return this.fetch();
      case 0x0e: return this.fetchWord();
      case 0x16: return this.zpx();
      default: return this.absx(penalty);
    }
  }

  // Flags
  nz(v) {
    this.p = (this.p & ~(N | Z)) | (v & N) | (v ? 0 : Z);
    return v;
  }
  setC(on) { this.p = on ? this.p | C : this.p & ~C; }
  setV(on) { this.p = on ? this.p | V : this.p & ~V; }

  adc(v) {
    const a = this.a, c = this.p & C;
    if (this.p & D) {
      let lo = (a & 15) + (v & 15) + c;
      if (lo > 9) lo = ((lo + 6) & 15) + 16;
      let r = (a & 0xf0) + (v & 0xf0) + lo;
      this.setV(~(a ^ v) & (a ^ r) & 0x80);
      if (r > 0x9f) r += 0x60;
      this.setC(r > 0xff);
      this.a = this.nz(r & 0xff);
      this.cycles++;
    } else {
      const r = a + v + c;
      this.setV(~(a ^ v) & (a ^ r) & 0x80);
      this.setC(r > 0xff);
      this.a = this.nz(r & 0xff);
    }
  }

  sbc(v) {
    if (!(this.p & D)) return this.adc(v ^ 0xff);
    const a = this.a, c = this.p & C;
    const lo = (a & 15) - (v & 15) + c - 1;
    let r = a - v + c - 1;
    this.setV((a ^ v) & (a ^ r) & 0x80);
    this.setC(r >= 0);
    if (r < 0) r -= 0x60;
    if (lo < 0) r -= 6;
    this.a = this.nz(r & 0xff);
    this.cycles++;
  }

  cmp(reg, v) {
    this.setC(reg >= v);
    this.nz((reg - v) & 0xff);
  }
  bit(v) {
    this.p = (this.p & ~(N | V | Z)) | (v & (N | V)) | (this.a & v ? 0 : Z);
  }
  asl(v) {
    this.setC(v & 0x80);
    return this.nz((v << 1) & 0xff);
  }
  rol(v) {
    const c = this.p & C;
    this.setC(v & 0x80);
    return this.nz(((v << 1) | c) & 0xff);
  }
  lsr(v) {
    this.setC(v & 1);
    return this.nz(v >> 1);
  }
  ror(v) {
    const c = this.p & C;
    this.setC(v & 1);
    return this.nz((v >> 1) | (c << 7));
  }
  branch(taken) {
    const offset = (this.fetch() << 24) >> 24;
    if (!taken) return;
    const to = (this.pc + offset) & 0xffff;
    this.cycles += (to ^ this.pc) & 0xff00 ? 2 : 1;
    this.pc = to;
  }

  /** Runs one instruction */
  step() {
    if (this.waiting || this.stopped) {
      this.cycles++;
      return;
    }
    const bus = this.bus;
    const op = this.fetch();
    let m;
    this.cycles += CYCLES[op];

    switch (op) {
      // ORA AND EOR ADC STA LDA CMP SBC
      case 0x01: case 0x05: case 0x09: case 0x0d: case 0x11: case 0x12: case 0x15: case 0x19: case 0x1d:
        this.a = this.nz(this.a | bus.read(this.alu(op, true))); break;
      case 0x21: case 0x25: case 0x29: case 0x2d: case 0x31: case 0x32: case 0x35: case 0x39: case 0x3d:
        this.a = this.nz(this.a & bus.read(this.alu(op, true))); break;
      case 0x41: case 0x45: case 0x49: case 0x4d: case 0x51: case 0x52: case 0x55: case 0x59: case 0x5d:
        this.a = this.nz(this.a ^ bus.read(this.alu(op, true))); break;
      case 0x61: case 0x65: case 0x69: case 0x6d: case 0x71: case 0x72: case 0x75: case 0x79: case 0x7d:
        this.adc(bus.read(this.alu(op, true))); break;
      case 0x81: case 0x85: case 0x8d: case 0x91: case 0x92: case 0x95: case 0x99: case 0x9d:
        bus.write(this.alu(op, false), this.a); break;
      case 0xa1: case 0xa5: case 0xa9: case 0xad: case 0xb1: case 0xb2: case 0xb5: case 0xb9: case 0xbd:
        this.a = this.nz(bus.read(this.alu(op, true))); break;
      case 0xc1: case 0xc5: case 0xc9: case 0xcd: case 0xd1: case 0xd2: case 0xd5: case 0xd9: case 0xdd:
        this.cmp(this.a, bus.read(this.alu(op, true))); break;
      case 0xe1: case 0xe5: case 0xe9: case 0xed: case 0xf1: case 0xf2: case 0xf5: case 0xf9: case 0xfd:
        this.sbc(bus.read(this.alu(op, true))); break;

      // Shifts, INC, DEC
      case 0x06: case 0x0e: case 0x16: case 0x1e:
        m = this.rmw(op, true); bus.write(m, this.asl(bus.read(m))); break;
      case 0x26: case 0x2e: case 0x36: case 0x3e:
        m = this.rmw(op, true); bus.write(m, this.rol(bus.read(m))); break;
      case 0x46: case 0x4e: case 0x56: case 0x5e:
        m = this.rmw(op, true); bus.write(m, this.lsr(bus.read(m))); break;
      case 0x66: case 0x6e: case 0x76: case 0x7e:
        m = this.rmw(op, true); bus.write(m, this.ror(bus.read(m))); break;
      case 0xc6: case 0xce: case 0xd6: case 0xde:
        m = this.rmw(op, false); bus.write(m, this.nz((bus.read(m) - 1) & 0xff)); break;
      case 0xe6: case 0xee: case 0xf6: case 0xfe:
        m = this.rmw(op, false); bus.write(m, this.nz((bus.read(m) + 1) & 0xff)); break;
      case 0x0a: this.a = this.asl(this.a); break;
      case 0x2a: this.a = this.rol(this.a); break;
      case 0x4a: this.a = this.lsr(this.a); break;
      case 0x6a: this.a = this.ror(this.a); break;
      case 0x1a: this.a = this.nz((this.a + 1) & 0xff); break;
      case 0x3a: this.a = this.nz((this.a - 1) & 0xff); break;
      case 0xe8: this.x = this.nz((this.x + 1) & 0xff); break;
      case 0xca: this.x = this.nz((this.x - 1) & 0xff); break;
      case 0xc8: this.y = this.nz((this.y + 1) & 0xff); break;
      case 0x88: this.y = this.nz((this.y - 1) & 0xff); break;

      // LDX LDY STX STY STZ
      case 0xa2: this.x = this.nz(this.fetch()); break;
      case 0xa6: this.x = this.nz(bus.read(this.fetch())); break;
      case 0xae: this.x = this.nz(bus.read(this.fetchWord())); break;
      case 0xb6: this.x = this.nz(bus.read(this.zpy())); break;
      case 0xbe: this.x = this.nz(bus.read(this.absy(true))); break;
      case 0xa0: this.y = this.nz(this.fetch()); break;
      case 0xa4: this.y = this.nz(bus.read(this.fetch())); break;
      case 0xac: this.y = this.nz(bus.read(this.fetchWord())); break;
      case 0xb4: this.y = this.nz(bus.read(this.zpx())); break;
      case 0xbc: this.y = this.nz(bus.read(this.absx(true))); break;
      case 0x86: bus.write(this.fetch(), this.x); break;
      case 0x8e: bus.write(this.fetchWord(), this.x); break;
      case 0x96: bus.write(this.zpy(), this.x); break;
      case 0x84: bus.write(this.fetch(), this.y); break;
      case 0x8c: bus.write(this.fetchWord(), this.y); break;
      case 0x94: bus.write(this.zpx(), this.y); break;
      case 0x64: bus.write(this.fetch(), 0); break;
      case 0x74: bus.write(this.zpx(), 0); break;
      case 0x9c: bus.write(this.fetchWord(), 0); break;
      case 0x9e: bus.write(this.absx(false), 0); break;

      // CPX CPY BIT TSB TRB
      case 0xe0: this.cmp(this.x, this.fetch()); break;
      case 0xe4: this.cmp(this.x, bus.read(this.fetch())); break;
      case 0xec: this.cmp(this.x, bus.read(this.fetchWord())); break;
      case 0xc0: this.cmp(this.y, this.fetch()); break;
      case 0xc4: this.cmp(this.y, bus.read(this.fetch())); break;
      case 0xcc: this.cmp(this.y, bus.read(this.fetchWord())); break;
      case 0x24: this.bit(bus.read(this.fetch())); break;
      case 0x2c: this.bit(bus.read(this.fetchWord())); break;
      case 0x34: this.bit(bus.read(this.zpx())); break;
      case 0x3c: this.bit(bus.read(this.absx(true))); break;
      case 0x89: // BIT # only changes Z
        this.p = (this.p & ~Z) | (this.a & this.fetch() ? 0 : Z); break;
      case 0x04: case 0x0c: case 0x14: case 0x1c: {
        m = op & 0x08 ? this.fetchWord() : this.fetch();
        const v = bus.read(m);
        this.p = (this.p & ~Z) | (this.a & v ? 0 : Z);
        bus.write(m, op & 0x10 ? v & ~this.a : v | this.a);
        break;
      }

      // Transfers and flags
      case 0xaa: this.x = this.nz(this.a); break;
      case 0xa8: this.y = this.nz(this.a); break;
      case 0x8a: this.a = this.nz(this.x); break;
      case 0x98: this.a = this.nz(this.y); break;
      case 0xba: this.x = this.nz(this.sp); break;
      case 0x9a: this.sp = this.x; break;
      case 0x18: this.p &= ~C; break;
      case 0x38: this.p |= C; break;
      case 0x58: this.p &= ~I; break;
      case 0x78: this.p |= I; break;
      case 0xb8: this.p &= ~V; break;
      case 0xd8: this.p &= ~D; break;
      case 0xf8: this.p |= D; break;

      // Stack
      case 0x48: this.push(this.a); break;
      case 0xda: this.push(this.x); break;
      case 0x5a: this.push(this.y); break;
      case 0x08: this.push(this.p | U | B); break;
      case 0x68: this.a = this.nz(this.pull()); break;
      case 0xfa: this.x = this.nz(this.pull()); break;
      case 0x7a: this.y = this.nz(this.pull()); break;
      case 0x28: this.p = (this.pull() | U) & ~B; break;

      // Jumps
      case 0x4c: this.pc = this.fetchWord(); break;
      case 0x6c: this.pc = this.word(this.fetchWord()); break;
      case 0x7c: this.pc = this.word(this.absx(false)); break;
      case 0x20:
        m = this.fetchWord();
        this.push(((this.pc - 1) >> 8) & 0xff);
        this.push((this.pc - 1) & 0xff);
        this.pc = m;
        break;
      case 0x60:
        m = this.pull();
        this.pc = ((m | (this.pull() << 8)) + 1) & 0xffff;
        break;
      case 0x40:
        this.p = (this.pull() | U) & ~B;
        m = this.pull();
        this.pc = m | (this.pull() << 8);
        break;
      case 0x00:
        this.pc = (this.pc + 1) & 0xffff;
        this.interrupt(0xfffe, true);
        break;

      // Branches
      case 0x80: this.branch(true); break;
      case 0x10: this.branch(!(this.p & N)); break;
      case 0x30: this.branch(this.p & N); break;
      case 0x50: this.branch(!(this.p & V)); break;
      case 0x70: this.branch(this.p & V); break;
      case 0x90: this.branch(!(this.p & C)); break;
      case 0xb0: this.branch(this.p & C); break;
      case 0xd0: this.branch(!(this.p & Z)); break;
      case 0xf0: this.branch(this.p & Z); break;

      case 0xcb: this.waiting = true; break;
      case 0xdb: this.stopped = true; break;

      default:
        if ((op & 0x07) === 0x07) {
          const mask = 1 << ((op >> 4) & 7);
          m = this.fetch();
          const v = bus.read(m);
          if (op & 0x08) this.branch(op & 0x80 ? v & mask : !(v & mask)); // BBR BBS
          else bus.write(m, op & 0x80 ? v | mask : v & ~mask); // RMB SMB
        } else if ((op & 0x0f) === 0x0c) {
          this.fetchWord(); // 3 byte NOPs: 5C DC FC
        } else if ((op & 0x0f) === 0x02 || (op & 0x0f) === 0x04) {
          this.fetch(); // 2 byte NOPs
        }
        // Everything else is a 1 byte NOP
    }
  }
}
