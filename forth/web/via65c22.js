// WDC 65C22 VIA emulator: both ports, both timers and the interrupts
//
// CA1, CA2, CB1 and CB2 aren't connected to anything, so there are no handshakes, input
// latches or shift register: SR and PCR only keep what's written to them.
//
// SPDX-License-Identifier: GPL-3.0-only

const ORB = 0, ORA = 1, DDRB = 2, DDRA = 3, T1CL = 4, T1CH = 5, T1LL = 6, T1LH = 7;
const T2CL = 8, T2CH = 9, SR = 10, ACR = 11, PCR = 12, IFR = 13, IER = 14, ORA_NH = 15;

const T1 = 0x40, T2 = 0x20; // bits in IFR and IER
const PB7_OUT = 0x80, FREE_RUN = 0x40, COUNT_PB6 = 0x20; // bits in ACR

export class VIA65C22 {
  /** @param clock a function that returns the cycles since the start */
  constructor(clock) {
    this.clock = clock;
    this.last = clock();
    this.inputs = 0; // levels that the outside world puts in PB0-PB7
    this.ora = this.orb = this.ddra = this.ddrb = 0;
    this.sr = this.acr = this.pcr = this.ifr = this.ier = 0;
    this.t1 = this.t1latch = this.t2 = 0xffff;
    this.t2latch = 0xff;
    this.t1armed = this.t2armed = false;
    this.pb7 = 0x80; // the output of T1
    this.lit = new Float64Array(8); // cycles that each pin of port A has been high
    this.litSince = this.last;
  }

  /** Brings the timers up to date */
  update() {
    const now = this.clock();
    const cycles = now - this.last;
    this.last = now;
    if (!cycles) return;
    for (let i = 0, pins = this.portA; pins; i++, pins >>= 1) if (pins & 1) this.lit[i] += cycles;

    // After 0 the counters go to $FFFF, here -1, and that's when the flag is set
    const running = this.t1 >= 0;
    this.t1 -= cycles;
    if (this.acr & FREE_RUN) {
      if (this.t1 < 0) {
        const period = this.t1latch + 2;
        const over = -1 - this.t1;
        const times = Math.floor(over / period) + (running ? 1 : 0);
        if (over) this.t1 = this.t1latch - ((over - 1) % period);
        if (times) this.ifr |= T1;
        if (times & 1) this.pb7 ^= 0x80;
      }
    } else if (this.t1 < 0) {
      if (this.t1armed) {
        this.ifr |= T1;
        this.pb7 = 0x80;
      }
      this.t1armed = false;
      this.t1 &= 0xffff;
    }
    if (!(this.acr & COUNT_PB6)) this.countT2(cycles);
  }

  countT2(n) {
    this.t2 -= n;
    if (this.t2 >= 0) return;
    if (this.t2armed) this.ifr |= T2;
    this.t2armed = false;
    this.t2 &= 0xffff;
  }

  get portA() {
    return this.ora & this.ddra; // the LEDs pull the other pins down
  }

  get portB() {
    const pins = (this.orb & this.ddrb) | (this.inputs & ~this.ddrb);
    return this.acr & PB7_OUT ? (pins & 0x7f) | this.pb7 : pins;
  }

  /** Changes what's connected to port B */
  setInputs(value) {
    this.update();
    const falling = this.inputs & ~value & ~this.ddrb;
    this.inputs = value;
    if (falling & 0x40 && this.acr & COUNT_PB6) this.countT2(1);
  }

  /** How long each pin of port A was high since the last call, from 0 to 1 */
  brightness() {
    this.update();
    const cycles = this.last - this.litSince;
    this.litSince = this.last;
    const result = Array.from(this.lit, (on, i) => (cycles ? on / cycles : (this.portA >> i) & 1));
    this.lit.fill(0);
    return result;
  }

  /** The state of the IRQ line */
  irq() {
    this.update();
    return (this.ifr & this.ier) !== 0;
  }

  read(reg) {
    this.update();
    switch (reg) {
      case ORB: return (this.orb & this.ddrb) | (this.portB & ~this.ddrb);
      case ORA: case ORA_NH: return this.portA;
      case DDRB: return this.ddrb;
      case DDRA: return this.ddra;
      case T1CL: this.ifr &= ~T1; return this.t1 & 0xff;
      case T1CH: return (this.t1 >> 8) & 0xff;
      case T1LL: return this.t1latch & 0xff;
      case T1LH: return this.t1latch >> 8;
      case T2CL: this.ifr &= ~T2; return this.t2 & 0xff;
      case T2CH: return this.t2 >> 8;
      case SR: return this.sr;
      case ACR: return this.acr;
      case PCR: return this.pcr;
      case IFR: return this.ifr | (this.ifr & this.ier ? 0x80 : 0);
      case IER: return this.ier | 0x80;
    }
  }

  write(reg, value) {
    this.update();
    switch (reg) {
      case ORB: this.orb = value; break;
      case ORA: case ORA_NH: this.ora = value; break;
      case DDRB: this.ddrb = value; break;
      case DDRA: this.ddra = value; break;
      case T1CL: case T1LL: this.t1latch = (this.t1latch & 0xff00) | value; break;
      case T1CH:
      case T1LH:
        this.t1latch = (this.t1latch & 0xff) | (value << 8);
        this.ifr &= ~T1;
        if (reg === T1LH) break;
        this.t1 = this.t1latch;
        this.t1armed = true;
        this.pb7 = 0;
        break;
      case T2CL: this.t2latch = value; break;
      case T2CH:
        this.t2 = this.t2latch | (value << 8);
        this.ifr &= ~T2;
        this.t2armed = true;
        break;
      case SR: this.sr = value; break;
      case ACR: this.acr = value; break;
      case PCR: this.pcr = value; break;
      case IFR: this.ifr &= ~value; break;
      case IER: this.ier = value & 0x80 ? this.ier | (value & 0x7f) : this.ier & ~value; break;
    }
  }
}
