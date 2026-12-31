// Tests of the emulator, and of all the examples of the site. Run them with: make test-web

import assert from "node:assert/strict";
import test from "node:test";
import { CPU65C02 } from "./cpu65c02.js";
import { FLAVOURS } from "./examples.js";
import { CLOCK, Machine } from "./machine.js";
import { ROMS } from "./roms.js";
import { VIA65C22 } from "./via65c22.js";

const ORG = 0x1000;

function exec(code, state = {}, memory = {}) {
  const mem = new Uint8Array(0x10000);
  mem.set(code, ORG);
  for (const [addr, value] of Object.entries(memory)) mem[addr] = value;
  const cpu = new CPU65C02({ read: (a) => mem[a], write: (a, v) => { mem[a] = v; } });
  Object.assign(cpu, { pc: ORG }, state);
  cpu.step();
  return Object.assign(cpu, { mem });
}

test("decimal mode", () => {
  const bcd = (n) => Math.floor(n / 10) * 16 + (n % 10);
  for (let a = 0; a < 100; a++) {
    for (let b = 0; b < 100; b++) {
      for (let c = 0; c < 2; c++) {
        const sum = exec([0x69, bcd(b)], { a: bcd(a), p: 8 | c });
        assert.deepEqual([sum.a, sum.p & 1], [bcd((a + b + c) % 100), +(a + b + c > 99)]);
        const diff = a - b - 1 + c;
        const sub = exec([0xe9, bcd(b)], { a: bcd(a), p: 8 | c });
        assert.deepEqual([sub.a, sub.p & 1], [bcd((diff + 100) % 100), +(diff >= 0)]);
      }
    }
  }
});

test("65C02 only opcodes", () => {
  assert.equal(exec([0x92, 0x10], { a: 7 }, { 0x10: 0x34, 0x11: 0x12 }).mem[0x1234], 7); // STA (zp)
  assert.equal(exec([0xb2, 0xff], {}, { 0xff: 0x34, 0x00: 0x12, 0x1234: 9 }).a, 9); // zero page wraps
  assert.equal(exec([0x80, 0xfe]).pc, ORG); // BRA
  assert.equal(exec([0x1a], { a: 0xff }).a, 0); // INC A
  assert.equal(exec([0x7c, 0x00, 0x20], { x: 2 }, { 0x2002: 0x78, 0x2003: 0x56 }).pc, 0x5678); // JMP (abs,X)
  assert.equal(exec([0x04, 0x10], { a: 0x0f }, { 0x10: 0xf0 }).mem[0x10], 0xff); // TSB
  assert.equal(exec([0x17, 0x10], {}, { 0x10: 0xff }).mem[0x10], 0xfd); // RMB1
  assert.equal(exec([0x8f, 0x10, 0x04], {}, { 0x10: 1 }).pc, ORG + 7); // BBS0
});

test("cycles", () => {
  assert.equal(exec([0x80, 0x02]).cycles, 3);
  assert.equal(exec([0x80, 0x80]).cycles, 4); // to another page
  assert.equal(exec([0xd0, 0x02], { p: 2 }).cycles, 2);
  assert.equal(exec([0xbd, 0xff, 0x20], { x: 1 }).cycles, 5);
  assert.equal(exec([0x9d, 0xff, 0x20], { x: 1 }).cycles, 5);
});

function via() {
  let now = 0;
  const chip = new VIA65C22(() => now);
  return Object.assign(chip, { wait: (cycles) => { now += cycles; } });
}

test("VIA ports", () => {
  const v = via();
  v.write(1, 0xa5);
  assert.equal(v.read(1), 0); // all are inputs after a reset
  v.write(3, 0x0f);
  assert.equal(v.read(1), 0x05);
  v.setInputs(0x81);
  v.write(0, 0x06);
  v.write(2, 0x03);
  assert.equal(v.read(0), 0x82); // PB0 is an output now
});

test("VIA timer 1", () => {
  const v = via();
  v.write(4, 100);
  v.write(5, 0);
  v.wait(100);
  assert.deepEqual([v.read(13), v.read(5)], [0, 0]);
  v.wait(1);
  assert.equal(v.read(13), 0x40);
  assert.equal(v.read(4), 0xff); // goes on from $FFFF, and reading it clears the flag
  assert.equal(v.read(13), 0);
  v.wait(0x20000);
  assert.equal(v.read(13), 0); // one shot

  // Free running: the same at once or cycle by cycle
  const [a, b] = [via(), via()];
  for (const chip of [a, b]) {
    chip.write(11, 0xc0);
    chip.write(4, 5);
    chip.write(5, 0);
  }
  let toggles = 0;
  for (let i = 1; i <= 70; i++) {
    const before = b.pb7;
    b.wait(1);
    b.update();
    if (b.pb7 !== before) {
      assert.equal(i % 7, 6); // N + 1, and then every N + 2
      toggles++;
    }
  }
  a.wait(70);
  a.update();
  assert.equal(toggles, 10);
  assert.deepEqual([a.t1, a.pb7, a.ifr], [b.t1, b.pb7, b.ifr]);
});

test("VIA timer 2", () => {
  const v = via();
  v.write(8, 2);
  v.write(9, 1);
  v.wait(0x103);
  assert.equal(v.read(13), 0x20);
  v.write(11, 0x20); // counts pulses in PB6
  v.write(8, 1);
  v.write(9, 0);
  v.wait(1000);
  for (const flag of [0, 0x20]) {
    v.setInputs(0x40);
    v.setInputs(0);
    assert.equal(v.read(13), flag);
  }
});

test("VIA interrupts", () => {
  const v = via();
  v.write(14, 0xc0);
  v.write(4, 10);
  v.write(5, 0);
  assert.ok(!v.irq());
  v.wait(11);
  assert.ok(v.irq());
  assert.equal(v.read(13), 0xc0);
  v.write(13, 0x40);
  assert.ok(!v.irq());
  v.write(14, 0x40);
  assert.equal(v.read(14), 0x80);
});

test("the timers go on while waiting for a key, and IRQ reaches the CPU", () => {
  const rom = new Uint8Array(0x8000);
  rom.set([0xad, 0x04, 0xf0, 0xf0, 0xfb]); // $8000: LDA $F004, BEQ $8000
  rom.set([0xe6, 0x10, 0x8d, 0x0d, 0x60, 0x40], 0x100); // $8100: INC $10, STA $600D, RTI
  rom.set([0x00, 0x80, 0x00, 0x81], 0x7ffc);
  const machine = new Machine(rom, () => {});
  machine.run(100);
  assert.ok(machine.idle);
  machine.cpu.p &= ~4;
  machine.cpu.a = 0xff;
  machine.via.write(14, 0xc0);
  machine.via.write(5, 1);
  machine.rest(200);
  assert.equal(machine.run(100), 0);
  machine.rest(1000);
  machine.cpu.a = 0xff;
  machine.run(100);
  assert.equal(machine.mem[0x10], 1);
});

// What each example has to print at the end
const EXPECTED = {
  "Hello world": /\nHello World!\nok $/,
  "Sierpinski triangle": /\n\*{32}\n(\* ){16}\n[^]*\n\* {31}\nok $/,
  Fibonacci: /\n46368 ok $/,
  "Factors of a number": /\n1 2 3 4 5 6 8 9 10 12 15 18 20 24 30 36 40 45 60 72 90 120 180 360 ok $/,
  "Decompile a word": /COLON\n.* DUP\n.* \*\n.* EXIT\nok $/,
  "Running light": /\nok $/,
  "Identity from S and K": /\nTRUE ok $/,
  "Boolean logic": /\nFALSE ok .*\nFALSE ok .*\nTRUE ok $/,
  "Two plus three": /\n0005 ok $/,
  "Three times four": /\n12 ok $/,
  "Is it zero?": /\nTRUE ok .*\nFALSE ok $/,
  "Factorial with Y": /\n6 ok .*\n24 ok HEX\nok $/,
  "Fibonacci with Y": /\n0002 ok .*\n0003 ok .*\nok .*\n0005 ok $/,
  "Factorial, only with S, K and I": /\n24 ok $/,
  Factorial: /\n5040\n> $/,
  "A counter closure": /\n\(1 2 3\)\n> $/,
  "Prime numbers": /\n\(2 3 5 7 11 13 17 19 23 29 31 37 41 43 47\)\n> $/,
  "Towers of Hanoi": /\n(\(\w+ -> \w+\)\n){7}nil\n> $/,
  "SKI, now in Lisp": /\nhello\n> $/,
  "Count on the LEDs": /\n64\n> $/,
};

for (const [name, { start, examples }] of Object.entries(FLAVOURS)) {
  test(`${name} ROM`, async (t) => {
    let out = "";
    const machine = new Machine(Buffer.from(ROMS[name], "base64"), (c) => { out += String.fromCharCode(c); });
    const send = (text) => {
      out = "";
      machine.send(text);
      machine.run(200e6);
      assert.ok(machine.idle, `No answer to ${text}. Output: ${out}`);
      return out.replaceAll("\r", "");
    };
    assert.match(send(start), /ALEXFORTH/);
    // All in the same machine, twice, as somebody may click on them in any order
    for (const { name: title, code, endless } of [...examples, ...examples]) {
      if (endless) continue; // tested below
      await t.test(title, () => assert.match(send(code + "\n"), EXPECTED[title]));
    }
    if (name === "forth") {
      await t.test("Switches and buttons to LEDs", () => {
        const { code } = examples.find(({ name }) => name === "Switches and buttons to LEDs");
        machine.send(code + "\n");
        for (const value of [0x91, 0x0f, 0x00]) {
          machine.via.setInputs(value);
          machine.run(5e6);
          assert.equal(machine.via.portA, value);
        }
        machine.nmi();
        send("");
      });
      await t.test("Reaction game", () => {
        const { via } = machine;
        const { code } = examples.find(({ name }) => name === "Reaction game");
        const waitFor = (what, check) => {
          for (let i = 0; !check(); i++) {
            assert.ok(i < 5000, `No ${what}. The LEDs are ${via.portA}`);
            machine.run(1000);
          }
        };
        const score = () => via.portA >> 4;
        const seen = new Set();
        // Presses the button under the light, or the next one to fail
        const press = (miss = false) => {
          waitFor("light", () => via.portA & 15);
          const light = via.portA & 15;
          seen.add(light);
          machine.run(0.1 * CLOCK);
          via.setInputs((via.inputs & 0xf0) | (miss ? (light === 8 ? 1 : light << 1) : light));
          waitFor("dark", () => !(via.portA & 15));
          machine.run(0.5 * CLOCK); // it waits until the button is released
          assert.equal(via.portA & 15, 0);
          via.setInputs(via.inputs & 0xf0);
        };
        const play = (switches) => {
          via.setInputs(switches);
          out = "";
          machine.send(code + "\n");
          waitFor("start", () => out.includes("end the game") && !(via.portA & 15));
        };

        play(0xa0); // whatever the switches are at the start
        for (const expected of [1, 2, 3]) {
          press();
          assert.equal(score(), expected);
        }
        press(true);
        assert.equal(score(), 3);
        waitFor("light", () => via.portA & 15);
        waitFor("timeout", () => !(via.portA & 15));
        assert.equal(score(), 3);
        via.setInputs(0x20); // the first switch, off
        waitFor("restart", () => score() === 0);
        press();
        assert.equal(score(), 1);
        via.setInputs(0x30);
        assert.match(send(""), /Score: 1 \nok $/);
        assert.equal(via.portA, 0x10);

        play(0);
        for (let i = 0; i < 14; i++) press();
        waitFor("light", () => via.portA & 15);
        via.setInputs(via.portA & 15);
        assert.match(send(""), /You win! Score: 15 \nok $/);
        via.setInputs(0);
        assert.equal(seen.size, 4);
      });
    }
    await t.test("break stops a program", () => {
      machine.send(name === "lisp" ? "(while t)\n" : ": FOREVER BEGIN AGAIN ; FOREVER\n");
      machine.run(5e6);
      assert.ok(!machine.idle);
      machine.nmi();
      assert.match(send(start), start ? /> $/ : /ok $/);
    });
  });
}
