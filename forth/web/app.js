// The page: terminal, examples and the view of the machine
//
// SPDX-License-Identifier: GPL-3.0-only

import { CLOCK, Machine } from "./machine.js";
import { FLAVOURS, REPO } from "./examples.js";
import { ROMS } from "./roms.js";

const $ = (id) => document.getElementById(id);
const hex = (v, digits) => v.toString(16).toUpperCase().padStart(digits, "0");

const MAX_LINES = 1000;
const DTOP = 0xf4; // The data stack grows down from here, X points to the next free cell
const RAM_SIZE = 0x4000;

let flavour;
let machine;
let booted = false; // it has got to the prompt

// ---------------------------------------------------------------- Screen

const terminal = $("terminal");
let line = ""; // the line where the cursor is
let column = 0;
let finished = []; // lines not yet on the page
let dirty = true;

function output(code) {
  dirty = true;
  if (code === 0x0a) {
    finished.push(line);
    line = "";
    column = 0;
  } else if (code === 0x0d) {
    column = 0;
  } else if (code === 0x08) {
    if (column) column--;
    line = line.slice(0, column) + line.slice(column + 1);
  } else if (code >= 0x20 && code < 0x7f) {
    line = line.slice(0, column) + String.fromCharCode(code) + line.slice(column + 1);
    column++;
  }
}

function clearScreen() {
  $("lines").replaceChildren();
  finished = [];
  line = "";
  column = 0;
  dirty = true;
}

function drawScreen() {
  if (!dirty) return;
  dirty = false;
  const follow = terminal.scrollHeight - terminal.scrollTop - terminal.clientHeight < 40;
  const lines = $("lines");
  lines.append(...finished.slice(-MAX_LINES).map((text) => {
    const div = document.createElement("div");
    div.textContent = text || "\n";
    return div;
  }));
  finished = [];
  while (lines.childElementCount > MAX_LINES) lines.firstChild.remove();
  $("before").textContent = line.slice(0, column);
  if (follow) terminal.scrollTop = terminal.scrollHeight;
}

// -------------------------------------------------------------- Keyboard

// The textarea always has the line being typed. After each change we send what's
// needed to turn the old line into the new one. That's the only way that works with
// the keyboards of the phones, that may replace whole words.

const keyboard = $("keyboard");
let typed = "";
const history = [];
let recalled = 0;

const plain = (text) =>
  text.replace(/\r\n?/g, "\n").replace(/[‘’]/g, "'").replace(/[“”]/g, '"').replace(/—/g, "--");

function type(text) {
  let same = 0;
  while (same < typed.length && typed[same] === text[same]) same++;
  machine.send("\b".repeat(typed.length - same) + text.slice(same));
  const lines = text.split("\n");
  typed = lines.pop();
  for (const entry of lines) if (entry.trim() && entry !== history.at(-1)) history.push(entry);
  if (lines.length) recalled = history.length;
  if (keyboard.value !== typed) keyboard.value = typed;
  terminal.scrollTop = terminal.scrollHeight;
}

/** Types some code, in place of what's in the current line. It stops the program that's
    running, if any, as otherwise nobody would read the code */
function run(code) {
  if (booted && !machine.idle && !machine.input.length) interrupt();
  type("");
  machine.send(code.endsWith("\n") ? code : code + "\n");
  terminal.scrollTop = terminal.scrollHeight;
  terminal.scrollIntoView({ block: "nearest" });
  if (matchMedia("(hover: hover)").matches) keyboard.focus({ preventScroll: true });
}

keyboard.addEventListener("input", () => type(plain(keyboard.value)));

keyboard.addEventListener("keydown", (event) => {
  if (event.isComposing) return;
  if (event.key === "Escape") {
    interrupt();
  } else if (event.key === "ArrowUp" || event.key === "ArrowDown") {
    recalled += event.key === "ArrowUp" ? -1 : 1;
    recalled = Math.max(0, Math.min(history.length, recalled));
    type(history[recalled] ?? "");
  } else if (!["ArrowLeft", "ArrowRight", "Home"].includes(event.key)) {
    return;
  }
  event.preventDefault();
});

terminal.addEventListener("click", () => {
  if (!getSelection().isCollapsed) return; // selecting text to copy it
  keyboard.focus({ preventScroll: true });
});

// --------------------------------------------------------------- Machine

function boot() {
  clearScreen();
  typed = keyboard.value = "";
  const rom = Uint8Array.from(atob(ROMS[flavour]), (char) => char.charCodeAt(0));
  machine = new Machine(rom, output);
  machine.via.setInputs(inputs);
  booted = false;
  machine.send(FLAVOURS[flavour].start);
}

function interrupt() {
  typed = keyboard.value = "";
  machine.nmi();
  machine.send(FLAVOURS[flavour].start);
}

// The LEDs are in port A. In port B, the switches are PB7-PB4 and the buttons PB3-PB0.
// The switches stay as they are after a reset, like real ones

let inputs = 0;
const leds = [];

function setInput(bit, on) {
  inputs = on ? inputs | (1 << bit) : inputs & ~(1 << bit);
  machine.via.setInputs(inputs);
}

function pin(name, element, className) {
  const label = document.createElement("span");
  label.textContent = name;
  element.className = className;
  element.append(document.createElement("i"), label);
  $("pins").append(element);
  return element;
}

for (let bit = 7; bit >= 0; bit--) {
  leds[bit] = pin(`PA${bit}`, document.createElement("div"), "led");
}

for (let bit = 7; bit >= 0; bit--) {
  const isSwitch = bit >= 4;
  const button = pin(`PB${bit}`, document.createElement("button"), isSwitch ? "switch" : "push");
  button.setAttribute("aria-label", `${isSwitch ? "Switch" : "Button"} PB${bit}`);
  // So the terminal keeps the focus, and the keyboard of the phone doesn't come and go
  button.addEventListener("mousedown", (event) => event.preventDefault());
  if (isSwitch) {
    button.setAttribute("role", "switch");
    button.setAttribute("aria-checked", "false");
    button.onclick = () => {
      const on = !(inputs & (1 << bit));
      button.setAttribute("aria-checked", on);
      setInput(bit, on);
    };
  } else {
    const press = (on) => {
      button.classList.toggle("down", on);
      setInput(bit, on);
    };
    button.addEventListener("pointerdown", (event) => {
      if (event.button) return;
      button.setPointerCapture(event.pointerId);
      press(true);
    });
    for (const type of ["pointerup", "pointercancel", "lostpointercapture", "blur"]) {
      button.addEventListener(type, () => press(false));
    }
    button.addEventListener("contextmenu", (event) => event.preventDefault());
    button.addEventListener("keydown", (event) => {
      if (event.key === " " || event.key === "Enter") press(true);
    });
    button.addEventListener("keyup", () => press(false));
  }
}

function drawLeds() {
  machine.via.brightness().forEach((level, bit) => {
    // The eye sees more light than there is when a LED blinks fast
    const light = Math.sqrt(level).toFixed(2);
    if (leds[bit].dataset.light === light) return;
    leds[bit].dataset.light = light;
    leds[bit].style.setProperty("--light", light);
  });
}

const ram = $("ram").getContext("2d");
const image = ram.createImageData(128, 128);
const before = new Uint8Array(RAM_SIZE);
const heat = new Uint8Array(RAM_SIZE);

function drawMachine() {
  const { mem, cpu, via } = machine;
  for (let i = 0, p = 0; i < RAM_SIZE; i++, p += 4) {
    const value = mem[i];
    if (value !== before[i]) {
      before[i] = value;
      heat[i] = 255;
    } else if (heat[i]) {
      heat[i] = Math.max(0, heat[i] - 6);
    }
    const hot = heat[i] / 255;
    const light = value ? 70 + value / 2 : 0;
    image.data[p] = (22 + light) * (1 - hot) + 255 * hot;
    image.data[p + 1] = (26 + light) * (1 - hot) + 70 * hot;
    image.data[p + 2] = Math.min(255, 120 + light) * (1 - hot) + 70 * hot;
    image.data[p + 3] = 255;
  }
  ram.putImageData(image, 0, 0);

  const stack = [];
  for (let at = DTOP; at > cpu.x; at -= 2) {
    stack.push(hex(mem[at] | (mem[at + 1] << 8), 4));
  }
  const flags = [..."NV-BDIZC"].map((name, i) => ((cpu.p << i) & 0x80 && name !== "-" ? name : "·"));
  const values = {
    PC: hex(cpu.pc, 4),
    "A X Y": `${hex(cpu.a, 2)} ${hex(cpu.x, 2)} ${hex(cpu.y, 2)}`,
    SP: hex(cpu.sp, 2),
    Flags: flags.join(""),
    Cycles: cpu.cycles.toLocaleString("en"),
    "Data stack": (stack.length > 6 ? "… " : "") + stack.slice(-6).join(" ") || "empty",
    "Port A": `${hex(via.portA, 2)}, DDRA ${hex(via.ddra, 2)}`,
    "Port B": `${hex(via.portB, 2)}, DDRB ${hex(via.ddrb, 2)}`,
  };
  for (const [name, value] of Object.entries(values)) registers[name].textContent = value;
}

const registers = {};
for (const name of ["PC", "A X Y", "SP", "Flags", "Cycles", "Data stack", "Port A", "Port B"]) {
  const dt = document.createElement("dt");
  dt.textContent = name;
  registers[name] = document.createElement("dd");
  $("registers").append(dt, registers[name]);
}

let last = performance.now();
function frame(now) {
  const cycles = (CLOCK * Math.max(0, Math.min(now - last, 100))) / 1000;
  if ($("speed").value === "1") {
    machine.rest(cycles - machine.run(cycles));
  } else {
    const end = performance.now() + 10;
    while (!machine.idle && performance.now() < end) machine.run(20000);
    machine.rest(cycles);
  }
  last = now;
  booted ||= machine.idle;
  drawScreen();
  drawLeds();
  drawMachine();
  requestAnimationFrame(frame);
}

// -------------------------------------------------------------- Controls

function show(name) {
  flavour = name;
  const { about, doc, examples } = FLAVOURS[name];
  for (const button of $("flavours").children) {
    button.setAttribute("aria-pressed", button.dataset.name === name);
  }
  $("about").textContent = about;
  $("doc").textContent = doc[0];
  $("doc").href = REPO + doc[1];
  $("examples").replaceChildren(...examples.map((example) => {
    const button = document.createElement("button");
    button.textContent = example.name;
    button.title = example.code;
    button.onclick = () => run(example.code);
    return button;
  }));
  boot();
}

for (const [name, { name: label }] of Object.entries(FLAVOURS)) {
  const button = document.createElement("button");
  button.textContent = label;
  button.dataset.name = name;
  button.onclick = () => { location.hash = name; };
  $("flavours").append(button);
}

$("break").onclick = interrupt;
$("reset").onclick = boot;
$("load").onclick = () => $("file").click();
$("file").onchange = async (event) => {
  const [file] = event.target.files;
  if (file) run(plain(await file.text()));
  event.target.value = "";
};

const fromHash = () => {
  const name = location.hash.slice(1);
  return Object.hasOwn(FLAVOURS, name) ? name : "forth";
};
addEventListener("hashchange", () => {
  if (fromHash() !== flavour) show(fromHash());
});

show(fromHash());
requestAnimationFrame(frame);
if (matchMedia("(hover: hover)").matches) keyboard.focus({ preventScroll: true });
