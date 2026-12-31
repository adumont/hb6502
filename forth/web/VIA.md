# LEDs, switches and buttons on the VIA

The computer has a 65C22 VIA at `$6000`. The [live emulator](https://adumont.github.io/hb6502/#forth) emulates it too, with 8 LEDs, 4 switches and 4 pushbuttons connected to it:

| Pins | | |
|---|---|---|
| `PA7`-`PA0` | LEDs | lit when the pin is an output and is 1 |
| `PB7`-`PB4` | switches | 1 when they are on |
| `PB3`-`PB0` | pushbuttons | 1 while they are pressed |

To do the same in the real board, connect each LED from its pin to GND through a resistor, and each switch or button from its pin to +5V, with a 10K resistor from the pin to GND.

## Registers

| Address | Name | |
|---|---|---|
| `6000` | `PORTB` | switches and buttons |
| `6001` | `PORTA` | LEDs |
| `6002` | `DDRB` | direction of each pin of port B, 1 is output. Leave it at 0 |
| `6003` | `DDRA` | direction of each pin of port A. `FF` to use the 8 LEDs |
| `6004` `6005` | `T1C` | timer 1 counter, low and high. Writing the high byte starts it |
| `6006` `6007` | `T1L` | timer 1 latch |
| `6008` `6009` | `T2C` | timer 2 counter |
| `600B` | `ACR` | `40` makes timer 1 start again by itself, `20` makes timer 2 count pulses of `PB6`, a switch |
| `600D` | `IFR` | bit 6 is set when timer 1 ends, bit 5 when timer 2 does |
| `600E` | `IER` | interrupts enabled, see below |

They are bytes, so use `C@` and `C!`.

## From Forth

```forth
FF 6003 C!          \ all the pins of port A are outputs
55 6001 C!          \ lights half of the LEDs
6000 C@ .           \ prints the switches and buttons
6000 C@ 1 AND .     \ only the button in PB0
```

[led.f](../programs/led.f), which blinks the LED in `PA0`, works in both places. In the emulator use **Load a file**.

## From Lisp

```lisp
(poke $6003 255)
(poke $6001 (peek $6000))
```

## Timing

The clock is 1.8432 MHz. When timer 1 runs freely it ends every N + 2 cycles, so this waits exactly 1 ms (1843 cycles):

```forth
40 600B C!                 \ timer 1 starts again by itself
31 6004 C! 7 6005 C!       \ N = $0731 = 1841
: MS BEGIN 600D C@ 40 AND UNTIL 6004 C@ DROP ; \ reading 6004 clears the flag
: WAIT 0 DO MS LOOP ;
3E8 WAIT                   \ one second
```

## Limits

- **Interrupts:** the ROM has no handler for them, its IRQ routine is just an `RTI`. If you enable one in `IER` the computer hangs when it arrives, and only a reset gets it back. Check `IFR` instead, as above.
- **Not emulated:** `CA1`, `CA2`, `CB1`, `CB2` and the shift register, as nothing is connected to them. There's no LCD either, so `lcd.f` waits forever.
