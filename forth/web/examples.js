// The examples of the site. They are all tested in test.mjs

export const EXAMPLES = [
  {
    name: "Hello world",
    code: `.( Hello World!) CR`,
  },
  {
    name: "Sierpinski triangle",
    code: `: ROW 20 0 DO DUP I AND IF SPACE ELSE 2A EMIT THEN LOOP DROP CR ;
: TRIANGLE CR 20 0 DO I ROW LOOP ;
TRIANGLE`,
  },
  {
    name: "Fibonacci",
    code: `: next-fib DUP ROT + ;
: fib DUP IF 0 1 ROT 1 DO next-fib LOOP SWAP ELSE 0 THEN DROP ;
DEC 24 fib . HEX`,
  },
  {
    name: "Factors of a number",
    code: `: FACTORS DUP 1+ 1 DO DUP I MOD 0= IF I . THEN LOOP DROP ;
DEC 360 FACTORS HEX`,
  },
  {
    name: "Decompile a word",
    code: `: SQUARE DUP * ;
SEE SQUARE`,
  },
];
