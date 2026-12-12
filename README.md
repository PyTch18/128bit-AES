# 128-bit AES in 8086 Assembly

This is my project for CSIS 402 (Computer Organization and System Programming). It runs the AES encryption rounds on a 128-bit block, written in 8086 assembly and tested on EMU8086.

## What it does

1. Asks you to type 32 hex characters, which is one 16-byte block.
2. XORs the block with the round key.
3. Runs 9 full rounds of SubBytes, ShiftRows, MixColumns and AddRoundKey.
4. Runs a final round without MixColumns.
5. Prints the result as hex.

If the input is not exactly 32 characters, it shows an error and asks again.

## How it is built

Each AES step is a macro:

- `SUB_BYTES` looks up every byte in the S-box.
- `SHIFT_ROWS` rotates rows 1 to 3 to the left in place.
- `MIXCOLUMN` multiplies each column by the AES matrix in GF(2^8), using small helper macros for multiplying by 2 and 3.
- `ADD_ROUND_KEY` XORs the block with the key.

Reading the input and printing the output are procedures that use DOS interrupts (`INT 21h`).

The assignment fixed the key to `FF FF ... FF` and used the same key in every round, so there's no key expansion. This means the output won't match standard AES test vectors.

## Files

| File | What it is |
| --- | --- |
| `AES_8086.asm` | The full program |
| `Project_Description.pdf` | The project brief from the course |
| `Presentation_Slides.pptx` | Our presentation slides |

## Running it

Open `AES_8086.asm` in EMU8086 (or another 8086 emulator), then compile and run it. Type the 32 hex characters when it asks for input.
