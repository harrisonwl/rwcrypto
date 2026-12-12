# `Reference.Keccak`

`Keccak.hs` is the sponge on top of the Keccak-f[1600] round in `Rnd.hs`. It follows `keccak_absorb`, `keccak_finalize`, and `keccak_squeeze` in `tches24_masked_Dilithium/Dilithium/fips202.c`: the same cursor, the same padding bytes, and the same moments at which the permutation runs.

The round itself is unchanged. `keccakF` applies `rnd` at indices 0 through 23, and `rnd` is θ, then ρ, then π, then χ, then ι.

## State

The sponge state is `A` from `Layout.hs`, a `Vec 5 (Vec 5 (W 64))` indexed `[x][y]`.

`fips202.c` stores the same 25 lanes in a flat array `s[i]` with `i = x + 5*y`. Lane `i` here is `a[i mod 5][i div 5]`. Bytes inside a lane are little-endian, matching `load64` and `store64`: byte `j` occupies bits `8*j` through `8*j+7`.

The C `pos` cursor is a `W 8`. Every rate used here is at most 168, so a byte offset into the current rate block fits. The rate is a multiple of 8, as it is in `fips202.c`, so a rate boundary is always a lane boundary. The input and output buffers are `Vec n (W 8)`.

## Absorb, finalize, squeeze

The C functions walk a buffer in three phases. Each phase here is the same walk, one byte at a time.

**Absorb** (`absorbByte`, then `keccak_absorb`). XOR the byte at `pos` into the state, then add one to `pos`. When `pos` lands on the rate, run `keccakF` and set `pos` back to 0. That permutation happens even when the byte that filled the block is the last byte of the message. A message whose length is a multiple of the rate, including the empty message, therefore comes back with `pos = 0` and the permutation already applied to that block.

**Finalize** (`keccak_finalize`). XOR only. The domain byte is written at `pos`, and bit 63 of the last rate lane is XORed with 1. There is no permutation. Bit 63 is the high bit of the last byte of the rate, which is the final 1 in pad10*1. Bytes between the domain byte and that bit are left alone: the `0*` in the pad is an XOR of zeros.

The domain bytes pack the FIPS suffix together with the first 1 of pad10*1:

| Use | Suffix | Byte |
|---|---|---|
| SHA3-256, SHA3-512 | `01` | `0x06` (`ds_sha3`) |
| SHAKE128, SHAKE256 | `1111` | `0x1F` (`ds_shake`) |

**Squeeze** (`squeezeByte`, then `keccak_squeeze`). If `pos` is 0, this byte is the first of a new rate block, so run `keccakF` before reading. Then read the byte at `pos` and add one. Wrapping off the end of the rate sets `pos` to 0 and does not permute; the next requested byte does. Asking for no bytes leaves the state alone.

`keccak_squeeze` returns the bytes, the new cursor, and the new state. The C function writes the first two through pointers and returns only the cursor.

Calling `keccak_squeeze` again with the cursor and state from the previous call continues the same output stream. The same is true of `keccak_absorb`: pass the cursor and state back in with the next chunk.

## One-shot hashes

`sha3_256`, `sha3_512`, `shake128`, and `shake256` are the non-incremental wrappers at the bottom of `fips202.c`.

```text
absorb from pos 0
finalize at the cursor absorb returned
squeeze from pos 0
```

Squeeze starts at 0, not at the cursor absorb returned. Finalize has already written the padding into the state, and the first output byte comes from a permutation of that padded state. `shake128_finalize` in the C file does the same thing by clearing `state->pos` after finalize.

| Wrapper | Rate (bytes) | Rate lanes | Domain | Output |
|---|---|---|---|---|
| `sha3_512` | 72 | 9 (`i = 0..8`) | `0x06` | 64 bytes |
| `sha3_256` | 136 | 17 (`i = 0..16`) | `0x06` | 32 bytes |
| `shake256` | 136 | 17 | `0x1F` | `m` bytes |
| `shake128` | 168 | 21 (`i = 0..20`) | `0x1F` | `m` bytes |

Capacity lanes are never written by absorb or squeeze.

## Where the permutation runs

`Sponge.hs` uses the other legal sponge schedule. There, padding is already inside the last absorb block, every absorb block including the last one is permuted, and squeeze reads a block before it permutes. `Keccak.hs` uses the `fips202.c` schedule: the permutation that finishes absorb is delayed until the first byte of squeeze, and finalize only XORs. Each schedule matches FIPS 202 when it is used as a whole. A finalize that also permuted, followed by a squeeze that permutes at `pos = 0`, would permute the padding twice.

## What this module is

This is the same kind of ReWire as `Theta.hs` and `Rnd.hs`: `W`, `Vec`, and `Finite` operations that run under `stack repl`. `keccak_absorb` and `keccak_squeeze` walk a `Vec` by recursion on a `W 64` index, using `len` and `natVal` for the length. `rwc` will not compile those walks to a circuit.

`absorbByte` and `squeezeByte` are the one-byte steps. A clocked device in the style of `Round1` would call one of them per cycle, holding `A` and `pos` as its state.
