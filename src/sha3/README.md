This code started originally in my (private) pqc repo.

The `Reference.*` step ops (and `Round1` / `Rounds` / `RW_Pi` / `One`) are
part of the `rwcrypto` library (`src/sha3` in `package.yaml`). Load them with:

```
stack repl src/sha3/Reference/Pi.hs
```

or, from a plain `stack repl`:

```
ghci> import Reference.Pi as RP
ghci> :type RP.pi
```

This design is drawn directly from the SHA-3 Standard:
  * https://nvlpubs.nist.gov/nistpubs/fips/nist.fips.202.pdf

In particular, if you look at Table 1 on page 7 of the above, this design
hardcodes specific values:
  * b = 1600
  * w = 64, and
  * l = 6

To generate test vectors in a file, type, for example:
   > `cryptol StepOperations.cry -b gen_rho > testvectors/rho1000.txt`
where the contents of `./gen_rho` is:
   > `testVectors rho`

I've been putting the test vectors in the directory testvectors. The type of a battery of test vectors (like `rho1000.txt`) is a value of type: 
   > `[([[Integer]], [[Integer]])]`
Within Test.hs, there is a function which converts such values into `[(A,A)]`,
where the first component of each pair is an input state (`A`) and the second is the output computed by the Cryptol gold definition in `StepOperations.cry`. 

 * StepOperations.cry defines all of the Keccak step operations as snarfed (i.e., cut and pasted) from the cryptol-specs repo. 
 * Each of these step operations (`theta`, `rho`, etc.) has a ReWire definition in a separate file (resp., `Theta.hs`, `Rho.hs`, etc.).
 * The Haskell program Test.hs imports these ReWire definitions, ingests 
 test batteries computed by Cryptol, and ensures, for any `(i,o)` in that 
 battery and ReWire step operation `f`, that `f i == o`.
 * Each of the ReWire step operations and the round-function composition, `rnd`, tested correctly against 1000-case test 
 batteries. The call looks like:
> λ> test theta "theta1000.txt"
>    Just [True,<...snip...>,True]
> λ> 
 
There is, no doubt, a slicker, mostly automated way to do what I've done here, but this works pretty well. 

## Block sizes, etc.

Here are common parameters for SHA-3:

| **Standard Variant** | **Output Size** | **Block Size / Rate (r)** | **Capacity (c)** | **Security Level** |
|---|---|---|---|---|
| **SHA3-224** | 224 bits | **1152 bits** (144 bytes) | 448 bits | 112-bit collision / 224-bit preimage |
| **SHA3-256** | 256 bits | **1088 bits** (136 bytes) | 512 bits | 128-bit collision / 256-bit preimage |
| **SHA3-384** | 384 bits | **832 bits** (104 bytes) | 768 bits | 192-bit collision / 384-bit preimage |
| **SHA3-512** | 512 bits | **576 bits** (72 bytes) | 1024 bits | 256-bit collision / 512-bit preimage |
| **SHAKE128** | Variable | **1344 bits** (168 bytes) | 256 bits | 128-bit security |
| **SHAKE256** | Variable | **1088 bits** (136 bytes) | 512 bits | 256-bit security |
