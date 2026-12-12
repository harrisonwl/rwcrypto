{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Reference.Keccak
  ( keccak_init
  , keccakF
  , keccak_absorb
  , keccak_finalize
  , keccak_squeeze
  , sha3_256_rate
  , sha3_512_rate
  , shake128_rate
  , shake256_rate
  , ds_sha3
  , ds_shake
  , sha3_256
  , sha3_512
  , shake128
  , shake256
  ) where

import Prelude hiding ((^), (+), (-), (*), (/), (==), replicate)

import ReWire
import ReWire.Bits (lit, (^), (+), (-), (*), (/), (%), (==), (<<.), (>>.), resize)
import ReWire.Finite (toFinite, toFinite')
import ReWire.Vectors (index, update, replicate)

import Reference.Layout (A, wrArr, (@@))
import Reference.Rnd (rnd)

-- |
-- | Absorb, finalize, and squeeze for Keccak-f[1600], following
-- | keccak_absorb, keccak_finalize, and keccak_squeeze in
-- | tches24_masked_Dilithium/Dilithium/fips202.c.
-- |
-- | The state is the 5x5 lane array from Reference.Layout. C lane i,
-- | stored at s[i] with i = x + 5*y, is the lane a[x][y]. Bytes within a
-- | lane are little-endian, matching load64 and store64.
-- |
-- | The C functions walk an arbitrary buffer with a byte cursor, pos.
-- | The same cursor is a W 8 here (every rate below is at most 168). A
-- | message is a Vec of bytes, and the walk below is that same cursor,
-- | one byte at a time. The rate is a multiple of 8, as in fips202.c.
-- |
-- | Permutation timing matches the C code. Absorb XORs a byte, then
-- | permutes once the cursor lands on the rate. Finalize only XORs the
-- | padding. Squeeze permutes when the cursor is 0, then reads a byte.
-- | sha3_256 and the other one-shot wrappers pass pos 0 to squeeze, as
-- | sha3_256 does in fips202.c: the padding is already in the state, and
-- | the first output byte comes from a fresh permutation.

sha3_256_rate , sha3_512_rate , shake128_rate , shake256_rate :: W 8
sha3_256_rate = lit 136
sha3_512_rate = lit 72
shake128_rate = lit 168
shake256_rate = lit 136

-- | Domain byte. 0x06 is the SHA3 suffix 01 followed by the first 1 of
-- | pad10*1. 0x1F is the SHAKE suffix 1111 followed by that same 1.
ds_sha3 , ds_shake :: W 8
ds_sha3  = lit 0x06
ds_shake = lit 0x1F

keccak_init :: A
keccak_init = replicate (replicate (lit 0))

-- | Keccak-f[1600]: rnd at round indices 0 .. 23.
keccakF :: A -> A
keccakF a = go (lit 0) a
  where
    go :: W 8 -> A -> A
    go i s | i == lit 24 = s
           | otherwise   = go (i + lit 1) (rnd (toFinite i) s)

-- | XOR one little-endian byte into the lane that holds position pos.
xorAt :: W 8 -> W 8 -> A -> A
xorAt pos b a = wrArr a (x , y) (lane ^ shifted)
  where
    (x , y)       = laneCoords (pos / lit 8)
    lane , shifted :: W 64
    lane          = a @@ (x , y)
    shifted       = resize b <<. byteShift pos

readAt :: W 8 -> A -> W 8
readAt pos a = resize (lane >>. byteShift pos)
  where
    (x , y) = laneCoords (pos / lit 8)
    lane    = a @@ (x , y)

-- | Lane i lives at (i mod 5, i div 5), i.e. C index x + 5*y.
laneCoords :: W 8 -> (Finite 5 , Finite 5)
laneCoords lane = (toFinite' (lane % lit 5) , toFinite' (lane / lit 5))

-- | Byte j of a lane occupies bits 8*j .. 8*j+7.
byteShift :: W 8 -> W 64
byteShift pos = resize ((pos % lit 8) * lit 8 :: W 8)

xorLane :: W 8 -> W 64 -> A -> A
xorLane lane w a = wrArr a (x , y) ((a @@ (x , y)) ^ w)
  where
    (x , y) = laneCoords lane

-- | One step of keccak_absorb. XOR the byte at pos. When the rate block
-- | is full, permute and wrap the cursor, including when this byte is the
-- | last byte of the message.
absorbByte :: W 8 -> W 8 -> W 8 -> A -> (W 8 , A)
absorbByte rate pos b a =
  let a'   = xorAt pos b a
      pos' = pos + lit 1
  in if pos' == rate then (lit 0 , keccakF a') else (pos' , a')

-- | One step of keccak_squeeze. A zero cursor means this byte is the
-- | first of a new rate block, so permute before reading. Wrapping the
-- | cursor does not itself permute; the next byte does, if one is requested.
squeezeByte :: W 8 -> W 8 -> A -> (W 8 , W 8 , A)
squeezeByte rate pos a =
  let a'   = if pos == lit 0 then keccakF a else a
      b    = readAt pos a'
      pos1 = pos + lit 1
      pos' = if pos1 == rate then lit 0 else pos1
  in (b , pos' , a')

-- |
-- | keccak_absorb(s, rate, pos, m, mlen) from fips202.c.
-- | Returns the updated cursor and state.
-- |
keccak_absorb :: forall n. KnownNat n
              => W 8 -> W 8 -> Vec n (W 8) -> A -> (W 8 , A)
keccak_absorb rate pos0 msg a0 = go (lit 0) pos0 a0
  where
    nW :: W 64
    nW = lit (len msg)

    go :: W 64 -> W 8 -> A -> (W 8 , A)
    go i pos a
      | i == nW   = (pos , a)
      | otherwise = go (i + lit 1) pos' a'
        where
          (pos' , a') = absorbByte rate pos (index msg (toFinite i)) a

-- |
-- | keccak_finalize(s, rate, pos, p) from fips202.c.
-- | XORs the domain byte at pos, and XORs 1 into bit 63 of the last rate
-- | lane (the final 1 of pad10*1). Does not permute.
-- |
keccak_finalize :: W 8 -> W 8 -> W 8 -> A -> A
keccak_finalize rate pos p a =
  xorLane ((rate / lit 8) - lit 1) (lit 1 <<. lit 63) (xorAt pos p a)

-- |
-- | keccak_squeeze from fips202.c.
-- | The result length is the number of bytes written to out. Returns those
-- | bytes, the updated cursor, and the updated state.
-- |
keccak_squeeze :: forall n. KnownNat n
               => W 8 -> W 8 -> A -> (Vec n (W 8) , W 8 , A)
keccak_squeeze rate pos0 a0 = go (lit 0) pos0 a0 blank
  where
    blank :: Vec n (W 8)
    blank = replicate (lit 0)

    nW :: W 64
    nW = lit (natVal (Proxy :: Proxy n))

    go :: W 64 -> W 8 -> A -> Vec n (W 8) -> (Vec n (W 8) , W 8 , A)
    go i pos a out
      | i == nW   = (out , pos , a)
      | otherwise = go (i + lit 1) pos' a' out'
        where
          (b , pos' , a') = squeezeByte rate pos a
          out'            = update out (toFinite i) b

-- | sha3_256, sha3_512, shake128, and shake256 from fips202.c.
-- | Squeeze is started at pos 0.

sha3_256 :: KnownNat n => Vec n (W 8) -> Vec 32 (W 8)
sha3_256 msg = dgst
  where
    (pos , a)    = keccak_absorb sha3_256_rate (lit 0) msg keccak_init
    a'           = keccak_finalize sha3_256_rate pos ds_sha3 a
    (dgst , _ , _) = keccak_squeeze sha3_256_rate (lit 0) a'

sha3_512 :: KnownNat n => Vec n (W 8) -> Vec 64 (W 8)
sha3_512 msg = dgst
  where
    (pos , a)    = keccak_absorb sha3_512_rate (lit 0) msg keccak_init
    a'           = keccak_finalize sha3_512_rate pos ds_sha3 a
    (dgst , _ , _) = keccak_squeeze sha3_512_rate (lit 0) a'

shake128 :: (KnownNat n , KnownNat m) => Vec n (W 8) -> Vec m (W 8)
shake128 msg = out
  where
    (pos , a)   = keccak_absorb shake128_rate (lit 0) msg keccak_init
    a'          = keccak_finalize shake128_rate pos ds_shake a
    (out , _ , _) = keccak_squeeze shake128_rate (lit 0) a'

shake256 :: (KnownNat n , KnownNat m) => Vec n (W 8) -> Vec m (W 8)
shake256 msg = out
  where
    (pos , a)   = keccak_absorb shake256_rate (lit 0) msg keccak_init
    a'          = keccak_finalize shake256_rate pos ds_shake a
    (out , _ , _) = keccak_squeeze shake256_rate (lit 0) a'
