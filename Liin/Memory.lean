import Liin.FFI

/-!
# Liin.Memory — reading and writing C memory

Lean has no pointer type and no function that reads or writes an arbitrary address. This module builds
4-byte reads and writes out of libSystem functions alone.

- Write: `wmemset(p, v, 1)` stores 4 bytes.
- Read: `wmemcmp(p, q, 1)` compares two `wchar_t` values (signed 32-bit). Writing a candidate value to
  `q` and comparing gives a binary search that pins down one word in 32 comparisons.

Nothing depends on the internal layout of Lean's `ByteArray`: data is passed one word at a time, by
value. Every address used is 4-byte aligned (the `mmap` page, the Audio Queue buffer, struct fields).
-/

namespace Liin.Memory
open Liin.FFI

/-- An anonymous read/write region allocated with `mmap`. -/
structure Region where
  /-- Start address. -/
  addr : USize
  /-- Size in bytes. -/
  size : USize

/-- Allocates an anonymous region. Returns `none` on failure. -/
def Region.alloc (size : USize) : BaseIO (Option Region) := do
  let p ← mmap 0 size (protRead ||| protWrite) (mapPrivate ||| mapAnon) 0xFFFFFFFF 0
  if p == mapFailed then pure none else pure (some ⟨p, size⟩)

/-- Frees the region. Returns the result of `munmap` (0 on success). -/
def Region.free (r : Region) : BaseIO UInt32 :=
  munmap r.addr r.size

/-- Writes a 32-bit value at `p`, which must be 4-byte aligned. -/
@[inline] def writeU32 (p : USize) (v : UInt32) : BaseIO Unit := do
  let _ ← wmemset p v 1

/-- Writes a 64-bit value at `p`, little endian. -/
def writeU64 (p : USize) (v : UInt64) : BaseIO Unit := do
  writeU32 p v.toUInt32
  writeU32 (p + 4) (v >>> 32).toUInt32

/-- Reads `bytes[i..i+4)` as a little-endian 32-bit value. Out-of-range bytes read as 0. -/
@[inline] def wordAt (bytes : ByteArray) (i : Nat) : UInt32 :=
  let b (k : Nat) : UInt32 := if i + k < bytes.size then (bytes.get! (i + k)).toUInt32 else 0
  b 0 ||| (b 1 <<< 8) ||| (b 2 <<< 16) ||| (b 3 <<< 24)

/-- Copies `bytes` to `dst`. If the length is not a multiple of 4, the last word is padded with 0. -/
def writeBytes (dst : USize) (bytes : ByteArray) : BaseIO Unit := do
  for i in [0:(bytes.size + 3) / 4] do
    writeU32 (dst + (4 * i).toUSize) (wordAt bytes (4 * i))

/-- Writes `s` to `dst` as a NUL-terminated C string. -/
def writeCString (dst : USize) (s : String) : BaseIO Unit :=
  writeBytes dst (s.toUTF8.push 0)

/-- Reads the 32-bit value at `p`. `scratch` is a 4-byte word used for comparison and must not
overlap `p`.

Mapping a signed value `v` to `v xor 0x80000000` preserves order and lands in `0..2^32-1`, so the
binary search runs in that space. It always takes 32 comparisons. -/
def readU32 (p scratch : USize) : BaseIO UInt32 := do
  let mut lo : Nat := 0
  let mut hi : Nat := 0xFFFFFFFF
  for _ in [0:32] do
    if lo < hi then
      let mid := (lo + hi) / 2
      writeU32 scratch (mid.toUInt32 ^^^ 0x80000000)
      let c ← wmemcmp p scratch 1
      -- c ≤ 0 ⇔ value ≤ mid (c is an `int`; its top bit is the sign)
      if c == 0 || c &&& 0x80000000 != 0 then hi := mid else lo := mid + 1
  pure (lo.toUInt32 ^^^ 0x80000000)

/-- Reads the 64-bit value at `p`, little endian. -/
def readU64 (p scratch : USize) : BaseIO UInt64 := do
  let lo ← readU32 p scratch
  let hi ← readU32 (p + 4) scratch
  pure (lo.toUInt64 ||| (hi.toUInt64 <<< 32))

end Liin.Memory
