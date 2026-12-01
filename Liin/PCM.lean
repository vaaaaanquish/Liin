/-!
# Liin.PCM — generating the test tone

The fixed format of spec v0.1 §4: 48,000 Hz, mono, signed 16-bit little endian, 48,000 frames.

```text
N = 48000, F = 240
envelope(n) = min(1, n / F, (N - 1 - n) / F)
x(n) = 0.2 × envelope(n) × sin(2π × 440 × n / 48000)
q(n) = clamp(roundNearestAwayFromZero(32767 × x(n)), -32768, 32767)
```
-/

namespace Liin.PCM

/-- Sample rate in Hz. -/
def sampleRate : Nat := 48000
/-- Tone frequency in Hz. -/
def frequency : Nat := 440
/-- Number of frames (1 second). -/
def frameCount : Nat := 48000
/-- Length of the linear fade at each end, in frames. -/
def fadeFrames : Nat := 240
/-- Peak amplitude as a fraction of full scale. -/
def amplitude : Float := 0.2
/-- Bytes per frame (mono, 16-bit). -/
def bytesPerFrame : Nat := 2
/-- Size of the PCM in bytes (96,000). -/
def byteSize : Nat := frameCount * bytesPerFrame

/-- π (the nearest IEEE 754 binary64 value). -/
def pi : Float := 3.141592653589793

/-- Fade gain. Rises linearly from 0 to 1 over the first `F` frames and falls over the last `F`. -/
def envelope (n : Nat) : Float :=
  let f := fadeFrames.toFloat
  min 1 (min (n.toFloat / f) ((frameCount - 1 - n).toFloat / f))

/-- The fractional part of the phase `440 × n / 48000`, computed with integers before converting to an
angle. Since `sin` has period 2π this equals the formula, and it keeps rounding error small for
large `n`. -/
def phase (n : Nat) : Float :=
  ((frequency * n) % sampleRate).toFloat / sampleRate.toFloat

/-- The sample value `x(n)` before quantization. -/
def sampleValue (n : Nat) : Float :=
  amplitude * envelope n * Float.sin (2 * pi * phase n)

/-- Rounds to the nearest integer (ties away from zero, like C `round`) and clamps to 16 bits. -/
def quantize (x : Float) : Int :=
  let r := (32767 * x).round
  let r := if r < -32768 then -32768 else if r > 32767 then 32767 else r
  if r < 0 then -((-r).toUInt64.toNat : Int) else (r.toUInt64.toNat : Int)

/-- `q(n)`. -/
def sample (n : Nat) : Int := quantize (sampleValue n)

/-- Appends a 16-bit two's complement value, little endian. -/
def pushInt16LE (bytes : ByteArray) (q : Int) : ByteArray :=
  let u : Nat := if q < 0 then (q + 65536).toNat else q.toNat
  (bytes.push (u % 256).toUInt8).push (u / 256).toUInt8

/-- The 96,000-byte test tone defined by the spec. -/
def makeTestTone : ByteArray := Id.run do
  let mut out := ByteArray.emptyWithCapacity byteSize
  for n in [0:frameCount] do
    out := pushInt16LE out (sample n)
  pure out

/-- Encodes samples in `[-1, 1]` as signed 16-bit little-endian PCM, rounding and clamping like
`quantize`. Use this to play sounds synthesized in Lean with `Liin.play`. -/
def encode (samples : FloatArray) : ByteArray := Id.run do
  let mut out := ByteArray.emptyWithCapacity (samples.size * bytesPerFrame)
  for x in samples do
    out := pushInt16LE out (quantize x)
  pure out

/-- Reads a little-endian signed 16-bit value (for checks). -/
def readInt16LE (bytes : ByteArray) (frame : Nat) : Int :=
  let u := (bytes.get! (2 * frame)).toNat + 256 * (bytes.get! (2 * frame + 1)).toNat
  if u ≥ 32768 then (u : Int) - 65536 else u

end Liin.PCM
