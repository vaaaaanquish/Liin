import Liin

/-!
# Example: jingle bells

Sleigh bells ("rin-rin") with the opening phrase of *Jingle Bells* (James Lord Pierpont, 1857; public
domain) played on handbells. Every sample is synthesized in Lean and played with `Liin.play`.

```sh
lake exe jingle                    # play it
lake exe jingle --wav jingle.wav   # write it as a WAV file instead
```

- **Sleigh bells**: each shake is a cluster of tiny bells struck a few milliseconds apart. Each tiny
  bell is a handful of inharmonic partials between roughly 2.5 and 9 kHz that die away within about
  0.1 seconds.
- **Handbells**: a fundamental, a strong twelfth (3×) and a faint 5.04× partial, each with its own
  decay. A second copy detuned by 0.15% adds a gentle shimmer.
-/

namespace Jingle

/-- Sample rate in Hz, as a `Float`. -/
def sampleRate : Float := Liin.PCM.sampleRate.toFloat

/-- 2π. -/
def twoPi : Float := 2 * Liin.PCM.pi

/-- Beats per minute. -/
def tempo : Float := 120

/-- Length of one beat (a quarter note) in seconds. -/
def beat : Float := 60 / tempo

/-! ## Deterministic randomness -/

/-- A xorshift32 generator, so that every run sounds the same. -/
structure Rng where
  /-- Current state (never 0). -/
  state : UInt32

/-- Returns a uniform value in `[lo, hi)` and the next generator. -/
def Rng.uniform (r : Rng) (lo hi : Float) : Float × Rng :=
  let x := r.state
  let x := x ^^^ (x <<< 13)
  let x := x ^^^ (x >>> 17)
  let x := x ^^^ (x <<< 5)
  (lo + (hi - lo) * x.toFloat / 4294967296.0, ⟨x⟩)

/-! ## Mixing -/

/-- The inner loop of `addPartial`: adds samples `idx` until `stop`.

It is a tail-recursive function rather than a `for` loop so that the `Float` state stays in unboxed
`double` arguments; a `for` loop would box it on every iteration. -/
def addPartialLoop (buf : FloatArray) (idx stop : Nat)
    (env attack c s decayStep attackStep cosω sinω : Float) : FloatArray :=
  if idx < stop then
    let buf := buf.set! idx (buf[idx]! + env * (1 - attack) * s)
    addPartialLoop buf (idx + 1) stop (env * decayStep) (attack * attackStep)
      (c * cosω - s * sinω) (s * cosω + c * sinω) decayStep attackStep cosω sinω
  else buf
termination_by stop - idx

/-- Adds one exponentially decaying sine partial to `buf`, starting at `startSec`.

A 2 ms attack avoids clicks: its gain is `1 - attack`, with `attack` decaying from 1. The partial is
cut off after seven time constants (below 0.1%). Instead of calling `exp` and `sin` for every
sample, the envelopes are multiplied by a constant factor and the oscillator is the rotation
`(c, s) ↦ (c cos ω − s sin ω, s cos ω + c sin ω)`. -/
def addPartial (buf : FloatArray) (startSec freq amp decaySec : Float) : FloatArray :=
  let start := (startSec * sampleRate).round.toUInt64.toNat
  let stop := min buf.size (start + (7 * decaySec * sampleRate).toUInt64.toNat)
  let ω := twoPi * freq / sampleRate
  addPartialLoop buf start stop amp 1 1 0
    (Float.exp (-1 / (decaySec * sampleRate))) (Float.exp (-1 / (0.002 * sampleRate)))
    (Float.cos ω) (Float.sin ω)

/-- One handbell note: `(frequency ratio, relative amplitude, decay in seconds)` for each partial. -/
def handbellPartials : List (Float × Float × Float) :=
  [(1.0, 1.0, 0.9), (3.0, 0.45, 0.35), (5.04, 0.12, 0.12)]

/-- Adds a handbell note of frequency `freq` and loudness `vel` at `startSec`. -/
def addHandbell (buf : FloatArray) (startSec freq vel : Float) : FloatArray :=
  handbellPartials.foldl (init := buf) fun buf (ratio, amp, decay) =>
    let buf := addPartial buf startSec (freq * ratio) (vel * amp) decay
    addPartial buf startSec (freq * ratio * 1.0015) (vel * amp * 0.5) (decay * 0.8)

/-- Adds one shake of the sleigh bells ("rin") at `startSec` with loudness `vel`. -/
def addSleighShake (buf : FloatArray) (rng : Rng) (startSec vel : Float) : FloatArray × Rng :=
  Id.run do
    let mut buf := buf
    let mut rng := rng
    for _ in [0:8] do
      let (offset, r) := rng.uniform 0 0.035
      let (f0, r) := r.uniform 2500 4800
      let (amp, r) := r.uniform 0.25 1.0
      let (decay, r) := r.uniform 0.03 0.09
      rng := r
      for (ratio, rel) in [(1.0, 1.0), (1.47, 0.6), (1.93, 0.35)] do
        buf := addPartial buf (startSec + offset) (f0 * ratio) (0.06 * vel * amp * rel) decay
    pure (buf, rng)

/-! ## The score -/

/-- Note frequencies in Hz (equal temperament, A4 = 440 Hz). -/
def c4 : Float := 261.63
/-- G3 -/
def g3 : Float := 196.00
/-- B3 -/
def b3 : Float := 246.94
/-- E4 -/
def e4 : Float := 329.63
/-- F4 -/
def f4 : Float := 349.23
/-- G4 -/
def g4 : Float := 392.00
/-- C5 -/
def c5 : Float := 523.25
/-- D5 -/
def d5 : Float := 587.33
/-- E5 -/
def e5 : Float := 659.26
/-- G5 -/
def g5 : Float := 783.99

/-- Bars of sleigh bells alone before the melody starts. -/
def introBars : Nat := 1

/-- The melody as `(start in beats from the first melody bar, frequency)`.
"Jin-gle bells, jin-gle bells, jin-gle all the way". -/
def melody : List (Float × Float) :=
  [(0, e5), (1, e5), (2, e5),                -- Jin-gle bells,
   (4, e5), (5, e5), (6, e5),                -- jin-gle bells,
   (8, e5), (9, g5), (10, c5), (11.5, d5),   -- jin-gle all the
   (12, e5)]                                 -- way!

/-- Soft accompaniment chords as `(start in beats from the first melody bar, notes)`. -/
def chords : List (Float × List Float) :=
  [(0, [c4, e4, g4]), (4, [c4, e4, g4]), (8, [c4, e4, g4]), (10, [g3, b3, f4]),
   (12, [c4, e4, g4])]

/-- Number of melody bars (4 beats each). -/
def melodyBars : Nat := 4

/-- Seconds of silence-to-decay after the last bar. -/
def tailSec : Float := 1.8

/-- Synthesizes the whole piece as samples in `[-1, 1]`. -/
def render : FloatArray := Id.run do
  let melodyStart := introBars.toFloat * 4 * beat
  let totalSec := melodyStart + melodyBars.toFloat * 4 * beat + tailSec
  let mut buf := FloatArray.mk (Array.replicate (totalSec * sampleRate).toUInt64.toNat 0)
  -- Sleigh bells on every eighth note: strong on the beat, lighter in between ("rin-rin").
  let mut rng : Rng := ⟨0x2545F491⟩
  for i in [0:(introBars + melodyBars) * 8 + 1] do
    let vel := if i % 2 == 0 then 1.0 else 0.55
    let (b, r) := addSleighShake buf rng (i.toFloat * beat / 2) vel
    buf := b
    rng := r
  for (at_, freq) in melody do
    buf := addHandbell buf (melodyStart + at_ * beat) freq 0.5
  for (at_, notes) in chords do
    for freq in notes do
      buf := addHandbell buf (melodyStart + at_ * beat) freq 0.12
  -- Normalize the peak to 0.6 of full scale and fade out over the last 50 ms.
  let peak := buf.foldl (fun m x => max m x.abs) 0
  let gain := if peak > 0 then 0.6 / peak else 0
  let fade := (0.05 * sampleRate).toUInt64.toNat
  for i in [0:buf.size] do
    let remaining := buf.size - 1 - i
    let g := if remaining < fade then gain * remaining.toFloat / fade.toFloat else gain
    buf := buf.set! i (buf[i]! * g)
  pure buf

/-! ## WAV output -/

/-- Appends `v` as an `n`-byte little-endian unsigned integer. -/
def pushLE (bytes : ByteArray) (v n : Nat) : ByteArray := Id.run do
  let mut bytes := bytes
  for i in [0:n] do
    bytes := bytes.push ((v >>> (8 * i)) % 256).toUInt8
  pure bytes

/-- Wraps 48 kHz mono s16le PCM in a RIFF/WAVE container. -/
def toWav (pcm : ByteArray) : ByteArray :=
  let rate := Liin.PCM.sampleRate
  let frame := Liin.PCM.bytesPerFrame
  let header := pushLE "RIFF".toUTF8 (36 + pcm.size) 4 ++ "WAVEfmt ".toUTF8
  let header := pushLE header 16 4            -- size of the fmt chunk
  let header := pushLE header 1 2             -- format: integer PCM
  let header := pushLE header 1 2             -- channels
  let header := pushLE header rate 4          -- sample rate
  let header := pushLE header (rate * frame) 4  -- bytes per second
  let header := pushLE header frame 2         -- bytes per frame
  let header := pushLE header 16 2            -- bits per sample
  let header := pushLE (header ++ "data".toUTF8) pcm.size 4
  header ++ pcm

end Jingle

/-- Plays the jingle, or writes it to a WAV file with `--wav PATH`. -/
def main (args : List String) : IO UInt32 := do
  let pcm := Liin.PCM.encode Jingle.render
  match args with
  | [] =>
    IO.println s!"jingle: {pcm.size / 2} frames ({pcm.size / 2 / Liin.PCM.sampleRate} s)"
    match ← Liin.playWith {} pcm with
    | .ok _ => return 0
    | .error e =>
      IO.eprintln s!"jingle: {e}"
      return 1
  | ["--wav", path] =>
    IO.FS.writeBinFile path (Jingle.toWav pcm)
    IO.println s!"jingle: wrote {path}"
    return 0
  | _ =>
    IO.eprintln "usage: jingle [--wav PATH]"
    return 2
