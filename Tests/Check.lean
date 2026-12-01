import Liin

/-!
# liin-check — automated checks for acceptance criteria A2, A3, A5 and A6

```sh
lake exe liin-check pcm        # A2, A3 (silent)
lake exe liin-check faults     # A6 (the afterStart injection makes a brief sound)
lake exe liin-check play       # play once and print timings
lake exe liin-check repeat 20  # A5 (20 sequential plays, about 20 seconds)
```
-/

open Liin

/-- Counts failed expectations. -/
structure Checker where
  /-- Number of failures so far. -/
  failures : IO.Ref Nat

/-- Prints the result of one expectation and counts it if it failed. -/
def Checker.expect (c : Checker) (name : String) (ok : Bool) (detail : String := "") :
    IO Unit := do
  if ok then IO.println s!"  ok   {name}"
  else
    IO.println s!"  FAIL {name}{if detail.isEmpty then "" else s!": {detail}"}"
    c.failures.modify (· + 1)

/-! ## A2, A3: PCM -/

/-- A2 (format, amplitude, end points, encoding) and A3 (dominant frequency). -/
def checkPCM (c : Checker) : IO Unit := do
  IO.println "A2: PCM format, amplitude, end points and encoding"
  let pcm := PCM.makeTestTone
  let s (n : Nat) := PCM.readInt16LE pcm n
  c.expect "96,000 bytes" (pcm.size == 96000) s!"{pcm.size}"
  c.expect "first and last samples are 0" (s 0 == 0 && s 47999 == 0) s!"{s 0}, {s 47999}"
  let samples := (List.range PCM.frameCount).map s
  let mx := samples.foldl max 0
  let mn := samples.foldl min 0
  -- 0.2 × 32767 = 6553.4. A sample lands exactly on phase 1/4, so the peak is 6553.
  c.expect "peak amplitude 6553 (0.2 of full scale)" (mx == 6553 && mn == -6553)
    s!"max {mx}, min {mn}"
  let fadeOk := (List.range PCM.frameCount).all fun n =>
    let bound : Float := 0.2 * 32767 * PCM.envelope n + 0.5
    (s n).natAbs.toFloat ≤ bound
  c.expect "every sample within 0.2 × envelope(n)" fadeOk
  let fadeIn := (List.range 240).all fun n =>
    (s n).natAbs.toFloat ≤ 6553.4 * n.toFloat / 240 + 0.5
  let fadeOut := (List.range 240).all fun k =>
    (s (47999 - k)).natAbs.toFloat ≤ 6553.4 * k.toFloat / 240 + 0.5
  c.expect "linear fade over the first and last 240 frames" (fadeIn && fadeOut)
  -- Computed by hand: n=240 has phase 0.2, sin(0.4π) × 6553.4 = 6232.65 → 6233 = 0x1859
  c.expect "n=240 → 6233 → bytes 59 18" (pcm.get! 480 == 0x59 && pcm.get! 481 == 0x18)
    s!"{pcm.get! 480} {pcm.get! 481}"
  -- n=840 has phase 0.7, −6233 → two's complement 0xE7A7 → bytes A7 E7
  c.expect "n=840 → -6233 → bytes A7 E7" (pcm.get! 1680 == 0xA7 && pcm.get! 1681 == 0xE7)
    s!"{pcm.get! 1680} {pcm.get! 1681}"
  c.expect "ties round away from zero"
    ((2.5 : Float).round == 3 && (-2.5 : Float).round == -3)

  IO.println "A3: dominant frequency"
  -- Upward zero crossings in the middle section (0.1–0.9 s), found by linear interpolation.
  let mut crossings : Array Float := #[]
  for n in [4801:43200] do
    let a := s (n - 1)
    let b := s n
    if a < 0 && 0 ≤ b then
      let t := (n - 1).toFloat + (-a).toNat.toFloat / (b - a).toNat.toFloat
      crossings := crossings.push t
  let k := crossings.size
  let f : Float := (k - 1).toFloat * 48000.0 / (crossings[k - 1]! - crossings[0]!)
  c.expect s!"frequency estimated from {k} upward zero crossings, {f} Hz, is 440 ± 0.1 Hz"
    ((f - 440).abs < 0.1)

/-! ## A6: failure paths and resource release -/

/-- Whether every acquisition in the trace has a matching release. -/
def balanced (trace : Array String) : Bool :=
  let has (m : String) := trace.contains m
  (!has "acquire scratch" || has "release scratch") &&
  (!has "acquire queue" || has "release queue") &&
  (!has "start queue" || has "queue stopped" || has "stop queue (immediate)")

/-- A6: invalid input lengths, fault injection, and an error returned by the OS. -/
def checkFaults (c : Checker) : IO Unit := do
  IO.println "A6: invalid input length"
  for n in [0, 2, 95998, 95999, 96001, 96002] do
    let trace ← IO.mkRef #[]
    let r ← playPCMWith { trace := some trace } (ByteArray.mk (Array.replicate n 0))
    let t ← trace.get
    let ok := match r with
      | .error (.invalidLength m _) => m == n && t.isEmpty
      | _ => false
    c.expect s!"{n} bytes rejected before any native API call" ok

  IO.println "A6: invalid input length for the general `playWith`"
  let maxBytes := maxSeconds * PCM.sampleRate * PCM.bytesPerFrame
  for n in [0, 1, 96001, maxBytes + 2] do
    let trace ← IO.mkRef #[]
    let r ← playWith { trace := some trace } (ByteArray.mk (Array.replicate n 0))
    let t ← trace.get
    let ok := match r with
      | .error (.invalidLength m _) => m == n && t.isEmpty
      | _ => false
    c.expect s!"{n} bytes rejected before any native API call" ok

  IO.println "A6: failure partway through acquisition (fault injection)"
  for p in FaultPoint.all do
    let trace ← IO.mkRef #[]
    let r ← playPCMWith { failAt := some p, trace := some trace } PCM.makeTestTone
    let t ← trace.get
    let ok := match r with
      | .error (.injected q) => q == p && balanced t
      | _ => false
    c.expect s!"fails at {p.name} and releases what was acquired" ok
      s!"{repr r |>.pretty} {t}"
    IO.println s!"         trace: {t.toList}"

  IO.println "A6: error returned by the OS"
  let trace ← IO.mkRef #[]
  let r ← playPCMWith { corruptFormat := true, trace := some trace } PCM.makeTestTone
  let t ← trace.get
  let ok := match r with
    | .error (.osStatus "AudioQueueNewOutput" s) => s != 0 && balanced t
    | _ => false
  c.expect "an unsupported format fails with an OSStatus from AudioQueueNewOutput and frees the scratch page" ok
    (match r with | .error e => toString e | .ok _ => "unexpectedly succeeded")
  if let .error e := r then IO.println s!"         error: {e}"

/-! ## Playback -/

/-- Plays the test tone once and checks that it ran to the end with balanced resources. -/
def playOnce (c : Checker) (i : Nat) : IO Unit := do
  let trace ← IO.mkRef #[]
  let t0 ← IO.monoMsNow
  let r ← playPCMWith { trace := some trace } PCM.makeTestTone
  let t1 ← IO.monoMsNow
  match r with
  | .ok st =>
    c.expect
      s!"#{i} finished (running {st.startToRunningMs} ms, stopped {st.startToStoppedMs} ms, total {t1 - t0} ms)"
      (st.startToStoppedMs ≥ 1000 && balanced (← trace.get))
  | .error e => c.expect s!"#{i} playback" false (toString e)

/-- Entry point. -/
def main (args : List String) : IO UInt32 := do
  let c : Checker := ⟨← IO.mkRef 0⟩
  match args with
  | ["pcm"] => checkPCM c
  | ["faults"] => checkFaults c
  | ["play"] => playOnce c 1
  | ["repeat", n] =>
    let some n := n.toNat? | IO.eprintln "repeat: count must be a natural number"; return 2
    IO.println s!"A5: {n} sequential plays in one process"
    for i in [1:n+1] do playOnce c i
  | _ =>
    IO.eprintln "usage: liin-check (pcm | faults | play | repeat N)"
    return 2
  let f ← c.failures.get
  IO.println (if f == 0 then "all passed" else s!"{f} failed")
  return (if f == 0 then 0 else 1)
