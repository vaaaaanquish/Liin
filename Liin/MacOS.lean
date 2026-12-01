import Liin.FFI
import Liin.Memory
import Liin.PCM

/-!
# Liin.MacOS — playback with Audio Queue Services

Playback steps (spec v0.1 §5):

1. Allocate a scratch page with `mmap` and write the `AudioStreamBasicDescription` and the callback
   name into it.
2. Get the callback's function pointer with `dlsym` and create a queue on the default output device
   with `AudioQueueNewOutput`.
3. Allocate one buffer the size of the PCM with `AudioQueueAllocateBuffer` and copy the PCM into it.
4. `AudioQueueEnqueueBuffer` → `AudioQueueStart`.
5. Wait for `IsRunning` to become 1, then call `AudioQueueStop(queue, false)` and wait for it to go
   back to 0. Observing 1 first keeps the 0 right after start from being mistaken for completion.
6. `AudioQueueDispose(queue, true)` (which also frees the buffer) → `munmap`.

Only resources that were actually acquired are released, in reverse order, on both the success and
the failure paths. If cleanup fails too, the original cause is kept in
`PlayError.withCleanupFailures`.
-/

namespace Liin
open Liin.FFI Liin.Memory

/-- Fault injection points (for testing failure paths). Playback fails right after acquiring the
named resource. -/
inductive FaultPoint where
  /-- After the scratch page is allocated. -/
  | afterScratch
  /-- After the queue is created. -/
  | afterQueue
  /-- After the buffer is allocated. -/
  | afterBuffer
  /-- After the buffer is enqueued. -/
  | afterEnqueue
  /-- After the queue is started. -/
  | afterStart
  deriving Repr, BEq, Inhabited

/-- Every fault injection point, in acquisition order. -/
def FaultPoint.all : List FaultPoint :=
  [.afterScratch, .afterQueue, .afterBuffer, .afterEnqueue, .afterStart]

/-- The constructor name, for messages. -/
def FaultPoint.name : FaultPoint → String
  | .afterScratch => "afterScratch"
  | .afterQueue => "afterQueue"
  | .afterBuffer => "afterBuffer"
  | .afterEnqueue => "afterEnqueue"
  | .afterStart => "afterStart"

/-- Why playback failed. -/
inductive PlayError where
  /-- The PCM length is not accepted. `expected` describes what is. No native API was called. -/
  | invalidLength (actual : Nat) (expected : String)
  /-- An OS resource could not be obtained (`mmap`, `dlsym`, insufficient buffer capacity). -/
  | resource (what : String)
  /-- An OS API returned a nonzero `OSStatus`. `status` is the raw 32-bit value. -/
  | osStatus (api : String) (status : UInt32)
  /-- The state did not change before the deadline. -/
  | timeout (waitingFor : String) (elapsedMs : Nat)
  /-- Failure caused by fault injection. -/
  | injected (point : FaultPoint)
  /-- Playback succeeded but cleanup failed. -/
  | cleanupFailed (failures : List PlayError)
  /-- Playback failed and cleanup failed too. `primary` is the original cause. -/
  | withCleanupFailures (primary : PlayError) (failures : List PlayError)
  deriving Repr, Inhabited

/-- Formats an `OSStatus` as signed decimal, plus its FourCC when printable
(for example `-50` or `1718449215 ('fmt?')`). -/
def formatOSStatus (s : UInt32) : String :=
  let signed := s.toInt32.toInt
  let bytes := [(s >>> 24) &&& 0xFF, (s >>> 16) &&& 0xFF, (s >>> 8) &&& 0xFF, s &&& 0xFF]
  if bytes.all (fun b => 0x20 ≤ b && b < 0x7F) then
    s!"{signed} ('{String.ofList (bytes.map fun b => Char.ofNat b.toNat)}')"
  else
    toString signed

/-- A human-readable description of the error. -/
partial def PlayError.toString : PlayError → String
  | .invalidLength n e => s!"invalid PCM length: {n} bytes (expected {e})"
  | .resource what => what
  | .osStatus api s => s!"{api}: OSStatus {formatOSStatus s}"
  | .timeout w ms => s!"timeout after {ms} ms waiting for {w}"
  | .injected p => s!"injected failure at {p.name}"
  | .cleanupFailed fs => s!"cleanup failed: {", ".intercalate (fs.map PlayError.toString)}"
  | .withCleanupFailures e fs =>
    s!"{e.toString} (cleanup also failed: {", ".intercalate (fs.map PlayError.toString)})"

instance : ToString PlayError := ⟨PlayError.toString⟩

/-- Playback settings. The defaults give the behavior of spec v0.1. -/
structure PlayOptions where
  /-- Deadline from `AudioQueueStart` until the queue has stopped (the spec says 10 seconds). -/
  timeoutMs : Nat := 10000
  /-- Interval between `IsRunning` checks. -/
  pollMs : UInt32 := 5
  /-- Fault injection (for tests). -/
  failAt : Option FaultPoint := none
  /-- Pass a format the OS rejects, to provoke an OS error (for tests). -/
  corruptFormat : Bool := false
  /-- Where to record resource acquisition and release (for tests). -/
  trace : Option (IO.Ref (Array String)) := none

/-- Timings measured during playback. -/
structure PlayStats where
  /-- From `AudioQueueStart` until `IsRunning = 1` is observed. -/
  startToRunningMs : Nat
  /-- From `AudioQueueStart` until `IsRunning = 0` (stopped) is observed. -/
  startToStoppedMs : Nat
  deriving Repr

private abbrev M := ExceptT PlayError IO

/-! Scratch page layout (every field 4-byte aligned; the ASBD is 8-byte aligned). -/
private def scratchSize : USize := 4096
private def offFormat : USize := 0
private def offOutQueue : USize := 64
private def offOutBuffer : USize := 72
private def offPropData : USize := 80
private def offPropSize : USize := 84
private def offCompare : USize := 88
private def offSymbol : USize := 128

private def log (opts : PlayOptions) (msg : String) : IO Unit := do
  if let some r := opts.trace then r.modify (·.push msg)

private def inject (opts : PlayOptions) (p : FaultPoint) : M Unit := do
  if opts.failAt == some p then throw (.injected p)

private def check (api : String) (status : UInt32) : M Unit := do
  if status != 0 then throw (.osStatus api status)

/-- Writes the fixed-format `AudioStreamBasicDescription` of spec §4. -/
private def writeFormat (p : USize) (corrupt : Bool) : BaseIO Unit := do
  writeU64 p (48000.0 : Float).toBits                                   -- mSampleRate
  writeU32 (p + 8) kAudioFormatLinearPCM                                -- mFormatID
  writeU32 (p + 12) (kAudioFormatFlagIsSignedInteger ||| kAudioFormatFlagIsPacked)  -- mFormatFlags
  writeU32 (p + 16) 2                                                   -- mBytesPerPacket
  writeU32 (p + 20) 1                                                   -- mFramesPerPacket
  writeU32 (p + 24) 2                                                   -- mBytesPerFrame
  writeU32 (p + 28) 1                                                   -- mChannelsPerFrame
  writeU32 (p + 32) (if corrupt then 13 else 16)                        -- mBitsPerChannel
  writeU32 (p + 36) 0                                                   -- mReserved

/-- Merges cleanup results into the main result without losing the original cause. -/
private def combine (r : Except PlayError α) (failures : List PlayError) : Except PlayError α :=
  match r, failures with
  | r, [] => r
  | .ok _, fs => .error (.cleanupFailed fs)
  | .error e, fs => .error (.withCleanupFailures e fs)

private def isRunning (base queue : USize) : M Bool := do
  writeU32 (base + offPropData) 0
  writeU32 (base + offPropSize) 4
  check "AudioQueueGetProperty(IsRunning)"
    (← audioQueueGetProperty queue kAudioQueuePropertyIsRunning (base + offPropData)
      (base + offPropSize))
  let v ← readU32 (base + offPropData) (base + offCompare)
  pure (v != 0)

/-- Waits until `IsRunning` equals `target`, sleeping with `IO.sleep` rather than busy-waiting. -/
private partial def waitRunning (opts : PlayOptions) (base queue : USize) (target : Bool)
    (startedAt : Nat) (what : String) : M Nat := do
  if (← isRunning base queue) == target then
    return (← IO.monoMsNow) - startedAt
  let elapsed := (← IO.monoMsNow) - startedAt
  if elapsed ≥ opts.timeoutMs then throw (.timeout what elapsed)
  IO.sleep opts.pollMs
  waitRunning opts base queue target startedAt what

/-- From buffer allocation until the queue has stopped. The caller disposes of the queue. -/
private def runQueue (opts : PlayOptions) (base queue : USize) (pcm : ByteArray)
    (started : IO.Ref Bool) : M PlayStats := do
  let size := pcm.size.toUInt32
  check "AudioQueueAllocateBuffer"
    (← audioQueueAllocateBuffer queue size (base + offOutBuffer))
  let buffer := (← readU64 (base + offOutBuffer) (base + offCompare)).toUSize
  log opts "acquire buffer (owned by queue)"
  inject opts .afterBuffer
  let capacity ← readU32 (buffer + aqBufferCapacityOffset) (base + offCompare)
  if capacity < size then
    throw (.resource s!"AudioQueueAllocateBuffer: capacity {capacity} < {size}")
  let audioData := (← readU64 (buffer + aqBufferAudioDataOffset) (base + offCompare)).toUSize
  writeBytes audioData pcm
  writeU32 (buffer + aqBufferByteSizeOffset) size
  check "AudioQueueEnqueueBuffer" (← audioQueueEnqueueBuffer queue buffer 0 0)
  inject opts .afterEnqueue
  check "AudioQueueStart" (← audioQueueStart queue 0)
  started.set true
  let startedAt ← IO.monoMsNow
  log opts "start queue"
  inject opts .afterStart
  let toRunning ← waitRunning opts base queue true startedAt "IsRunning = 1"
  -- Non-immediate stop: the queue plays every enqueued buffer to the end before stopping.
  check "AudioQueueStop(false)" (← audioQueueStop queue 0)
  let toStopped ←
    waitRunning opts base queue false startedAt "IsRunning = 0 after AudioQueueStop(false)"
  started.set false
  log opts "queue stopped"
  pure { startToRunningMs := toRunning, startToStoppedMs := toStopped }

/-- Creates the queue, plays, and disposes of the queue on both success and failure. -/
private def withQueue (opts : PlayOptions) (base : USize) (pcm : ByteArray) : M PlayStats := do
  writeFormat (base + offFormat) opts.corruptFormat
  writeCString (base + offSymbol) outputCallbackSymbol
  let callback ← dlsym rtldDefault (base + offSymbol)
  if callback == 0 then
    throw (.resource s!"dlsym: symbol '{outputCallbackSymbol}' not found (check link flags)")
  check "AudioQueueNewOutput"
    (← audioQueueNewOutput (base + offFormat) callback 0 0 0 0 (base + offOutQueue))
  let queue := (← readU64 (base + offOutQueue) (base + offCompare)).toUSize
  log opts "acquire queue"
  let started ← IO.mkRef false
  let r ← (do inject opts .afterQueue; runQueue opts base queue pcm started).run
  let mut failures : List PlayError := []
  if ← started.get then
    -- Left while still playing (failure or timeout): try an immediate stop.
    let s ← audioQueueStop queue 1
    log opts "stop queue (immediate)"
    if s != 0 then failures := failures ++ [.osStatus "AudioQueueStop(true)" s]
  let s ← audioQueueDispose queue 1
  log opts "release queue"
  if s != 0 then failures := failures ++ [.osStatus "AudioQueueDispose" s]
  ExceptT.mk (pure (combine r failures))

/-- Plays PCM whose length has already been validated (48 kHz mono s16le, nonzero, fits in one
Audio Queue buffer). -/
private def playValidated (opts : PlayOptions) (pcm : ByteArray) :
    IO (Except PlayError PlayStats) := do
  let some region ← Region.alloc scratchSize
    | return .error (.resource "mmap: could not allocate scratch page")
  log opts "acquire scratch"
  let r ← (do inject opts .afterScratch; withQueue opts region.addr pcm).run
  let s ← region.free
  log opts "release scratch"
  pure (combine r (if s == 0 then [] else [.resource s!"munmap failed: {s.toInt32}"]))

/-- Plays the spec-defined PCM and waits until the queue has stopped and been released.
Returns the measured timings, or the failure as a `PlayError`. Only exactly 96,000 bytes are
accepted (spec v0.1); use `playWith` for other lengths. -/
def playPCMWith (opts : PlayOptions) (pcm : ByteArray) : IO (Except PlayError PlayStats) := do
  if pcm.size != PCM.byteSize then
    return .error (.invalidLength pcm.size s!"exactly {PCM.byteSize}")
  playValidated opts pcm

/-- The longest PCM `playWith` accepts, in seconds. The whole sound goes into one buffer. -/
def maxSeconds : Nat := 60

/-- Plays 48 kHz mono signed 16-bit little-endian PCM of any length up to `maxSeconds`, and waits
until it has finished and resources are released. The deadline is the PCM's duration plus
`opts.timeoutMs`. -/
def playWith (opts : PlayOptions) (pcm : ByteArray) : IO (Except PlayError PlayStats) := do
  let maxBytes := maxSeconds * PCM.sampleRate * PCM.bytesPerFrame
  if pcm.size == 0 || pcm.size % PCM.bytesPerFrame != 0 || pcm.size > maxBytes then
    return .error (.invalidLength pcm.size
      s!"a nonzero multiple of {PCM.bytesPerFrame}, at most {maxBytes}")
  let durationMs := pcm.size / PCM.bytesPerFrame * 1000 / PCM.sampleRate
  playValidated { opts with timeoutMs := opts.timeoutMs + durationMs } pcm

/-- Plays 48 kHz mono signed 16-bit little-endian PCM of any length up to `maxSeconds`
(see `playWith`). Throws `IO.userError` on failure. -/
def play (pcm : ByteArray) : IO Unit := do
  match ← playWith {} pcm with
  | .ok _ => pure ()
  | .error e => throw (IO.userError (toString e))

/-- Plays the spec-defined PCM (same format as `PCM.makeTestTone`, 96,000 bytes) and waits until
playback has finished and resources are released. -/
def playPCM (pcm : ByteArray) : IO Unit := do
  match ← playPCMWith {} pcm with
  | .ok _ => pure ()
  | .error e => throw (IO.userError (toString e))

/-- Plays the 440 Hz test tone for one second. -/
def playTestTone : IO Unit :=
  playPCM PCM.makeTestTone

end Liin
