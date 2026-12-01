/-!
# Liin.FFI — foreign function declarations and ABI-dependent details

This is the only module that declares C functions directly. Liin has no C code of its own: it calls
functions from macOS libSystem and AudioToolbox through `@[extern]`.

## Zero-cost `BaseIO` (Lean 4.26 and later)

`@[extern "f"] opaque f : USize → BaseIO UInt32` compiles to a plain C call `uint32_t f(size_t)`, with
no world argument and no `EStateM` result object (checked in the C that Lean 4.36.0 generates).
The generated C emits its own prototype for every extern, such as `uint32_t f(size_t);`. Declaring a
function that a header pulled in by `lean.h` (for example `<stdlib.h>`) already declares with different
types is a compile error. That is why Liin uses `mmap`, `wmemset`, `wmemcmp` and `dlsym`, which do not
collide, instead of `malloc` or `memcpy`.

## Type mapping (Apple arm64 / AAPCS64, checked against the SDK 27.0 headers)

| C type | Lean type | Reason |
| --- | --- | --- |
| pointers, `AudioQueueRef`, … | `USize` | both are passed in 64-bit integer registers (x0–x7) |
| `OSStatus` (`SInt32`), `int` | `UInt32` | returned in w0; the bits are kept and Lean reinterprets them as signed |
| `UInt32`, `AudioQueuePropertyID` | `UInt32` | as above |
| `Boolean` (`unsigned char`) | `UInt8` | the generated prototype uses `uint8_t`, so the caller extends it correctly |
| `off_t` | `UInt64` | 64 bits |
| `wchar_t` | `UInt32` | 32-bit signed on Darwin; `wmemcmp` was measured to order values as signed |

Functions that return `void` are not declared (`BaseIO Unit` is not treated as `void`).
-/

namespace Liin.FFI

/-! ## libSystem: memory -/

/-- `void *mmap(void *addr, size_t len, int prot, int flags, int fd, off_t offset)` -/
@[extern "mmap"]
opaque mmap : (addr len : USize) → (prot flags fd : UInt32) → (offset : UInt64) → BaseIO USize

/-- `int munmap(void *addr, size_t len)` -/
@[extern "munmap"]
opaque munmap : (addr len : USize) → BaseIO UInt32

/-- `wchar_t *wmemset(wchar_t *s, wchar_t c, size_t n)`. Used to write 4 bytes at a time. -/
@[extern "wmemset"]
opaque wmemset : (dst : USize) → (value : UInt32) → (count : USize) → BaseIO USize

/-- `int wmemcmp(const wchar_t *s1, const wchar_t *s2, size_t n)`. Used to read 4 bytes at a time. -/
@[extern "wmemcmp"]
opaque wmemcmp : (s1 s2 : USize) → (count : USize) → BaseIO UInt32

/-- `void *dlsym(void *handle, const char *symbol)`. Used to get the callback's function pointer. -/
@[extern "dlsym"]
opaque dlsym : (handle name : USize) → BaseIO USize

/-! ## AudioToolbox: Audio Queue Services -/

/-- `OSStatus AudioQueueNewOutput(const AudioStreamBasicDescription *inFormat,
    AudioQueueOutputCallback inCallbackProc, void *inUserData, CFRunLoopRef inCallbackRunLoop,
    CFStringRef inCallbackRunLoopMode, UInt32 inFlags, AudioQueueRef *outAQ)` -/
@[extern "AudioQueueNewOutput"]
opaque audioQueueNewOutput :
  (format callback userData runLoop runLoopMode : USize) → (flags : UInt32) → (outQueue : USize) →
  BaseIO UInt32

/-- `OSStatus AudioQueueAllocateBuffer(AudioQueueRef inAQ, UInt32 inBufferByteSize,
    AudioQueueBufferRef *outBuffer)` -/
@[extern "AudioQueueAllocateBuffer"]
opaque audioQueueAllocateBuffer : (queue : USize) → (byteSize : UInt32) → (outBuffer : USize) →
  BaseIO UInt32

/-- `OSStatus AudioQueueEnqueueBuffer(AudioQueueRef inAQ, AudioQueueBufferRef inBuffer,
    UInt32 inNumPacketDescs, const AudioStreamPacketDescription *inPacketDescs)` -/
@[extern "AudioQueueEnqueueBuffer"]
opaque audioQueueEnqueueBuffer : (queue buffer : USize) → (numPacketDescs : UInt32) →
  (packetDescs : USize) → BaseIO UInt32

/-- `OSStatus AudioQueueStart(AudioQueueRef inAQ, const AudioTimeStamp *inStartTime)` -/
@[extern "AudioQueueStart"]
opaque audioQueueStart : (queue startTime : USize) → BaseIO UInt32

/-- `OSStatus AudioQueueStop(AudioQueueRef inAQ, Boolean inImmediate)` -/
@[extern "AudioQueueStop"]
opaque audioQueueStop : (queue : USize) → (immediate : UInt8) → BaseIO UInt32

/-- `OSStatus AudioQueueGetProperty(AudioQueueRef inAQ, AudioQueuePropertyID inID,
    void *outData, UInt32 *ioDataSize)` -/
@[extern "AudioQueueGetProperty"]
opaque audioQueueGetProperty :
  (queue : USize) → (propertyId : UInt32) → (outData ioDataSize : USize) → BaseIO UInt32

/-- `OSStatus AudioQueueDispose(AudioQueueRef inAQ, Boolean inImmediate)` -/
@[extern "AudioQueueDispose"]
opaque audioQueueDispose : (queue : USize) → (immediate : UInt8) → BaseIO UInt32

/-! ## Output callback

`AudioQueueOutputCallback` is `void (*)(void *, AudioQueueRef, AudioQueueBufferRef)`. Lean 4.36.0
compiles the function below to `uint32_t liin_aq_output_cb(size_t, size_t, size_t)`.

- Arguments: all three are passed in the 64-bit integer registers x0–x2, the same position and width as
  `void *`.
- Return value: as a C type it does not match `void`. Under AAPCS64 the result is placed in w0, and a
  caller expecting `void` never reads x0 (a caller-saved register). In terms of the C standard this is
  still a call through an incompatible function type; the README records it as a known caveat.
- The body only returns the constant 0 and never touches the Lean runtime (allocation, reference
  counting, thread-local state), so calling it from an internal Audio Queue thread needs no
  `lean_initialize_thread`.

Completion is detected with `AudioQueueStop(queue, false)` and `IsRunning`, not with this callback.
-/

/-- The Audio Queue output callback. It does nothing. -/
@[export liin_aq_output_cb]
def audioQueueOutputCallback (_userData _queue _buffer : USize) : UInt32 := 0

/-- The symbol name looked up with `dlsym` (without the NUL). Must match the `@[export]` name. -/
def outputCallbackSymbol : String := "liin_aq_output_cb"

/-! ## Constants (checked against the SDK 27.0 headers) -/

/-- `RTLD_DEFAULT` is `((void *) -2)` on Darwin. -/
def rtldDefault : USize := 0 - 2

/-- `PROT_READ` -/
def protRead : UInt32 := 0x1
/-- `PROT_WRITE` -/
def protWrite : UInt32 := 0x2
/-- `MAP_PRIVATE` -/
def mapPrivate : UInt32 := 0x0002
/-- `MAP_ANON` -/
def mapAnon : UInt32 := 0x1000
/-- `MAP_FAILED` is `((void *) -1)`. -/
def mapFailed : USize := 0 - 1

/-- `kAudioFormatLinearPCM` = `'lpcm'` -/
def kAudioFormatLinearPCM : UInt32 := 0x6C70636D
/-- `kAudioFormatFlagIsSignedInteger` -/
def kAudioFormatFlagIsSignedInteger : UInt32 := 0x4
/-- `kAudioFormatFlagIsPacked` -/
def kAudioFormatFlagIsPacked : UInt32 := 0x8
/-- `kAudioQueueProperty_IsRunning` = `'aqrn'` -/
def kAudioQueuePropertyIsRunning : UInt32 := 0x6171726E

/-! ## AudioToolbox struct offsets (checked with `offsetof` against SDK 27.0) -/

/-- `sizeof(AudioStreamBasicDescription)` -/
def asbdSize : Nat := 40
/-- `AudioQueueBuffer.mAudioDataBytesCapacity` -/
def aqBufferCapacityOffset : USize := 0
/-- `AudioQueueBuffer.mAudioData` -/
def aqBufferAudioDataOffset : USize := 8
/-- `AudioQueueBuffer.mAudioDataByteSize` -/
def aqBufferByteSizeOffset : USize := 16

end Liin.FFI
