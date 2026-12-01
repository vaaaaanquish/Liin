# Liin

A Lean library that plays sound on macOS using nothing but Lean. 
It generates a 440 Hz sine wave in Lean and plays it for one second through Audio Queue Services.

Everything, including the connection to the OS, is written in `.lean` files.

```sh
lake build
lake exe lean-tone
```

## Using the library

```lean
import Liin

def main : IO Unit := do
  Liin.playTestTone                       -- 440 Hz for one second
  Liin.playPCM Liin.PCM.makeTestTone      -- the same, passing the PCM explicitly
  match ← Liin.playPCMWith {} Liin.PCM.makeTestTone with   -- get failures as values
  | .ok stats => IO.println s!"stopped after {stats.startToStoppedMs} ms"
  | .error e => IO.eprintln e
```

| API | Contract |
| --- | --- |
| `Liin.PCM.makeTestTone : ByteArray` | The spec-defined 96,000 bytes |
| `Liin.playPCM : ByteArray → IO Unit` | Plays the spec-defined PCM and waits until the queue has stopped and been released. Throws `IO.userError` on failure |
| `Liin.playPCMWith : PlayOptions → ByteArray → IO (Except PlayError PlayStats)` | The same, returning failures as `PlayError` and timings as `PlayStats` |
| `Liin.play : ByteArray → IO Unit` | Plays 48 kHz mono s16le PCM of any length up to `Liin.maxSeconds` |
| `Liin.playWith : PlayOptions → ByteArray → IO (Except PlayError PlayStats)` | The same, returning failures and timings. |
| `Liin.PCM.encode : FloatArray → ByteArray` | Encodes samples in `[-1, 1]` as s16le, for sounds synthesized in Lean |


## Example: jingle bells

```sh
lake exe jingle
```

[Examples/Jingle.lean](Examples/Jingle.lean) plays about 11 seconds of sleigh bells.

To hear it without building, listen to [Examples/jingle.mp3](Examples/jingle.mp3). It was made like this:

```sh
lake exe jingle --wav jingle.wav
ffmpeg -i jingle.wav -c:a libmp3lame -q:a 0 -id3v2_version 3 \
  -metadata title="Jingle Bells (Liin)" -metadata artist="Liin" \
  -metadata comment="Synthesized in Lean" Examples/jingle.mp3
```

## Linting and formatting

  ```sh
  lake build
  lake lint
  ```

## License

[MIT](LICENSE)
