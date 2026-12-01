import Liin

/-- `lean-tone`: plays the 440 Hz test tone for one second. Takes no arguments. -/
def main (args : List String) : IO UInt32 := do
  if let a :: _ := args then
    IO.eprintln s!"lean-tone: unknown argument: {a}\nusage: lean-tone"
    return 2
  match ← Liin.playPCMWith {} Liin.PCM.makeTestTone with
  | .ok _ => return 0
  | .error e =>
    IO.eprintln s!"lean-tone: {e}"
    return 1
