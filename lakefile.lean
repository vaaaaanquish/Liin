import Lake
open Lake DSL

/-- Runs `xcrun` to locate the Xcode SDK and linker. -/
def xcrun (args : Array String) : IO String := do
  let out ← IO.Process.output { cmd := "xcrun", args }
  if out.exitCode != 0 then
    throw <| IO.userError s!"xcrun {args}: {out.stderr}"
  pure out.stdout.trimAscii.toString

/-- Linker arguments for executables that use Liin.

- The `ld64.lld` bundled with Lean cannot read the `.tbd` files of macOS SDK 27 (`arm64e.x1`
  targets), so Xcode's `ld` is used instead.
- AudioToolbox is linked from the SDK.
- `-u _liin_aq_output_cb` keeps `-dead_strip` from removing the callback, which is looked up with
  `dlsym`. -/
def liinLinkArgs : Array String := run_io do
  let sdk ← xcrun #["--show-sdk-path"]
  let ld ← xcrun #["-f", "ld"]
  pure #[s!"--ld-path={ld}", s!"-F{sdk}/System/Library/Frameworks",
    "-framework", "AudioToolbox", "-Wl,-u,_liin_aq_output_cb"]

package liin where
  moreLinkArgs := liinLinkArgs
  -- Require doc comments on public declarations; `lake lint` also runs the `linter.extra` set.
  leanOptions := #[⟨`linter.missingDocs, true⟩]
  builtinLint := true

lean_lib Liin where
  -- leanc compiles with -fvisibility=hidden. Restore default visibility for this library only, so
  -- that the callback becomes a dynamic symbol `dlsym` can find.
  -- Declaring wmemcmp with Lean's types triggers a clang warning about a mismatch with its builtin
  -- declaration; silence it.
  moreLeancArgs := #["-fvisibility=default", "-Wno-incompatible-library-redeclaration"]

@[default_target]
lean_exe «lean-tone» where
  root := `Main

lean_exe «liin-check» where
  root := `Tests.Check

lean_exe jingle where
  root := `Examples.Jingle
