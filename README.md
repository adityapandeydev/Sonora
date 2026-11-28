# Sonora

Sonora is a music composition and sound design application. A song is written as a plain-text score; Sonora synthesizes it, plays it, and exports it as audio. Everything musical (parsing, synthesis, effects, mixing, playback, project files, undo, crash recovery) is implemented in Haskell. A thin desktop host written in Go and a React interface sit on top of that engine.

The same engine is available three ways:

| Form | What it is | Entry point |
| --- | --- | --- |
| Desktop app | Windows application: score editor, sound editor with audition keyboard, mixer, generator, export | `desktop/` (Wails v3, Go + React) |
| Engine service | Long-running process that owns a project and speaks line-delimited JSON on stdin/stdout | `service/Main.hs` (`sonora-service`) |
| CLI and library | Render, play, generate and inspect scores from a terminal, or use the modules from Haskell | `app/Main.hs` (`sonora`), `src/Sonora.hs` |

## Contents

- [Architecture](#architecture)
- [Engine internals](#engine-internals)
- [Project model](#project-model)
- [Desktop application](#desktop-application)
- [Service protocol](#service-protocol)
- [Score language](#score-language)
- [Building, testing and packaging](#building-testing-and-packaging)
- [Command-line interface](#command-line-interface)
- [Library](#library)
- [Repository layout](#repository-layout)
- [License](#license)

## Architecture

Three processes cooperate. The React interface never touches audio or project data directly; it sends requests through the Go host to the Haskell engine and renders the views the engine returns. Audio samples never leave the engine: rendering, mixing and playback all happen inside `sonora-service`, which writes to the Windows audio engine (WASAPI) through a direct FFI binding.

```mermaid
flowchart LR
    subgraph UI["React interface (WebView2)"]
        Workspace["Workspace: tracks, sound editor, score editor, timeline"]
        Dialogs["Generate, Export, File, Versions, Recovery"]
    end

    subgraph Host["Go host (Wails v3)"]
        EngineService["EngineService: forwards calls and events"]
        WindowService["WindowService: close confirmation"]
        Supervisor["Supervisor: starts, restarts and stops the engine"]
    end

    subgraph Engine["sonora-service (Haskell)"]
        Server["Server: protocol, serial queue, cancellation"]
        Session["Session: project, history, render jobs, audio, autosave"]
        Render["Render: stems, mix, limiter"]
        Mixer["Mixer: song and audition voices"]
    end

    WASAPI[("Windows audio (WASAPI)")]
    Disk[("Project files, WAV exports, autosave")]

    UI -- "bindings (method calls)" --> EngineService
    EngineService -- "events" --> UI
    UI -- "close request handshake" --> WindowService
    EngineService --> Supervisor
    Supervisor -- "JSON lines over stdin/stdout" --> Server
    Server --> Session
    Session --> Render
    Session --> Mixer
    Mixer -- "FFI" --> WASAPI
    Session --> Disk
```

Design rules the code follows:

- **The engine owns all state.** The project, its revision counter, undo history, render cache and autosave live in the Haskell session. The interface keeps only what it is drawing and the text being typed.
- **The host is plumbing.** Go supervises the engine process (a Windows Job Object ends it with the host), forwards requests and events without interpreting them, and handles window lifecycle. It has no knowledge of music or project data.
- **No native audio library.** Audio output is a Haskell mixer feeding WASAPI through COM calls on a bound thread. The engine executable depends only on system DLLs.

## Engine internals

### From text to sound

A score edit flows through these stages. Each stage is a pure function except the final device write and the file write.

```mermaid
flowchart TD
    Text["Score text (as typed)"] --> Parse["Parse (Parsec)"]
    Parse -->|errors| Diagnostics["Diagnostics; last valid score keeps playing"]
    Parse -->|AST| Compile["Compile: resolve each track's sound<br/>override > score instrument > preset > default"]
    Compile --> Stems["Render stems, one per track<br/>(cached by sample rate, tempo, notes, sound)"]
    Stems --> Mix["Mix: gain, equal-power pan, mute, solo,<br/>master, fixed song gain"]
    Mix --> Limit["Limiter: unchanged up to 0.95, soft above"]
    Limit --> Play["Playback buffer, swapped in at the current position"]
    Limit --> Export["WAV export: 44.1, 48 or 96 kHz; 16, 24 or 32-bit float"]
```

- **Stems.** Each track is synthesized once and cached under a key of sample rate, tempo, its notes and its sound. Changing the mix only remixes cached stems; changing one track's sound re-synthesizes only that track.
- **Mixing.** The song gain is derived from the stems alone (it brings the unity mix to a 0.95 peak), so level, mute, solo and master changes are always audible rather than renormalised away. At the default mix the output equals the normalised sum of the tracks bit for bit.
- **Synthesis.** Each voice mixes up to eight oscillators (sine, triangle, saw, square with variable width, white and pink noise), runs them through a state-variable filter (low-pass, high-pass, band-pass, notch) swept by its own envelope, and shapes the result with an ADSR amplitude envelope. Effects (distortion, chorus, tremolo, delay, Schroeder reverb) are applied as a chain.

### Rendering and playback

Render jobs run on worker threads. Only the newest job matters: a newer edit cancels the running job, and a result for inputs that are no longer current is discarded.

```mermaid
stateDiagram-v2
    [*] --> Idle
    Idle --> Rendering: score or mix changed
    Rendering --> Rendering: newer change (job replaced)
    Rendering --> Ready: render matches the project
    Rendering --> Failed: synthesis error
    Rendering --> Outdated: cancelled
    Ready --> Rendering: score or mix changed
    Outdated --> Rendering: render requested
    Failed --> Rendering: try again
```

The mixer has two voices. The song voice plays the latest render; a new render replaces the buffer at the current position with a 4 ms crossfade, so editing during playback does not interrupt it. The audition voice plays single notes over the song.

```mermaid
sequenceDiagram
    actor User
    participant UI as React interface
    participant S as Session
    participant W as Render worker
    participant M as Mixer
    User->>UI: types in the score
    UI->>S: project.setScore (after 250 ms idle)
    S->>S: parse, record undo step, compile
    S->>W: start render job (revision n)
    S-->>UI: project view (diagnostics, tracks, outline)
    W-->>S: render.progress events
    W->>S: finished buffer
    alt still the newest job
        S->>M: replace song buffer at current position
        S-->>UI: render.finished
    else superseded
        S->>S: discard result
    end
    M-->>UI: transport events (position, 25 per second)
```

### Audition

Pressing a key renders one note through the track's full sound (voice, effects, limiter) and plays it on the audition voice. Releasing the key renders the same note again with its gate ending at the current play position and swaps that buffer in. Because synthesis is causal, the new buffer is identical up to the release, so the swap is seamless. Changing a sound while a note sounds re-renders it the same way; superseded renders are killed and stale results dropped.

### Undo, autosave and recovery

- **Undo.** Every project change is recorded as a snapshot. Quick runs of the same change (a burst of typing, repeated nudges of one control) merge into one step; a run that returns to where it began leaves no step. Up to 200 steps are kept.
- **Autosave.** While there are unsaved changes, the engine writes the project (both the text as typed and the last valid score) to `%LOCALAPPDATA%\Sonora\recovery` every two seconds. Saving or choosing not to save removes it. A dedicated lock orders every access to that file, so a write in progress can never resurrect an autosave that was just discarded.
- **Recovery.** When an engine starts and finds an autosave, the interface offers it before anything else can overwrite it. An autosave that cannot be read is set aside under a dated name, never deleted.

## Project model

The engine's project state, as Haskell types. A track keeps a stable id across renames and edits; a track that disappears from the score is retired with its settings, and gets them back if a track of the same name returns.

```mermaid
classDiagram
    class Project {
        Text scoreText
        Maybe ValidScore validScore
        List~Diagnostic~ diagnostics
        List~TrackState~ tracks
        List~RetiredTrack~ retired
        MasterMix master
        Int nextTrack
        Revision revision
    }
    class ValidScore {
        Text text
        ASTSong ast
    }
    class TrackState {
        TrackId id
        Text scoreName
        Text scoreInstrument
        Maybe Patch patchOverride
        TrackMix mix
    }
    class RetiredTrack {
        TrackId id
        Text name
        Maybe Patch patch
        TrackMix mix
    }
    class TrackMix {
        Double gain
        Double pan
        Bool mute
        Bool solo
    }
    class Patch {
        Text name
        VoiceConfig voice
        List~EffectSpec~ effects
    }
    class VoiceConfig {
        List~OscSetting~ oscillators
        FilterType filter
        Double cutoff
        Double resonance
        Double sweep
        ADSR filterEnvelope
        ADSR amplitudeEnvelope
    }
    class Diagnostic {
        Severity severity
        Maybe Int line
        Maybe Int column
        Text message
    }
    Project "1" *-- "0..1" ValidScore
    Project "1" *-- "*" TrackState
    Project "1" *-- "*" RetiredTrack
    Project "1" *-- "*" Diagnostic
    TrackState *-- TrackMix
    TrackState o-- "0..1" Patch : override
    RetiredTrack o-- "0..1" Patch
    Patch *-- VoiceConfig
```

Changes are made by commands (`setScoreText`, `setTrackPatch`, `resetTrackPatch`, `updateTrackMix`, `setMasterGain`, `adoptRetiredSettings`), each validated before it is applied. A rejected command changes nothing and names the fields at fault.

**Project files** (`.sonoraproj`) are versioned JSON holding the score text, the last valid score, tracks with their ids, sound overrides and mixes, retired tracks, the master level and kept versions. Reading checks every value against the same limits as the commands; a damaged file, or one written by a newer Sonora, is refused and nothing changes. Older format versions are upgraded through a chain of migrations. Writes go to a temporary file that replaces the old one only when complete. A plain `.sonora` score is separate: it holds only the text and can be imported or exported on its own.

## Desktop application

The workspace is built around one selected track: its sound in the centre, its part of the score beside it, and the whole song on a timeline below.

- **Tracks.** Each row selects a track and holds mute and solo. The selected track also shows level and pan; the master level sits below the list.
- **Sound editor.** Oscillators, filter with its response curve, both envelopes with their shapes, and effects in the order they process the sound. A piano keyboard (or keys A to K) auditions notes; Z and X change octave. Dragging a control previews it on the sounding note; releasing applies it to the track as one undo step.
- **Score editor.** Shows the selected track's lines or the whole score, with line numbers, bar numbers that jump playback, the lines being heard highlighted, and problems listed with their track. Undo and redo use the engine's history and keep the caret at the change.
- **Timeline.** Waveform of the render, a note lane per track, seeking, and a loop with draggable ends. Ctrl+L loops the bar at the caret.
- **Generate.** Builds a three-track song (lead, chords, bass) from a key, scale, tempo, length and seed. The same settings always give the same song; every track lasts exactly the requested bars. Generating keeps the replaced score as a version.
- **Files.** New, Open, Save, Save as, and score import and export, with a question before unsaved work is replaced, including when the window is closed.
- **Export.** WAV at a chosen rate and depth, with progress and cancel.

Keyboard: Space or Ctrl+Space play and pause, Ctrl+. stops, Ctrl+Z and Ctrl+Y undo and redo, Ctrl+N, Ctrl+O, Ctrl+S and Ctrl+Shift+S manage files, F8 moves between problems, Ctrl+1 to Ctrl+9 select tracks, Ctrl+E focuses the score. Both a light and a dark look follow the system setting, and reduced motion is respected.

## Service protocol

`sonora-service` reads one JSON request per line and writes one response or event per line.

```text
request   {"v":1,"id":"7","method":"transport.seek","params":{"seconds":12.5}}
response  {"v":1,"id":"7","ok":true,"result":{...}}
error     {"v":1,"id":"7","ok":false,"error":{"code":"invalid_value","message":"...","data":{"params":[...]}}}
event     {"v":1,"event":"render.progress","data":{"jobId":3,"revision":12,"completed":1,"total":4}}
```

A session starts with `hello` (protocol negotiation). Methods that change state run in arrival order and can be cancelled while queued.

| Area | Methods |
| --- | --- |
| Project | `project.get`, `project.setScore`, `project.apply`, `project.timing`, `project.generate`, `project.restoreVersion` |
| Files | `project.save`, `project.open`, `project.new`, `score.import`, `score.export` |
| History and recovery | `history.undo`, `history.redo`, `recovery.check`, `recovery.restore`, `recovery.discard` |
| Rendering | `render.start`, `render.cancel`, `render.peaks`, `export.start`, `export.cancel` |
| Playback | `transport.play`, `transport.pause`, `transport.stop`, `transport.seek`, `transport.setLoop`, `transport.setVolume`, `transport.state` |
| Audition | `audition.start`, `audition.update`, `audition.release`, `audition.stop` |
| Control | `hello`, `ping`, `cancel`, `shutdown` |

The full contract, including every event and error code, is documented at the top of `src/Sonora/Service/Methods.hs` and `src/Sonora/Service/Protocol.hs`.

## Score language

A score is a list of directives, optional instrument definitions and tracks. Each track names an instrument (a built-in preset or one defined in the score) and lists notes, rests and chords with exact durations.

```text
title "Synthwave Outrun"
tempo 124
time 4/4

instrument glass:
    oscillator sine
    cutoff 3200
    resonance 1.5
    envelope 0.01 0.3 0.4 0.6

track bass (bass):
    A1 eighth 0.85
    A1 eighth
    rest quarter
    F1 dotted quarter

track pad (pad):
    chord(A3, C4, E4) whole 0.5
    F3 maj half

track lead (glass):
    repeat 2:
        E4 quarter staccato
        G4 eighth
```

| Element | Forms |
| --- | --- |
| Pitch | `C4`, `F#3`, `Bb2` (sharps as `#` or `s`, flats as `b` or `f`) |
| Duration | `doubleWhole`, `whole`, `half`, `quarter`, `eighth`, `sixteenth`, `thirtysecond`, `sixtyfourth`, `dotted <duration>`, or a fraction such as `3/8` |
| Velocity | `ppp` to `fff`, or a number from 0 to 1 |
| Articulation | `normal`, `staccato`, `legato`, `tenuto` |
| Chords | `chord(C4, E4, G4) half`, or named: `C4 maj7 whole` (`maj`, `min`, `dim`, `aug`, `dom7`, `maj7`, `min7`, `halfdim7`, `dim7`, `sus2`, `sus4`) |
| Built-in instruments | `lead`, `bass`, `pad`, `pluck`, `chime`, `piano` |

Comments start with `#` or `//`. Problems are reported with their line and column; while a score has errors, the last valid version keeps playing.

## Building, testing and packaging

### Toolchain

The project is developed and verified on Windows 11 with:

| Tool | Version used | Needed for |
| --- | --- | --- |
| GHC | 9.10.3 | engine, CLI, library |
| Cabal | 3.16 | Haskell builds and tests |
| Go | 1.26 or later | desktop host |
| Node.js | 24 | frontend build and tests |
| Wails CLI | v3.1.0 (`wails3`) | desktop build tasks |
| NSIS | 3.13 (`makensis` on PATH) | installer |

Haskell dependency versions are pinned in `cabal.project.freeze`, Go modules in `desktop/go.sum` and npm packages in `desktop/frontend/package-lock.json`. Rendering, the CLI and the library build on any platform GHC supports; audio playback and the desktop app are Windows only.

### Engine, CLI and library

```bash
cabal build             # library, sonora (CLI) and sonora-service
cabal test              # unit, property and session tests
```

### Desktop application

Run these in `desktop/`:

```bash
wails3 task build       # builds sonora-service, then bin/Sonora.exe
wails3 task test        # Go tests with the race detector, frontend type checks and tests
wails3 task run         # starts the built app
wails3 task package     # bin/Sonora-amd64-installer.exe
```

`wails3 task package` builds the engine and the host, writes `bin/THIRD_PARTY_NOTICES.txt` from what is actually linked (it fails if any licence text is missing), and creates the installer. The installer installs per user by default (`%LOCALAPPDATA%\Programs\Sonora`, no administrator prompt); pass `INSTALL_SCOPE=machine` for all users. It installs the WebView2 runtime if missing and needs no other prerequisites: the engine depends only on Windows system libraries. The uninstaller removes the program, its shortcuts and its WebView2 data, and keeps the logs and recovery folder in `%LOCALAPPDATA%\Sonora`.

### What the tests cover

- **Music and DSP:** MIDI round trips, duration algebra, monoid laws, bounded amplitudes, deterministic generation.
- **Audio:** the realtime mixer matches a reference transport model sample for sample (seek, loop, end of buffer) for arbitrary device period sizes; fades at every cut.
- **Synthesis:** every editable sound parameter changes the output; a released audition note matches the held note up to the release.
- **Mixing and export:** sample-level mix results, solo and mute interactions, stem reuse, export headers for every format, and the exported file equal to what plays.
- **Generation and scores:** exact bar lengths for every key and scale, notes on the grid, and printed scores that parse back to the same song.
- **Session:** request ordering and cancellation, stale render and audition results, project files (round trips, damaged and newer files, failed writes), undo merging, autosave and crash recovery, including a stress test of autosave against discard.
- **Desktop host:** supervisor lifecycle and crash handling, close confirmation, and integration tests against the real engine.

## Command-line interface

```bash
# Render a score to WAV (default 44.1 kHz, 16-bit)
cabal run sonora -- render examples/bach_prelude.sonora -o bach.wav
cabal run sonora -- render examples/synthwave.sonora -o synthwave.wav --sample-rate 48000 --bit-depth 24

# Render and play on the default output device
cabal run sonora -- play examples/synthwave.sonora
cabal run sonora -- play examples/synthwave.sonora --max-seconds 3

# Inspect a score: metadata, tracks, notes and duration
cabal run sonora -- inspect examples/synthwave.sonora

# Generate a score (and optionally render it) from a seed
cabal run sonora -- generate --seed 42 --scale D-Dorian --bars 8 -o dorian.sonora
cabal run sonora -- generate --seed 1337 --scale A-Minor --bars 16 --render ambient.wav

# Synthesize notes directly
cabal run sonora -- synth --preset lead -n "C4 quarter E4 quarter G4 half" -o test.wav
```

`play` exits with a non-zero status and a message if no output device is available or the device disappears during playback. Running `sonora` without a command lists the commands; a command given wrong arguments prints its usage.

## Library

The modules are re-exported from `Sonora`. Music is a value built with sequential (`|:>`) and parallel (`|||`) composition over exact rational durations.

```haskell
import Sonora

melody :: Music Note
melody = singleNote (note c4 quarter) |:> singleNote (note e4 quarter) |:> singleNote (note g4 half)

song :: Music Note
song = melody ||| singleNote (note c2 whole)

main :: IO ()
main = do
    let sig = renderComposition (BPM 120) leadSynth song
    writeWAVFile "output.wav" BitDepth16 defaultConfig (masterLimiter sig)
```

Scales, chords and effects are ordinary functions:

```haskell
scaleNotes (majorScale c4)                       -- [C4, D4, E4, F4, G4, A4, B4]
chordNotes (invertChord 1 (maj7Chord c4))        -- [E4, G4, B4, C5]
chainEffects [chorus 1.5 0.3 0.25, delay 0.25 0.35 0.3, schroederReverb 0.7 0.35]
```

## Repository layout

```text
app/                    sonora CLI
service/                sonora-service entry point
src/Sonora/
    Music/              pitches, intervals, scales, chords, durations, composition
    Signal/             oscillators, envelopes, state-variable filter, effects
    Synth/              voices, instruments, serialisable patches
    DSL/                score parser, syntax tree, evaluator, printer
    Generate/           seeded random numbers, progressions, melodies, score generator
    Project/            project model, commands, compilation, stems and mixing,
                        files and migrations, undo history, autosave and recovery
    Render/             offline song renderer, WAV encoder
    Audio/              mixer, transport model, audition, WASAPI driver, test backend
    Service/            protocol, server, session, method table
test/                   test suites (one module per area)
examples/               example scores
desktop/
    main.go             host entry point, engine supervision, window setup
    engine/             engine process supervisor and protocol client
    frontend/           React interface (TypeScript, Vite)
    build/              icons, installer script, licence notice generator, build tasks
```

## License

Sonora is released under the MIT License. Copyright (c) 2026 Aditya Pandey. The full text is in [LICENSE](LICENSE).

Third-party components included in the desktop application and the engine (Haskell packages, Go modules, npm packages and the MinGW-w64 runtime parts linked by GHC) are listed with their licences in `THIRD_PARTY_NOTICES.txt`, which is generated by `wails3 task package` and installed alongside the application.
