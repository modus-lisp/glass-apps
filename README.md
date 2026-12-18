# glass-apps

Other people's programs as windows on glass. Each program gets one ASDF system here, with the glue that connects it to glass. The program itself is not in this repo and is not changed. Each system loads it as published and depends on it like any other library.

Our own apps keep their glass code in their own repos (chirp, spool, loom). Glass on a different backend is a `glass-X` repo (glass-sdl, glass-webrtc, glass-mcclim). This repo is for the rest.

## Lem

[Lem](https://github.com/lem-project/lem), the Common Lisp editor, runs unmodified as the desk's **Editor** window.

| system | what it is |
|---|---|
| `glass-apps/lem-grid` | Lem's frontend protocol (`lem-if`) drawn into a character grid. It has no glass dependency, so it runs headless. |
| `glass-apps/lem` | The Editor window. Each tick it copies the rows Lem changed into a glass-term terminal, and it turns the desk's keys into Lem keys. |

Lem normally runs its command loop on a thread of its own. It does that here where threads share a heap: SBCL, and Modus on bare metal (the T420 desk). Hosted Modus threads share nothing, so there Lem runs as a coroutine of the window's thread (`lem/main-thread.lisp`). Lem's `receive-event` is redefined at load time so that it yields when its queue is empty, instead of waiting.

Only `lem/core` is loaded, not Lem's `lem` application system, which needs deploy, ncurses and a webview. As a result Lem's extensions are absent too. That includes lisp-mode, which needs micros (its swank).

**Where Lem comes from.** `sources.lock` names what this repo needs that a workspace has no checkout of. Lem and lem-mailbox are git sources from lem-project, at the commits it gives (Lem `26ba3a8`). Everything else Lem needs is listed by name as a Quicklisp release. kiln reads the file when it builds an image: it fetches the git sources at their commits, and it has Quicklisp install the listed releases that are not installed yet. A checkout of Lem beside this repo in the workspace takes the place of the git source. To build a desk with the Editor:

```
kiln t420 --x64 --peas --with=glass-apps/lem ...
```

## Tests

`bin/test` runs `test/suite.lisp`. The suite starts Lem on a 60 x 12 grid, types, splits the window with C-x 3, runs M-x describe-bindings, and checks the grid after each step. On a Lisp with Quicklisp, missing dependencies are installed first.

The Lem tests are reported as skipped in two cases:
- no `lem.asd` is on the source registry, so a workspace without Lem passes;
- Lem itself does not compile on the Lisp. Upstream Lem calls `sb-debug:map-backtrace`, which an SBCL from 2022 lacks.

On Modus the suite runs in full. Modus is the Lisp the desk runs on.

## License

MIT
