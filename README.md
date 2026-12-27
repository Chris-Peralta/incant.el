# incant.el

Hears [phony.el](https://github.com/ErikPrantare/phony.el) commands in
Emacs through [Incant](https://github.com/Chris-Peralta/incant), a speech
engine in Go. It has no commands of its own: install it alone to say
your own `phony-defun` commands, or with a command set such as
[Tome](https://github.com/Chris-Peralta/tome.el), which brings it.

Status: prototype. Runs on Linux and macOS (macOS not yet tried on a real Mac), not Windows.

## How it works

incant.el builds from phony's rules the grammar it sends Incant, which
is the only parser. On Linux and macOS it runs `incant connect`, a relay
to Incant's daemon, which starts the daemon if none runs; it speaks
JSON-RPC framed as LSP's with Emacs's own `jsonrpc.el`. Incant sends
each phrase's commands; incant.el runs each as an Emacs command,
`incant-voice-command`, and tells Incant when they have run or been
refused. Words typed rather than said, as `M-x incant-run-command`
takes them, go to a second `incant stdio -parse-only`, which loads no
model. A user's own phony command is parsed by phony: Incant names the
rule and its words, and phony parses those words against that rule
alone. It runs through `phony-evaluate-as-event` and your
`phony-ast-evaluation-function`, as with any phony engine.

## Commands

- `incant-on`: start listening (awake). `incant-off`: disconnect from
  Incant, which closes the microphone.
- `incant-sleep` / `incant-wake`, or say the sleep words and the wake
  phrase. Incant hears both itself, so they work whatever Emacs is
  doing.
- `incant-mute`, `incant-unmute` and `incant-toggle-mute` close and open
  the microphone.
- Push to talk: bind `incant-hold` and `incant-release` to keys.
  `incant-listen-always` goes back to always hearing.
- `incant-select-microphone` picks the microphone; `incant-check-microphone`
  measures it.
- `incant-run-command`: type a command instead of speaking it.
- `incant-heard`: each phrase heard and how it went.
- `incant-record-session`: record audio and events of a session.
- `incant-spoken-forms` and `incant-wake-phrase` rename words.
- `incant-optional-separator` set to `t` to make "then" and "over" completely optional
  It costs accuracy: about 1 in 300 commands across a grammar can be misheard, up to 1 in 50 for specific parts.
- `incant-explain-rejections` names, for speech that was no command, the
  command it came closest to.

Add your own commands with `phony-defun`:

```elisp
(phony-define-dictionary my-greeting
  '(("morning" . "Good morning") ("evening" . "Good evening")))
(phony-defun my-salute ("salute" my-greeting) :interactive t
  (insert my-greeting))
```

While `incant-mode` is on, incant.el is phony's recognition engine, and
your rules are heard. Rules may use anything phony's Talon export can. A
rule of yours that takes a command set's words runs instead of it, with
a warning naming both. `(setopt incant-phony-engine nil)` before
`incant-mode` turns on leaves phony to Talon.

## Installing

phony (4.2.0 or later), which it needs, comes from
[MELPA](https://melpa.org/#/getting-started), so add it to your archives
and run `M-x package-refresh-contents` first. Then:

```elisp
(use-package incant :vc (:url "https://github.com/Chris-Peralta/incant.el" :rev :newest))
```

`:rev :newest` installs incant.el's latest commit, which pins an Incant
release that is published, rather than the last commit that changed its
version.

`M-x incant-install-helper` downloads the Incant release incant.el pins
(`incant-helper-version`) for your platform (Linux x86_64, macOS Apple
Silicon or Intel). It checks that the release's `SHA256SUMS` is signed
with Incant's release key, which incant.el carries
(`incant-release-key`), and names that release, checks the archive
against it, and unpacks it into `~/.emacs.d/incant/`. Then
`incant-setup-models` shows the URLs of the models it will download
from the release of your incant.el's version, the one that hears the wake phrase
while asleep among them, and once you agree runs `incant model add`,
which downloads them into Incant's data directory, each checked against
the release's `checksum.txt`, and `incant allow`, which approves this
Emacs. It needs `curl`, `tar` and `ssh-keygen`, which Linux and macOS
have. To run another Incant, such as a build of its source, set
`incant-program`.

If `M-x incant-install-helper` throws errors:
- Build Incant from source by
following [Incant's instructions](https://github.com/Chris-Peralta/incant#building-from-source).
- Then set `incant-program` to the `incant` you installed and run `M-x
incant-setup-models`. 
- Errors reported on: Guix

To change the model, run `incant model set NAME` in a shell (`incant
model search` lists them): it swaps a running daemon's model with
Emacs connected. A model or mode flag in `incant-args` (`-mode`,
`-model`, `-dictation-model`, `-wake-model`) overrides `incant model set`, and takes
effect only once no other client is connected to the daemon.

### Example config

`examples/init.el` is a config to start from: it installs incant.el
and its dependencies, binds keys to start, stop and mute listening, and
adds two phony commands, "visit notes" and "save file". After `M-x
incant-install-helper`, `C-c v o` starts listening. `C-c v t` types a
command instead, to try one without a microphone.

If you already use phony, keep your rules as they are: `incant-mode`
hears every `phony-defun` rule, including ones defined before incant.el
loaded. It takes over `phony-recognition-engine` (for example from
`talon`) and gives it back when turned off. To keep Talon as phony's
engine, set `incant-phony-engine` to nil. incant.el needs phony 4.2.0
or later and refuses to load with an older one.

### A command set

incant.el hears your own phony rules, and a command set's words when
you name one, such as [Tome](https://github.com/Chris-Peralta/tome.el):

```elisp
(setopt incant-command-set 'tome)
```

`doc/command-set.md` says how to write one.

### Run commands well with leyline

[leyline](https://github.com/Chris-Peralta/leyline.el) runs each voice
command the way a typed command runs (its README's
[Why use this](https://github.com/Chris-Peralta/leyline.el#why-use-this)
says what that fixes). For phony rules:

```elisp
(use-package leyline :vc (:url "https://github.com/Chris-Peralta/leyline.el" :rev :newest))

;; Each voice command is one undo step in every buffer it changed, and
;; Incant hears it ran only once any prompt it opened is answered.
(setopt incant-run-function #'leyline-run)

;; "scratch that" undoes the last voice command everywhere, puts point
;; back, and refuses if you typed since.  Without leyline, `undo' undoes
;; it in the current buffer only.
(phony-defun my-scratch-that ("scratch that") :interactive t
  (leyline-undo))
```

Tome's README has Tome's lines.

### macOS

On macOS the daemon is Incant.app, which holds the microphone
permission itself. With `incant-transport` set to `stdio`, each Emacs
runs `incant stdio` of its own instead, and macOS gives the microphone
to the app that started Emacs, not to `incant`. That app needs
`NSMicrophoneUsageDescription` in its Info.plist, or macOS kills
`incant` without asking; `incant-on` checks this first. Many Emacs
builds lack it, so `stdio` is not recommended on macOS.

| Emacs, with `stdio` | Works? |
|---|---|
| emacs-plus | yes, as shipped |
| GNU Emacs.app | only after adding the key and re-signing (`codesign --force --sign -`), outside `/Applications` |
| `emacs -nw` in a terminal | yes, but the terminal holds the permission, so every program run from it can record |
| Emacs daemon started by launchd | no: start it from a terminal |

While Emacs reads a password, incant.el tells Incant, which keeps what
it hears out of its log and recordings. A password prompt in `term` or
`vterm` looks like any other text to Emacs, so it is not covered.

## Building and testing

```sh
tools/check.sh    # its own tests, then its compatibility with Incant
tools/ert.sh      # its own ERT suite, on a fixture command set; starts no Incant
tools/compat.sh   # every test through the Incant it pins; -record rewrites test/parses.eld
```

`tools/incant-bin.sh` prints the Incant the tests run: the pinned
release, installed into `.deps/` by incant.el's own installer, or with
`INCANT_SOURCE` set, a build of the Incant checkout there. CI runs the
compatibility job against Incant's main branch each day, reporting
only, so a break is seen before the pin moves.

A command set's tests may replay parses the same way:
`(incant-ert-use FILE)` in its test helper (`incant-ert.el`).

## Dependencies

- [Emacs](https://www.gnu.org/software/emacs/) 30+.
- [phony.el](https://github.com/ErikPrantare/phony.el) 4.2.0 or later,
  the first release with recognition engines. `tools/deps.sh` fetches it
  at a pinned commit for the tests.
- [Incant](https://github.com/Chris-Peralta/incant), at the release
  `incant-helper-version` names.

## License

AGPL-3.0-or-later (`LICENSE`), as phony.el requires.
