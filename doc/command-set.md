# Writing a command set

A command set is the words incant.el hears and what they do. incant.el
names none: the user names one with

```elisp
(setopt incant-command-set 'my-commands)
```

and when `incant-mode` turns on, incant.el requires the feature
`my-commands` and reads the variable `my-commands-command-set`, a plist
this page describes. Setting `incant-command-set` while `incant-mode` is
on stops the old command set and starts the new one; nil leaves the
user's own phony rules alone. `test/incant-fixture.el` is a small
complete example.

## The plist

| Key | Required | What it is |
|---|---|---|
| `:contract` | yes | `1`, the shape this page describes. incant.el refuses a contract it does not know. |
| `:vocabulary` | yes | The words: a plist, or a function giving one (below). |
| `:run` | yes | A function of a command and DONE (below). |
| `:start` | no | Called with the services (below) when the command set starts. |
| `:stop` | no | Called with no arguments when it stops. |
| `:slots` | no | An alist of (SLOT . FUNCTION): the slot SLOT, a string, holds the words FUNCTION returns, called in the selected window's buffer before each command is parsed and after each command. |
| `:slot-candidates` | no | A function giving a list of alists of (SLOT . WORDS): fills of the slots to build grammars for ahead of time, so that switching to one is instant. |
| `:vocabulary-function` | no | A function giving the vocabulary to hear in the current buffer, or nil for `awake`. |
| `:mixed-vocabularies` | no | An alist of (VOCABULARY . MIXED): the vocabulary mixed speech uses in place of VOCABULARY. |
| `:chain-snapshot` | no | A function of a chain's commands giving what to keep of the screen as it was when the chain was heard. Each command of the chain gets it as `:chain-snapshot`. Its markers are released when the chain ends. |
| `:screen-snapshot` | no | A function giving what to keep of the screen when the first phrase of an utterance runs, which later phrases get as `:screen-snapshot`. Its markers are released when the utterance is done. |
| `:record` | no | A function of a directory, called in the buffer being recorded when `incant-record-session` starts, to write files of its own there. |
| `:provider-check` | no | An alist of (INTERFACE . PREDICATE): a user's provider of the phony interface INTERFACE whose value fails PREDICATE is refused with a warning. |
| `:stdlib-module` | no | The phony module holding the command set's providers of phony-stdlib's interfaces. |
| `:completion-table` | no | A function giving the completion table `incant-run-command` reads with. |

## The vocabulary

A plist of:

- `:module`, the phony module of the command set's rules, and `:prefix`,
  the string each rule's name starts with.
- `:rules`: an alist of (RULE . MEANINGS), oldest first, one entry for
  each phony rule the command set defined. MEANINGS is a plist of:
  `:field NAME` (the binding fills the command's field NAME),
  `:action t` (a slot whose word names the action), `:command NAME`
  (names the command: NAME, or the word when `""`), `:target SLOT` (a
  target, taking the words of SLOT, or none when `""`), `:role ROLE`
  (what the command set's reader takes it for), `:literal WORDS` (a
  renamable literal), `:copy-of SLOT`, `:plain WORDS` (a template's
  plain words), `:provider RULE` and `:provider-of RULE` (an interface
  and its default provider), and `:module MODULE` for a rule outside
  the command set's module.
- `:version`, `:parts` (the vocabulary parts, each a pseudo-mode
  `PREFIXvocabulary-PART` that a template's `:interactive` names),
  `:mixes` (vocabularies built from parts, the first part's rules
  winning), `:text` (`(:command C :field F)`, what free words mean),
  `:drop`, `:sleep`, `:chain` (`:separator`, `:ender`, `:vocabularies`
  chained and `:ends`, the literals that end a chain), `:wake`
  (`:phrase` and `:candidates`), and `:letters`, `:ordinals` and
  `:numbers`, the base's words as the command set says them.

Rules are plain phony. The chain's separator and ender are commands
`PREFIXchain/separator` and `PREFIXchain/ender` under the pseudo-mode
`PREFIXchain`. `<text>` is phony's `phony--builtin-phrase`, the one
private phony name a command set uses. incant.el exports the grammar it
sends Incant from these definitions.

## The command

`:run` is called as a real command when Emacs waits for one, and
otherwise at once, as when a voice command answers an open prompt, with
a plist:

```elisp
(:action "chuck" :count 3
 :captures (("target" "target" . BINDINGS) ("count" "number" . 3))
 :meanings MEANINGS
 :chain-snapshot SNAPSHOT :screen-snapshot SNAPSHOT)
```

- `:action NAME` or `:command NAME` first: what the words name.
- Each field as a keyword and its capture's value.
- `:captures`: each capture at the command's own level as (NAME REF .
  VALUE). A rule's VALUE is its bindings, each (REF . VALUE), and
  ("{LITERAL}" . LITERAL) for a literal. A base list's value is the
  base's: a letter's character as a string, a number's or ordinal's
  integer. A user provider's value is `(:provided . VALUE)`.
- `:meanings`: the meanings Incant gave the command.
- `:chain-snapshot` and `:screen-snapshot`, when the command set gives
  those functions.

## DONE

`:run` calls DONE with nil once the command has run, or with the error
that refused it, `(SYMBOL . DATA)` as `condition-case` binds it, after
any prompt or call it queued. It may instead
signal an error at once. incant.el answers Incant, and runs a
chain's next command, once DONE was called and `incant-run-function`'s
own callback too. `:run` may return the command that ran, which the
*incant heard* buffer describes and, when it is interactive, `repeat`
runs; or `ignored`. Each rule and template should evaluate to its
bindings, so a user's rule that says one of the command set's targets
gets the value Incant's parse gives.

A keyboard macro records the event incant.el queued for a voice
command; a command set that wants a macro to play its commands without
the engine records its own events in their place.

## Services

`:start` gets a plist of incant.el's functions; keep each and put back
your defaults in `:stop`:

| Key | What it does |
|---|---|
| `:set-state` | Sets the state, `awake` or `asleep`. |
| `:set-speech-mode` | Sets the speech mode, `command`, `dictation` or `mixed`. |
| `:state`, `:speech-mode` | Return them. |
| `:dictation-available` | Whether Incant can take dictation. |
| `:say` | Runs words as if said. |
| `:sayings` | How to say an action or command, after the user's spoken forms. |
| `:spoken` | How a word list's entry is said, after the user's spoken forms. |
| `:base` | An alist from `letters`, `numbers` and `ordinals` to (WORD . VALUE) entries, as the user renamed them. |
| `:words-changed` | Fills the slots again and sends what changed. |
| `:show-history` | Shows the *incant heard* buffer. |
| `:speech-mode-change` | A hook, run when the speech mode changes. |

## Naming

A command set's rules start with its `:prefix`; templates are named
`PREFIXPART/WORDS`, literals `PREFIXliteral/WORDS`. incant.el reserves
the names `<text>`, `<word>`, the base's names and the command id
`drop`.
