# yank-any: cycle through any argument of previous commands

Bash's `M-.` (`yank-last-arg`) inserts the last argument of the previous
command, and pressing it again walks back through older commands. It can only
ever give you the *last* argument. This feature replaces it with four keys that
reach any word of any previous command, and shows the command being used above
the prompt with the current word highlighted.

The code is in `.bash_yank_any`, which `.bash_profile` sources.

## Keys

| Key   | Action                                   |
|-------|------------------------------------------|
| `M-.` | Go to the previous (older) command       |
| `M->` | Go to the next (newer) command           |
| `M-,` | Go to the previous word (leftwards)      |
| `M-<` | Go to the next word (rightwards)         |

On a US keyboard `>` is Shift-`.` and `<` is Shift-`,`, so `.` moves between
commands, `,` moves between words, and Shift reverses the direction.

Each press replaces the word inserted by the previous press, so you can keep
pressing until the right one appears.

## Behaviour

Given this history, newest last:

```
cp -r src/app build/out
tar czf backup.tgz notes.txt photos
```

| Keys            | Inserted     | Why                                           |
|-----------------|--------------|-----------------------------------------------|
| `M-.`           | `photos`     | Last word of the newest command               |
| `M-.` `M-.`     | `build/out`  | Last word of the command before               |
| `M-.` `M-,`     | `notes.txt`  | One word to the left                          |
| `M-,`           | `notes.txt`  | As a first key it skips the last word         |
| `M-<`           | `tar`        | As a first key it wraps round to the first    |
| `M-.` `M-,` `M-,` `M-.` | `src/app` | The chosen position (word 2) is kept    |

The rules behind that:

- **Commands.** `M-.` moves one command back each time and stops silently at
  the oldest one. `M->` moves forward again and stops at the newest.
- **Words.** `M-,` moves left and wraps from word 0 (the command name) to the
  last word. `M-<` moves right and wraps from the last word to word 0.
- **Position is remembered.** Until you press `M-,` or `M-<` the position is
  "the last word", whatever the length of each command. Once you have chosen a
  position, `M-.` and `M->` keep that word number, or the last word if the
  command is shorter.
- **First press.** `M-,` or `M-<` pressed first act on the newest command as if
  `M-.` had been pressed before them: `M-,` gives the word before the last and
  `M-<` wraps to word 0.
- **Several insertions in one line.** If you type something, or move the
  cursor, the next press starts a new insertion at the cursor and leaves the
  earlier one alone. The command in use carries over: `M-,` and `M-<` take
  another word from the same command, and the first `M-.` or `M->` gives the
  same word of the same command again. Only the next one moves to another
  command.
- **New prompt.** Everything resets when a new prompt is shown.

Words are split the way bash history expansion splits them (`!:0`, `!:1`, …),
so a quoted string is one word and operators such as `|` and `>` are words of
their own. Words are inserted exactly as they were typed, quotes included.

## The preview

On the first press a preview is printed above the prompt: the command in use
with the current word in reverse video, its neighbours in the history dimmed
around it, and a rule above and below. Later presses replace it in place.

```
───────────────────────────────────────────────
cp -r src/app build/out
tar czf backup.tgz [notes.txt] photos
git status
───────────────────────────────────────────────
$ ls notes.txt
```

- Commands are shown as they were typed: original spacing, and real line
  breaks for multi-line commands.
- A line that does not fit is cut and marked with `…`, or with
  `YANK_ANY_PREVIEW_WRAP=1` broken into rows as wide as the terminal (see
  "Alignment and wrapping" below). A word that crosses a row break is
  highlighted on both rows.
- The whole preview takes at most half the screen. The command in use comes
  first: if it is too tall on its own, it is cut to a window of rows around
  the current word, with a dim `…` row where text is left out.
- The neighbours share the rows that are left, the nearest first. Each gets at
  most three rows, and ends in `…` if it is longer.
- The preview stays in the scrollback after the command is run.

Three variables change it. They are read on every key press, so they can be
set in a running shell as well as in a startup file:

| Variable             | Effect                                             |
|----------------------|----------------------------------------------------|
| `YANK_ANY_PREVIEW=0` | No preview at all; the keys still work             |
| `YANK_ANY_CONTEXT=N` | Show N commands either side (default 2, 0 for none) |
| `YANK_ANY_BORDER=0`  | No rule above and below                            |
| `YANK_ANY_PREVIEW_LAZY=0` | Show the preview for a first `M-.` too, even on a command that is probably still on the screen (see below) |
| `YANK_ANY_PREVIEW_ALIGN=right` | Keep the end of the current word in one column (the default); `left` for its start, `none` for no alignment |
| `YANK_ANY_PREVIEW_OFFSET=N` | That column, counted from 1 (default 80); negative to count from the right. With `none`, the column every command starts in |
| `YANK_ANY_PREVIEW_WRAP=1` | Continue on other rows what does not fit, instead of cutting it off |

### Lazy preview

A plain `M-.` usually takes a word from the command just above, which is still
on the screen. So the first `M-.` at a prompt only inserts the word. The preview appears with the next key: `M-.` again, `M->`,
`M-,` or `M-<`. `M-,` and `M-<` as the first key always show it.

Bash cannot see the screen, so "still on the screen" is a guess: the last
command counts as on the screen if it was added to the history by this shell.
In a new shell, where it comes from the history file, the preview is shown
straight away. A command whose output was long, or that was followed by
`clear`, has scrolled away and gets no preview either: press another key.

Set `YANK_ANY_PREVIEW_LAZY=0` to have the preview from the first key every
time.

### Alignment and wrapping

The current word is kept in one column and the commands move instead, so the
highlight does not jump sideways when you change command. Two settings say
where:

- `YANK_ANY_PREVIEW_ALIGN` is which end of the word stays put: `right`, the
  default, for its last character, or `left` for its first.
- `YANK_ANY_PREVIEW_OFFSET` is the column that character is in. Columns are
  counted from 1. A negative number is counted from the right-hand side, -1
  being the last column of the terminal. The default is 80. A column off
  either side becomes the nearest one on the screen.

With `YANK_ANY_PREVIEW_OFFSET=-1`, the ends of the words against the
right-hand side:

```
────────────────────────────────────────────────
                         cp -r src/app build/out
             tar czf backup.tgz notes.txt photos
                            git commit -m [fixup]
────────────────────────────────────────────────
```

- Every command shown is moved sideways so that its word with the same number
  is at the column, or its last word if it has fewer. So `M-.` and `M->` only
  scroll the preview, and `M-,` and `M-<` slide the commands under the
  highlight.
- A multi-line command moves as one block.
- A word that runs over several lines counts as ending where its first line
  does.
- It costs a lookup per word of every command shown, not only the one in use.

With `YANK_ANY_PREVIEW_ALIGN=none` nothing is moved to follow the word: every
command starts in the offset column. The default offset of 80 is meant for
aligned words, so set the offset as well, for example
`YANK_ANY_PREVIEW_OFFSET=1` to start the commands at the left-hand side.

What happens to a line that does not fit is a separate setting,
`YANK_ANY_PREVIEW_WRAP`:

- **0, the default: cut.** Each line of a command is one row. Whatever does
  not fit on either side is cut, and a `…` takes the place of the first or
  last column of the row to show it. The mark is left out where it would cover
  the first or last character of the current word, so text can be cut there
  without one.
- **1: wrap.** The line continues on other rows. An aligned word is still in
  its column: the text before it that does not fit goes on the rows above, and
  the text after it on the rows below, which start at the left-hand side. So
  the highlight keeps its column but not its row, and the preview's height
  changes with the word. Without alignment, every row starts in the offset
  column.

With `YANK_ANY_PREVIEW_WRAP=1` and the end of the word in the last of 40
columns:

```
             echo word01 word02 word03 w
ord04 word05 word06 word07 word08 [word09]
 word10 word11 word12
```

## Turning it off

`__yank_any_disable` restores the default bindings for the current shell:
`yank-last-arg` on `M-.`, `end-of-history` on `M->`, `beginning-of-history` on
`M-<`, and nothing on `M-,`.

While it is on, `end-of-history` and `beginning-of-history` have no key.

## Requirements

- Bash 4.1 or later. On an older bash the file does nothing and the default
  keys stay as they are.
- Tested on every release from 4.1 to 5.3, and on 3.2 and 4.0 for doing
  nothing, with `tests/yank_any_versions.sh`.
- Emacs editing mode.
- A single-row prompt and a terminal that understands the usual ANSI escape
  sequences (cursor up, clear to end of screen, reverse video).

## How it works

The keys are bound with `bind -x` to shell functions, which edit
`READLINE_LINE` and `READLINE_POINT`.

| Function                      | Role                                                         |
|-------------------------------|--------------------------------------------------------------|
| `__yank_any_command_cycle`     | `M-.` and `M->`: choose the command                          |
| `__yank_any_argument_cycle*`   | `M-,` and `M-<`: choose the word                             |
| `__yank_any_insert`            | Look the word up, show the command, replace the text in the line |
| `__yank_any_word`              | Runs in a subshell: find the word, where it sits in the command, and the neighbouring commands |
| `__yank_any_nth`               | Fetch one word by number                                     |
| `__yank_any_show`              | Draw the preview above the prompt                            |
| `__yank_any_rows`              | Break a command into rows that fit the terminal              |

State lives in `__YANK_ANY_*` variables and is reset by a list of assignments
appended to `PROMPT_COMMAND`.

Some of the code is there because of things that are easy to get wrong:

- **`history -p` deletes history inside a key binding.** Bash assumes the
  newest history entry is the `history -p` command itself and removes it before
  expanding. In a `bind -x` function that entry is your last real command, so
  each call would both lose an entry and look one command too far back. The
  lookups therefore run in a command substitution, where the damage cannot
  reach the real shell. There, after `history -s` has added an entry,
  `history -p` stops deleting. From bash 4.3 that `history -s` deletes nothing
  itself; before 4.3 it deletes the newest entry too. So `__yank_any_word`
  first reads a spare entry from a here-string for it to delete, then checks
  whether the spare is still there to know how many entries to skip.
  `HISTCONTROL` and `HISTIGNORE` are unset in that subshell so the entries are
  always added. All of this is observed behaviour, tested on each version, not
  documented behaviour.
- **`READLINE_POINT` counts bytes before bash 5.0** and characters from 5.0.
  The code works in characters and converts on the way in and out on old
  versions.
- **Word 36 is special.** Readline stores the designator `$` (last word) as its
  character code, 36, so `!:36` returns the last word instead of word 36.
  `__yank_any_nth` gets word 36 from the range `35-37` instead.
- **Finding the word in the command.** The display needs the position of the
  word in the original text. Each word appears verbatim and in order, with only
  whitespace between words, so the code searches for each word starting where
  the previous one ended. Repeated words are therefore found correctly.
- **Knowing how many rows were printed.** To replace the display, the next
  press moves the cursor up by the number of rows shown and clears to the end
  of the screen. The code breaks rows itself so that the terminal never wraps
  and the count is exact. A row may fill the last column: terminals only wrap
  when another character is written after it, and what follows is a newline. Bash cannot measure the width of a character, so
  anything that is not ASCII is counted as two columns: such rows may break
  earlier than necessary, never later.
- **The reset is inline in `PROMPT_COMMAND`, not a function.** `PROMPT_COMMAND`
  is exported, and a child shell that does not read its profile would
  otherwise run a function it does not have at every prompt.
- **A new insertion is detected by the cursor having moved** since the last
  press. Typing a character and deleting it again puts the cursor back, so the
  next press continues the old insertion.

## Tests

`tests/yank_any_test.py` starts an interactive bash on a pseudo-terminal, types
keys into it, and checks the line being edited and a rendering of the screen.
It needs only Python 3 and takes about a minute:

```
python3 tests/yank_any_test.py
YANK_ANY_BASH=/path/to/other/bash python3 tests/yank_any_test.py
tests/yank_any_versions.sh        # every bash from 3.2 to 5.3, in containers
```

The last one runs the versions in parallel, each in a container made from the
official `bash` image, using Apple's `container`, Docker or Podman. It takes
about a minute and a half once the images are downloaded.

One group of tests runs with the history settings and shell options that
`.bash_profile` really sets, which it reads from that file, and with a prompt
that runs commands. Each shell under test gets an empty environment, a
temporary `HOME` and a `HISTFILE` inside it, so the tests cannot touch your
own history; one test checks exactly that.

The tests are end-to-end on purpose. The history deletion described above only
happens when a key is pressed in an interactive shell, so calling the functions
from a script would not have caught it. After every case the test also checks
that the commands that were run are still in the history.

## Known limits

- Narrowing the terminal between two presses relies on the terminal rewrapping
  the rows already shown. In a terminal that truncates them instead, the next
  press can erase a row or two of earlier output.
- A row that fills the last column relies on the terminal putting off the
  wrap until the next character, as xterm, iTerm2, Terminal.app, kitty and
  tmux do. In a terminal that wraps at once, such rows would leave a blank row
  behind and the next press would erase one row too few.
- On bash 4.1 to 4.3, if the line being typed comes to fill the terminal's
  width exactly, bash leaves a copy of it behind on the next press. Bash 4.4
  and later clear it.
- With wrapping and alignment together, a line with characters that are not
  ASCII before the word can put the word a few columns off: they are counted
  as two columns when rows are broken.
- Tabs and other control characters inside a command are shown as spaces.
- Each lookup forks once per word of the command, and once per neighbouring
  command shown: about 26 ms for a 61-word command, unnoticeable for ordinary
  ones.
- The display left in the scrollback is not removed when the command runs;
  bash offers no hook between Enter and execution that could do it cleanly.
