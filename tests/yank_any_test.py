#!/usr/bin/env python3
"""End-to-end tests for yank-any (.bash_yank_any).

Each test starts an interactive bash on a pseudo-terminal, types into it and
checks what a terminal would show. This is deliberate: the bugs worth catching
only exist when a key is pressed in an interactive shell (see docs/yank-any.md).

Run with:  python3 tests/yank_any_test.py
To test another bash:  YANK_ANY_BASH=/path/to/bash python3 tests/yank_any_test.py

Nothing here can reach your own history: each bash gets an environment with
nothing in it but a temporary HOME, and a HISTFILE inside that directory.
"""

import codecs
import fcntl
import os
import pty
import re
import select
import shutil
import signal
import struct
import subprocess
import tempfile
import termios
import time
import unittest

REPO = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..")
SCRIPT = os.path.join(REPO, ".bash_yank_any")
BASH = os.environ.get("YANK_ANY_BASH") or shutil.which("bash")
BASH_VERSION = tuple(
    int(part)
    for part in subprocess.run(
        [BASH, "-c", 'echo "${BASH_VERSINFO[0]} ${BASH_VERSINFO[1]}"'],
        capture_output=True,
        text=True,
        check=True,
    ).stdout.split()
)
PROMPT = "P> "
PROFILE_PROMPT = "]$ "  # how the prompt ends when run(profile=True)
# The command in use, wrapped, alone, and from the first key on.
PLAIN = (
    "YANK_ANY_CONTEXT=0\nYANK_ANY_BORDER=0\nYANK_ANY_PREVIEW_ALIGN=none\nYANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=1\n"
    "YANK_ANY_PREVIEW_LAZY=0\n"
)
RULE = "‹" + "─" * 80 + "›"  # the border at 80 columns


def profile_settings():
    """The history and shell options that .bash_profile really sets.

    They are read from the file so that the tests follow it. HISTFILE is not
    among them; run() sets it afterwards, to a temporary file.
    """
    wanted = re.compile(r"(shopt -s \w+|export (HIST\w*|PROMPT_COMMAND)=.*)\n")
    with open(os.path.join(REPO, ".bash_profile")) as handle:
        lines = [line for line in handle if wanted.fullmatch(line)]
    assert lines and not any("HISTFILE=" in line for line in lines), lines
    return "".join(lines)

PREV = "\x1b."  # M-.  previous command
NEXT = "\x1b>"  # M->  next command
LEFT = "\x1b,"  # M-,  previous word
RIGHT = "\x1b<"  # M-<  next word

# Three commands that most tests start from.
HISTORY = ["echo a1 a2 a3", "echo b1 b2", 'echo "c 1" c2 c3 c4']


class Resize:
    """A step that changes the width of the terminal."""

    def __init__(self, cols):
        self.cols = cols


class Screen:
    """Just enough of a terminal to see what bash and yank-any draw.

    Text in reverse video is wrapped in « and », dim text in ‹ and ›. An escape
    sequence it does not
    know raises, so that a test cannot pass by ignoring output.
    """

    def __init__(self, cols, lines):
        self.cols, self.lines = cols, lines
        self.rows = [[]]
        self.row = self.col = self.bottom = 0
        self.style = ""  # "", "reverse" or "dim"

    def _top(self):
        return max(0, self.bottom - self.lines + 1)

    def _down(self):
        self.row += 1
        while len(self.rows) <= self.row:
            self.rows.append([])
        self.bottom = max(self.bottom, self.row)

    def _put(self, char):
        if self.col >= self.cols:  # the wrap is delayed until the next character
            self._down()
            self.col = 0
        row = self.rows[self.row]
        while len(row) <= self.col:
            row.append((" ", False))
        row[self.col] = (char, self.style)
        self.col += 1

    def _escape(self, arg, command):
        count = int(arg) if arg.isdigit() else 1
        if command == "A":
            self.row = max(self._top(), self.row - count)
        elif command == "C":
            self.col = min(self.cols - 1, self.col + count)
        elif command == "D":
            self.col = max(0, self.col - count)
        elif command == "H" and arg == "":
            self.row, self.col = self._top(), 0
        elif command == "K" and arg in ("", "0"):
            del self.rows[self.row][self.col :]
        elif command == "J" and arg in ("", "0"):
            del self.rows[self.row][self.col :]
            for row in self.rows[self.row + 1 :]:
                row.clear()
        elif command == "J" and arg in ("2", "3"):
            for row in self.rows[self._top() :]:
                row.clear()
        elif command == "m" and arg in ("", "0", "2", "7"):
            self.style = {"7": "reverse", "2": "dim"}.get(arg, "")
        elif command in "hl" and arg.startswith("?"):
            pass  # modes such as bracketed paste
        else:
            raise ValueError(f"unknown escape sequence: ESC [ {arg} {command}")

    def feed(self, data):
        position = 0
        while position < len(data):
            char = data[position]
            if char == "\x1b":
                match = re.match(r"\x1b\[([?\d;]*)([A-Za-z])", data[position:])
                if not match:
                    raise ValueError(f"unknown escape: {data[position:position + 8]!r}")
                self._escape(*match.groups())
                position += len(match.group(0))
                continue
            if char == "\r":
                self.col = 0
            elif char == "\n":
                self._down()
            elif char == "\b":
                self.col = max(0, self.col - 1)
            elif char != "\a":
                self._put(char)
            position += 1

    def text(self):
        """The rows from the top of the scrollback, without trailing spaces."""
        result = []
        for row in self.rows:
            line, on = "", ""
            marks = {"reverse": "«»", "dim": "‹›"}
            for char, style in row + [("", "")]:
                if style != on:
                    line += (marks[on][1] if on else "") + (marks[style][0] if style else "")
                    on = style
                line += char
            result.append(line.rstrip())
        while result and result[-1] == "":
            result.pop()
        return result


def run(steps, cols=80, lines=24, histcontrol="ignoreboth", histignore="", profile=False, settings="", saved=()):
    """Type the steps into a fresh bash; return (screen rows, history listing).

    A string ending in Enter or Ctrl-C is waited for until the next prompt.
    Any other string is keys: it is waited for until the output goes quiet.
    The screen is captured after the last step; the history after that.

    With profile=True the shell has the settings from .bash_profile, another
    hook in PROMPT_COMMAND, and a prompt that runs commands, like the real one.
    settings is shell code that sets the YANK_ANY_* variables. saved is the
    commands that are in the history file when the shell starts.
    """
    prompt = PROFILE_PROMPT if profile else PROMPT
    with tempfile.TemporaryDirectory() as tmp:
        rcfile = os.path.join(tmp, "rc")
        with open(os.path.join(tmp, "history"), "w") as handle:
            handle.write("".join(line + "\n" for line in saved))
        with open(rcfile, "w") as handle:
            if profile:
                handle.write(
                    profile_settings()
                    + "__hook() { :; }\n"
                    + "PROMPT_COMMAND+=';__hook'\n"
                    + """PS1='$(echo "(venv)")[\\u@\\h \\W$(echo " (master)")]$ '\n"""
                )
            else:
                handle.write(
                    f"PS1='{PROMPT}'\n"
                    f"HISTCONTROL='{histcontrol}'\n"
                    f"HISTIGNORE='{histignore}'\n"
                    "unset HISTTIMEFORMAT\n"
                    "PROMPT_COMMAND='history -a'\n"
                )
            handle.write(f"HISTFILE='{tmp}/history'\n{settings}source '{SCRIPT}'\n")
        env = {
            "TERM": "xterm-256color",
            "LC_ALL": "en_US.UTF-8",
            "PATH": os.environ["PATH"],
            "HOME": tmp,
        }
        pid, master = pty.fork()
        if pid == 0:
            os.chdir(tmp)
            os.execve(BASH, [BASH, "--noprofile", "--rcfile", rcfile, "-i"], env)
        output = ""
        decoder = codecs.getincrementaldecoder("utf-8")()  # a read may end inside a character
        try:
            fcntl.ioctl(master, termios.TIOCSWINSZ, struct.pack("HHHH", lines, cols, 0, 0))

            def read(until_prompt):
                nonlocal output
                start = len(output)
                deadline = time.time() + 10
                while time.time() < deadline:
                    quiet = 0.03 if until_prompt else 0.25
                    if select.select([master], [], [], quiet)[0]:
                        output += decoder.decode(os.read(master, 65536))
                    elif not until_prompt:
                        return
                    elif len(output) > start and output.endswith(prompt):
                        return
                raise TimeoutError(f"bash did not settle; output so far: {output!r}")

            read(until_prompt=True)
            for step in steps:
                if isinstance(step, Resize):
                    cols = step.cols
                    fcntl.ioctl(master, termios.TIOCSWINSZ, struct.pack("HHHH", lines, cols, 0, 0))
                    os.kill(pid, signal.SIGWINCH)
                    read(until_prompt=False)
                    continue
                os.write(master, step.encode())
                read(until_prompt=step.endswith(("\r", "\x03")))
            snapshot = len(output)
            # Ctrl-E Ctrl-U empties the line; `fc` lists whatever HISTIGNORE says.
            os.write(master, b"\x05\x15 fc -ln 1\r")
            read(until_prompt=True)
            history = output[snapshot:].replace("\r", "")
        finally:
            os.close(master)
            os.kill(pid, signal.SIGKILL)
            os.waitpid(pid, 0)
    screen = Screen(cols, lines)
    screen.feed(output[:snapshot])
    return screen.text(), history


def wrapped(text, cols):
    """The rows a terminal that wide breaks the text into."""
    return [text[start : start + cols].rstrip() for start in range(0, len(text), cols)]


def commands(*lines):
    return [line + "\r" for line in lines]


class YankAnyTest(unittest.TestCase):
    maxDiff = None
    supported = True  # these tests are for a bash that yank-any supports
    settings = ""  # the YANK_ANY_* settings, unless a test gives its own

    @classmethod
    def setUpClass(cls):
        if (BASH_VERSION >= (4, 1)) != cls.supported:
            raise unittest.SkipTest(f"not for bash {BASH_VERSION[0]}.{BASH_VERSION[1]}")

    def check_line(self, steps, expected, **options):
        """The line being edited (the last row) is the prompt plus expected."""
        options.setdefault("settings", self.settings)
        screen, history = run(steps, **options)
        if options.get("profile"):
            self.assertTrue(screen[-1].startswith("(venv)["), screen[-1])
            self.assertTrue(screen[-1].endswith(" (master)]$ " + expected), screen[-1])
        else:
            self.assertEqual(screen[-1], PROMPT + expected, "\n".join(screen))
        self.assertNotIn("bash:", "\n".join(screen))
        self.check_history(steps, history)

    def check_screen(self, steps, expected, **options):
        """The last rows of the screen are exactly the expected ones."""
        options.setdefault("settings", self.settings)
        screen, history = run(steps, **options)
        self.assertEqual(screen[-len(expected) :], expected, "\n".join(screen))
        self.check_history(steps, history)

    def check_history(self, steps, history):
        """Every command that was run is still in the history, and nothing of ours."""
        for step in steps:
            if isinstance(step, str) and step.endswith("\r") and "\x1b" not in step:
                if step.strip():
                    self.assertIn(step.strip(), history)
        self.assertNotIn("__yank_any", history)


class Insertion(YankAnyTest):
    """Which word ends up in the line."""

    START = commands(*HISTORY)

    CASES = {
        # previous and next command
        "M-. gives the last word": (["echo X:" + PREV], "echo X:c4"),
        "M-. twice": (["echo X:" + PREV * 2], "echo X:b2"),
        "M-. three times": (["echo X:" + PREV * 3], "echo X:a3"),
        "M-. stops at the oldest command": (["echo X:" + PREV * 9], "echo X:a3"),
        "M-> goes forward again": (["echo X:" + PREV * 3 + NEXT], "echo X:b2"),
        "M-> stops at the newest command": (["echo X:" + PREV + NEXT], "echo X:c4"),
        "M-> alone does nothing": (["echo X:" + NEXT], "echo X:"),
        # previous word
        "M-, moves left": (["echo X:" + PREV + LEFT], "echo X:c3"),
        "M-, reaches a quoted word": (["echo X:" + PREV + LEFT * 3], 'echo X:"c 1"'),
        "M-, reaches the command name": (["echo X:" + PREV + LEFT * 4], "echo X:echo"),
        "M-, wraps to the last word": (["echo X:" + PREV + LEFT * 5], "echo X:c4"),
        "M-, first skips the last word": (["echo X:" + LEFT], "echo X:c3"),
        "M-, twice first": (["echo X:" + LEFT * 2], "echo X:c2"),
        # next word
        "M-< first wraps to the command name": (["echo X:" + RIGHT], "echo X:echo"),
        "M-< twice first": (["echo X:" + RIGHT * 2], 'echo X:"c 1"'),
        "M-< undoes M-,": (["echo X:" + PREV + LEFT * 2 + RIGHT], "echo X:c3"),
        "M-< wraps from the last word": (["echo X:" + PREV + RIGHT], "echo X:echo"),
        "M-< on an older command": (["echo X:" + PREV * 2 + RIGHT * 3], "echo X:b2"),
        # the chosen position is remembered across commands
        "position is kept and clamped": (["echo X:" + PREV + LEFT * 2 + PREV], "echo X:b2"),
        "position is kept": (["echo X:" + PREV + LEFT * 2 + PREV * 2], "echo X:a2"),
        # several insertions in one line
        "after typing, M-. stays on the command": (
            ["echo X:" + PREV * 2, " mid ", PREV],
            "echo X:b2 mid b2",
        ),
        "after typing, the second M-. goes further back": (
            ["echo X:" + PREV * 2, " mid ", PREV * 2],
            "echo X:b2 mid a3",
        ),
        "after typing, M-. keeps the chosen position": (
            ["echo X:" + PREV * 3 + LEFT, " ", PREV],
            "echo X:a2 a2",
        ),
        "after typing, M-> stays on the command": (
            ["echo X:" + PREV * 2, " ", NEXT],
            "echo X:b2 b2",
        ),
        "after typing, the second M-> goes forward": (
            ["echo X:" + PREV * 2, " ", NEXT * 2],
            "echo X:b2 c4",
        ),
        "after typing, M-> on the newest command gives it again": (
            ["echo X:" + PREV, " ", NEXT],
            "echo X:c4 c4",
        ),
        "after moving the cursor, M-. stays on the command": (
            ["echo X: tail" + "\x02" * 5 + PREV * 2 + "\x05 " + PREV],
            "echo X:b2 tail b2",
        ),
        "after typing non-ASCII, M-. stays on the command": (
            ["echo X:" + PREV * 2, " ñé ", PREV],
            "echo X:b2 ñé b2",
        ),
        "after typing, M-, stays on the command": (
            ["echo X:" + PREV * 2, " ", LEFT],
            "echo X:b2 b1",
        ),
        "after typing, M-< stays on the command": (
            ["echo X:" + PREV * 2, " ", RIGHT],
            "echo X:b2 echo",
        ),
        "insertion in the middle of the line": (
            ["echo X: tail" + "\x02" * 5 + PREV * 2],
            "echo X:b2 tail",
        ),
        # state is per prompt
        "state resets at the next prompt": (
            ["echo X:" + PREV * 2 + LEFT + "\r", "echo Y:" + PREV],
            "echo Y:X:b1",
        ),
        "after an empty line": (["\r", "echo X:" + PREV], "echo X:c4"),
        "after Ctrl-C": (["echo " + PREV * 2 + "\x03", "echo X:" + PREV], "echo X:c4"),
        "after a repeated command": (
            ['echo "c 1" c2 c3 c4\r', "echo X:" + PREV * 2],
            "echo X:b2",
        ),
    }

    def test_cases(self):
        for name, (steps, expected) in self.CASES.items():
            with self.subTest(name):
                self.check_line(
                    self.START + steps,
                    expected,
                    histcontrol="ignoreboth:erasedups",
                    histignore="_*",
                )

    def test_other_history_settings(self):
        """The lookups must not depend on whether the last command was recorded."""
        for histcontrol in ("", "ignoreboth"):
            for name in ("M-. twice", "M-, first skips the last word", "after an empty line"):
                steps, expected = self.CASES[name]
                with self.subTest(name, histcontrol=histcontrol):
                    self.check_line(self.START + steps, expected, histcontrol=histcontrol)

    def test_repeated_command_without_histcontrol(self):
        # Both copies are in the history, so two steps back is still the copy.
        self.check_line(
            self.START + ['echo "c 1" c2 c3 c4\r', "echo X:" + PREV * 2],
            "echo X:c4",
            histcontrol="",
        )

    def test_last_stays_last(self):
        steps = commands("echo a1", "echo b1 b2 b3", "echo c1") + ["echo X:" + PREV * 2]
        self.check_line(steps, "echo X:b3")

    def test_one_word_command(self):
        self.check_line(commands("true") + ["echo X:" + LEFT], "echo X:true")

    def test_empty_history(self):
        self.check_line(["echo X:" + PREV + LEFT + RIGHT + NEXT], "echo X:")

    def test_changed_ifs(self):
        for ifs in (":", "-", "0"):
            with self.subTest(ifs=ifs):
                steps = commands(f"IFS={ifs}", *HISTORY) + ["echo X:" + PREV * 2 + LEFT + RIGHT]
                self.check_line(steps, "echo X:b2")

    def test_word_that_is_an_echo_option(self):
        steps = commands("true " + "w " * 35 + "-n z", "true a -e -n") + [": " + PREV + LEFT]
        self.check_line(steps, ": -e", cols=400)
        self.check_line(steps[:1] + [": " + PREV + LEFT], ": -n", cols=400)

    def test_non_ascii(self):
        steps = commands("echo é1 ü2 ñ3") + ["echo ñ:" + PREV + LEFT]
        self.check_line(steps, "echo ñ:ü2")

    def test_word_36(self):
        """Readline takes word number 36 for `$`, the last word."""

        def command(count):
            return "true " + " ".join(f"w{number:02d}" for number in range(1, count + 1))

        cases = [
            (35, PREV, "w35"),
            (36, PREV, "w36"),
            (36, PREV + LEFT, "w35"),
            (37, PREV, "w37"),
            (37, PREV + LEFT, "w36"),
            (40, PREV + LEFT * 4, "w36"),
            (40, PREV + LEFT * 5, "w35"),
            (40, PREV + LEFT * 3, "w37"),
        ]
        for count, keys, expected in cases:
            with self.subTest(count=count, keys=keys):
                self.check_line(commands(command(count)) + [": " + keys], ": " + expected, cols=400)


class Display(YankAnyTest):
    """How the command in use is drawn above the prompt."""

    settings = PLAIN

    LONG = "echo " + " ".join(f"word{number:02d}" for number in range(1, 13))  # 88 characters
    TALL = "echo " + " ".join(f"w{number:03d}" for number in range(1, 61))  # 305 characters

    def test_highlights_the_word(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + PREV],
            ['echo "c 1" c2 c3 «c4»', "P> echo X:c4"],
        )

    def test_replaced_in_place(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + PREV * 2 + LEFT],
            ["c 1 c2 c3 c4", "echo «b1» b2", "P> echo X:b1"],
        )

    def test_first_left_draws_once(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + LEFT],
            ["c 1 c2 c3 c4", 'echo "c 1" c2 «c3» c4', "P> echo X:c3"],
        )

    def test_one_display_per_prompt(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + PREV * 2 + "\r", "echo Y:" + PREV * 2],
            ["echo b1 «b2»", "P> echo X:b2", "X:b2", 'echo "c 1" c2 c3 «c4»', "P> echo Y:c4"],
        )

    def test_original_spacing(self):
        self.check_screen(
            commands("echo  a1    a2") + ["echo X:" + LEFT],
            ["a1 a2", "echo  «a1»    a2", "P> echo X:a1"],
        )

    def test_repeated_word(self):
        self.check_screen(
            commands("echo a a a a") + ["echo X:" + PREV + LEFT * 2],
            ["echo a «a» a a", "P> echo X:a"],
        )

    def test_wider_than_the_terminal(self):
        self.check_screen(
            commands(self.LONG) + ["ls " + PREV],
            [
                wrapped(self.LONG[5:], 39)[-1],
                "echo word01 word02 word03 word04 word05",
                " word06 word07 word08 word09 word10 wor",
                "d11 «word12»",
                "P> ls word12",
            ],
            cols=39,
        )

    def test_word_on_a_later_row(self):
        self.check_screen(
            commands(self.LONG) + ["ls " + PREV + LEFT * 6],
            [
                wrapped(self.LONG[5:], 39)[-1],
                "echo word01 word02 word03 word04 word05",
                " «word06» word07 word08 word09 word10 wor",
                "d11 word12",
                "P> ls word06",
            ],
            cols=39,
        )

    def test_word_across_two_rows(self):
        self.check_screen(
            commands(self.LONG) + ["ls " + LEFT],
            [
                "echo word01 word02 word03 word04 word05",
                " word06 word07 word08 word09 word10 «wor»",
                "«d11» word12",
                "P> ls word11",
            ],
            cols=39,
        )

    def test_long_replaced_by_short(self):
        self.check_screen(
            commands("echo s1 s2", self.LONG) + ["ls " + PREV * 2],
            [wrapped(self.LONG[5:], 39)[-1], "echo s1 «s2»", "P> ls s2"],
            cols=39,
        )

    def test_short_replaced_by_long(self):
        self.check_screen(
            commands(self.LONG, "echo s1 s2") + ["ls " + PREV * 2],
            [
                "s1 s2",
                "echo word01 word02 word03 word04 word05",
                " word06 word07 word08 word09 word10 wor",
                "d11 «word12»",
                "P> ls word12",
            ],
            cols=39,
        )

    def test_line_exactly_as_wide_as_the_terminal(self):
        exact = "echo " + "x" * 34  # 39 characters: every column of the terminal
        self.check_screen(
            commands(exact, "echo s1") + [": " + LEFT + PREV + PREV],
            ["s1", "«echo» " + "x" * 34, "P> : echo"],
            cols=39,
        )

    def test_multi_line_command(self):
        self.check_screen(
            commands('echo "first line\nsecond  line" tail') + ["ls " + LEFT],
            ['echo «"first line»', '«second  line"» tail', 'P> ls "first line', 'second  line"'],
            cols=39,
        )

    def test_non_ascii_counts_as_two_columns(self):
        self.check_screen(
            commands("echo " + "é" * 30 + " ñandú") + ["ls " + LEFT],
            ["echo «" + "é" * 17 + "»", "«" + "é" * 13 + "» ñandú", "P> ls " + "é" * 30],
            cols=39,
        )

    def test_taller_than_half_the_screen_end(self):
        self.check_screen(
            commands(self.TALL) + ["ls " + PREV],
            [
                wrapped(self.TALL[5:], 39)[-1],
                "‹…›",
                "w039 w040 w041 w042 w043 w044 w045 w046",
                " w047 w048 w049 w050 w051 w052 w053 w05",
                "4 w055 w056 w057 w058 w059 «w060»",
                "P> ls w060",
            ],
            cols=39,
            lines=10,
        )

    def test_taller_than_half_the_screen_start(self):
        self.check_screen(
            commands(self.TALL) + ["ls " + RIGHT * 3],
            [
                wrapped(self.TALL[5:], 39)[-1],
                "echo w001 «w002» w003 w004 w005 w006 w007",
                " w008 w009 w010 w011 w012 w013 w014 w01",
                "5 w016 w017 w018 w019 w020 w021 w022 w0",
                "‹…›",
                "P> ls w002",
            ],
            cols=39,
            lines=10,
        )

    def test_taller_than_half_the_screen_middle(self):
        self.check_screen(
            commands(self.TALL) + ["ls " + PREV + LEFT * 24],
            [
                wrapped(self.TALL[5:], 39)[-1],
                "‹…›",
                "23 w024 w025 w026 w027 w028 w029 w030 w",
                "031 w032 w033 w034 w035 «w036» w037 w038",
                "w039 w040 w041 w042 w043 w044 w045 w046",
                "‹…›",
                "P> ls w036",
            ],
            cols=39,
            lines=10,
        )

    def test_tall_replaced_by_short(self):
        self.check_screen(
            commands("echo s1", self.TALL) + ["ls " + PREV * 2 + PREV],
            [wrapped(self.TALL[5:], 39)[-1], "echo «s1»", "P> ls s1"],
            cols=39,
            lines=10,
        )

    def test_scrolling_at_the_bottom_of_the_screen(self):
        filler = [f"echo line{number}" for number in range(8)]
        self.check_screen(
            commands(*filler, self.LONG) + ["ls " + PREV + LEFT + PREV],
            ["line7"]
            + wrapped("P> " + self.LONG, 39)
            + wrapped(self.LONG[5:], 39)
            + ["echo «line7»", "P> ls line7"],
            cols=39,
            lines=10,
        )

    def test_after_clearing_the_screen(self):
        self.check_screen(
            commands(self.LONG) + ["ls " + PREV, "\x0c", LEFT],
            [
                "echo word01 word02 word03 word04 word05",
                " word06 word07 word08 word09 word10 «wor»",
                "«d11» word12",
                "P> ls word11",
            ],
            cols=39,
        )

    def test_terminal_made_wider_between_presses(self):
        self.check_screen(
            commands(self.LONG, "echo s1 s2") + ["ls " + PREV * 2, Resize(60), NEXT],
            ["s1 s2", "echo s1 «s2»", "P> ls s2"],
            cols=39,
        )


class Preview(YankAnyTest):
    """The border, the neighbouring commands, and the settings for them."""

    settings = "YANK_ANY_PREVIEW_ALIGN=none\nYANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=1\nYANK_ANY_PREVIEW_LAZY=0\n"

    def test_default(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + PREV * 2],
            [
                "c 1 c2 c3 c4",
                RULE,
                "‹echo a1 a2 a3›",
                "echo b1 «b2»",
                '‹echo "c 1" c2 c3 c4›',
                RULE,
                "P> echo X:b2",
            ],
        )

    def test_newest_command_has_nothing_after_it(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + PREV],
            ["c 1 c2 c3 c4", RULE, "‹echo a1 a2 a3›", "‹echo b1 b2›", 'echo "c 1" c2 c3 «c4»', RULE, "P> echo X:c4"],
        )

    def test_oldest_command_has_nothing_before_it(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + PREV * 3 + LEFT],
            ["c 1 c2 c3 c4", RULE, "echo a1 «a2» a3", "‹echo b1 b2›", '‹echo "c 1" c2 c3 c4›', RULE, "P> echo X:a2"],
        )

    def test_replaced_in_place(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + PREV * 3 + NEXT + RIGHT],
            ["c 1 c2 c3 c4", RULE, "‹echo a1 a2 a3›", "«echo» b1 b2", '‹echo "c 1" c2 c3 c4›', RULE, "P> echo X:echo"],
        )

    def test_one_command_of_context(self):
        self.check_screen(
            commands("echo z", *HISTORY, "echo d1") + ["echo X:" + PREV * 3],
            ["d1", RULE, "‹echo a1 a2 a3›", "echo b1 «b2»", '‹echo "c 1" c2 c3 c4›', RULE, "P> echo X:b2"],
            settings="YANK_ANY_PREVIEW_ALIGN=none\nYANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=1\nYANK_ANY_CONTEXT=1\n",
        )

    def test_no_context(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + PREV * 2],
            ["c 1 c2 c3 c4", RULE, "echo b1 «b2»", RULE, "P> echo X:b2"],
            settings="YANK_ANY_PREVIEW_ALIGN=none\nYANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=1\nYANK_ANY_CONTEXT=0\n",
        )

    def test_no_border(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + PREV * 2],
            ["c 1 c2 c3 c4", "‹echo a1 a2 a3›", "echo b1 «b2»", '‹echo "c 1" c2 c3 c4›', "P> echo X:b2"],
            settings="YANK_ANY_PREVIEW_ALIGN=none\nYANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=1\nYANK_ANY_BORDER=0\n",
        )

    def test_no_preview(self):
        self.check_screen(
            commands(*HISTORY) + ["echo X:" + PREV * 2 + LEFT],
            ['P> echo "c 1" c2 c3 c4', "c 1 c2 c3 c4", "P> echo X:b1"],
            settings="YANK_ANY_PREVIEW=0\n",
        )

    def test_preview_switched_off_later(self):
        steps = commands(*HISTORY, "YANK_ANY_PREVIEW=0") + ["echo X:" + PREV * 3]
        self.check_screen(steps, ["P> YANK_ANY_PREVIEW=0", "P> echo X:b2"])

    def test_multi_line_and_long_context(self):
        long = "echo " + " ".join(f"w{number:03d}" for number in range(1, 41))  # 205 characters
        self.check_screen(
            commands('echo "one\ntwo" three', "echo mid", long) + [": " + PREV * 2],
            [
                "‹" + "─" * 39 + "›",
                '‹echo "one›',
                '‹two" three›',
                "echo «mid»",
                "‹echo w001 w002 w003 w004 w005 w006 w007›",
                "‹ w008 w009 w010 w011 w012 w013 w014 w01›",
                "‹5 w016 w017 w018 w019 w020 w021 w022 w…›",
                "‹" + "─" * 39 + "›",
                "P> : mid",
            ],
            cols=39,
        )

    def test_short_screen(self):
        # Ten lines leave five rows: the borders, the command, and the two
        # nearest neighbours.
        self.check_screen(
            commands("echo z1", "echo z2", *HISTORY, "echo d1", "echo d2") + ["echo X:" + PREV * 4],
            ["d2", RULE, "‹echo a1 a2 a3›", "echo b1 «b2»", '‹echo "c 1" c2 c3 c4›', RULE, "P> echo X:b2"],
            lines=10,
        )

    def test_tall_command_comes_first(self):
        # Twelve lines leave four rows inside the borders: three for the
        # command in use, cut down, and one for its nearest neighbour.
        self.check_screen(
            commands("echo s1", Display.TALL, "echo s2") + ["ls " + PREV * 2],
            [
                "s2",
                "‹" + "─" * 39 + "›",
                "‹echo s1›",
                "‹…›",
                " w047 w048 w049 w050 w051 w052 w053 w05",
                "4 w055 w056 w057 w058 w059 «w060»",
                "‹" + "─" * 39 + "›",
                "P> ls w060",
            ],
            cols=39,
            lines=12,
        )


class Align(YankAnyTest):
    """YANK_ANY_PREVIEW_ALIGN: the word stays at one column and the commands move.

    Most of these put the start of the word there, which is easier to read in
    a test; the default is its end.
    """

    settings = "YANK_ANY_PREVIEW_OFFSET=21\nYANK_ANY_PREVIEW_ALIGN=left\n"
    START = commands(
        "echo cp -r src/app build/out",
        "echo tar czf backup.tgz notes.txt photos",
        "echo git commit -m fixup",
        "echo ls",
    )
    MULTI_LINE = commands("echo s1 s2", 'echo "one\n  two three" four', "echo t1")

    def test_last_word(self):
        self.check_screen(
            self.START + ["echo X:" + PREV * 2],
            [
                RULE,
                "‹ echo cp -r src/app build/out›",
                "‹…ckup.tgz notes.txt photos›",
                "‹ ›echo git commit -m «fixup»",
                "‹               echo ls›",
                RULE,
                "P> echo X:fixup",
            ],
        )

    def test_word_in_the_middle(self):
        self.check_screen(
            self.START + ["echo X:" + PREV * 2 + LEFT * 2],
            [
                RULE,
                "‹            echo cp -r src/app build/out›",
                "‹           echo tar czf backup.tgz notes.txt photos›",
                "‹           ›echo git «commit» -m fixup",
                "‹               echo ls›",
                RULE,
                "P> echo X:commit",
            ],
        )

    def test_first_word(self):
        self.check_screen(
            self.START + ["echo X:" + PREV * 3 + RIGHT],
            [
                RULE,
                "‹                    echo cp -r src/app build/out›",
                "‹                    ›«echo» tar czf backup.tgz notes.txt photos",
                "‹                    echo git commit -m fixup›",
                "‹                    echo ls›",
                RULE,
                "P> echo X:echo",
            ],
        )

    def test_changing_command_moves_nothing_sideways(self):
        before, _ = run(self.START + ["echo X:" + PREV * 3 + LEFT], settings=self.settings)
        after, _ = run(self.START + ["echo X:" + PREV * 3 + LEFT + NEXT], settings=self.settings)
        plain = str.maketrans("", "", "‹›«»")
        self.assertEqual(before[-5], "‹…›tar czf backup.tgz «notes.txt» photos")
        self.assertEqual(after[-4], "‹ ›echo git commit -m «fixup»")
        self.assertEqual(
            [row.translate(plain) for row in before[-6:-2]],
            [row.translate(plain) for row in after[-6:-2]],
        )

    def test_multi_line_command_moves_as_one(self):
        self.check_screen(
            self.MULTI_LINE + [": " + PREV * 2],
            [
                RULE,
                "‹            echo s1 s2›",
                '‹       ›echo "one',
                '‹       ›  two three" «four»',
                "‹               echo t1›",
                RULE,
                "P> : four",
            ],
        )

    def test_multi_line_command_word_on_the_first_line(self):
        self.check_screen(
            self.MULTI_LINE + [": " + PREV * 2 + LEFT * 2],
            [
                RULE,
                "‹                    echo s1 s2›",
                '‹                    ›«echo» "one',
                '‹                    ›  two three" four',
                "‹                    echo t1›",
                RULE,
                "P> : echo",
            ],
        )

    def test_long_line_is_cut_not_wrapped(self):
        self.check_screen(
            commands("echo s1 s2", Display.LONG, "echo t1") + [": " + PREV * 2 + LEFT * 3],
            [
                "‹" + "─" * 39 + "›",
                "‹    echo s1 s2›",
                "‹…›d07 word08 «word09» word10 word11 word12",
                "‹       echo t1›",
                "‹" + "─" * 39 + "›",
                "P> : word09",
            ],
            cols=39,
            settings="YANK_ANY_PREVIEW_OFFSET=13\nYANK_ANY_PREVIEW_ALIGN=left\n",
        )

    def test_without_context(self):
        self.check_screen(
            self.START + ["echo X:" + PREV * 2 + LEFT],
            [RULE, "‹    ›echo git commit «-m» fixup", RULE, "P> echo X:-m"],
            settings="YANK_ANY_PREVIEW_OFFSET=21\nYANK_ANY_PREVIEW_ALIGN=left\nYANK_ANY_CONTEXT=0\n",
        )

    # Columns at and beyond the edges, and the marks for what is cut. These
    # show the command in use alone, on a terminal 39 columns wide.

    def check_alone(self, keys, settings, expected):
        self.check_screen(
            self.START + ["echo X:" + keys],
            ["P> echo ls", "ls", expected, "P> echo X:" + {PREV * 2 + LEFT: "-m", PREV * 2: "fixup"}.get(keys, "backup.tgz")],
            cols=39,
            settings="YANK_ANY_CONTEXT=0\nYANK_ANY_BORDER=0\n" + settings,
        )

    def test_end_of_word_in_the_last_column(self):
        row = "‹" + " " * 21 + "›echo git commit «-m»"
        for offset in ("-1", "39", "500"):
            with self.subTest(offset=offset):
                # " fixup" is cut, but a mark would cover the end of the word.
                self.check_alone(PREV * 2 + LEFT, f"YANK_ANY_PREVIEW_OFFSET={offset}\n", row)

    def test_end_of_word_in_the_last_column_but_one(self):
        self.check_alone(
            PREV * 2 + LEFT,
            "YANK_ANY_PREVIEW_OFFSET=-2\n",
            "‹" + " " * 20 + "›echo git commit «-m»‹…›",
        )

    def test_end_of_last_word_in_the_last_column(self):
        self.check_alone(PREV * 2, "YANK_ANY_PREVIEW_OFFSET=-1\n", "‹" + " " * 15 + "›echo git commit -m «fixup»")

    def test_start_of_word_in_the_first_column(self):
        for offset in ("1", "0", "-39", "-500"):
            with self.subTest(offset=offset):
                # "echo git commit " is cut, but a mark would cover the word.
                self.check_alone(
                    PREV * 2 + LEFT,
                    f"YANK_ANY_PREVIEW_OFFSET={offset}\nYANK_ANY_PREVIEW_ALIGN=left\n",
                    "«-m» fixup",
                )

    def test_start_of_word_in_the_second_column(self):
        self.check_alone(
            PREV * 2 + LEFT,
            "YANK_ANY_PREVIEW_OFFSET=2\nYANK_ANY_PREVIEW_ALIGN=left\n",
            "‹…›«-m» fixup",
        )

    def test_start_of_word_in_the_last_column(self):
        self.check_alone(
            PREV * 2 + LEFT,
            "YANK_ANY_PREVIEW_OFFSET=500\nYANK_ANY_PREVIEW_ALIGN=left\n",
            "‹" + " " * 22 + "›echo git commit «-»",
        )

    def test_end_of_word_in_the_first_column(self):
        self.check_alone(PREV * 2 + LEFT, "YANK_ANY_PREVIEW_OFFSET=1\n", "«m» fixup")

    # Without alignment the offset is where every command starts.

    def test_no_alignment_starts_at_the_offset(self):
        self.check_screen(
            self.START + ["echo X:" + PREV * 2 + LEFT],
            [
                RULE,
                "‹" + " " * 39 + "echo cp -r src/app build/out›",
                "‹" + " " * 39 + "echo tar czf backup.tgz notes.txt photos›",
                "‹" + " " * 39 + "›echo git commit «-m» fixup",
                "‹" + " " * 39 + "echo ls›",
                RULE,
                "P> echo X:-m",
            ],
            settings="YANK_ANY_PREVIEW_ALIGN=none\nYANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=40\n",
        )

    def test_no_alignment_wraps_from_the_offset(self):
        rule = "‹" + "─" * 39 + "›"
        self.check_screen(
            commands("echo s1", Display.LONG) + ["ls " + PREV + LEFT],
            [
                rule,
                "‹    echo s1›",
                "‹    ›echo word01 word02 word03 word04 wo",
                "‹    ›rd05 word06 word07 word08 word09 wo",
                "‹    ›rd10 «word11» word12",
                rule,
                "P> ls word11",
            ],
            cols=39,
            settings="YANK_ANY_PREVIEW_ALIGN=none\nYANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=5\n",
        )

    def test_no_alignment_offset_from_the_right(self):
        rule = "‹" + "─" * 39 + "›"
        self.check_screen(
            commands("echo s1", Display.LONG) + ["ls " + PREV + LEFT],
            [
                rule,
                "‹                   echo s1›",
                "‹                   ›echo word01 word02 w",
                "‹                   ›ord03 word04 word05",
                "‹                   ›word06 word07 word08",
                "‹                   › word09 word10 «word1»",
                "‹                   ›«1» word12",
                rule,
                "P> ls word11",
            ],
            cols=39,
            settings="YANK_ANY_PREVIEW_ALIGN=none\nYANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=-20\n",
        )

    def test_no_alignment_tall_command_marks_start_at_the_offset(self):
        rule = "‹" + "─" * 39 + "›"
        self.check_screen(
            commands(Display.TALL) + ["ls " + PREV + LEFT * 30],
            [
                rule,
                "‹    …›",
                "‹    ›w021 w022 w023 w024 w025 w026 w027",
                "‹    ›w028 w029 «w030» w031 w032 w033 w034",
                "‹    …›",
                rule,
                "P> ls w030",
            ],
            cols=39,
            lines=12,
            settings="YANK_ANY_PREVIEW_ALIGN=none\nYANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=5\n",
        )

    def test_word_as_long_as_the_offset(self):
        self.check_alone(PREV * 3 + LEFT * 2, "YANK_ANY_PREVIEW_OFFSET=10\n", "«backup.tgz» notes.txt photos")

    def test_non_ascii(self):
        self.check_screen(
            commands("echo ééé ñandú z", "echo a b c") + ["echo X:" + PREV + LEFT],
            [RULE, "‹           echo ééé ñandú z›", "‹             ›echo a «b» c", RULE, "P> echo X:b"],
        )

    def test_insertion(self):
        for name, (steps, expected) in Insertion.CASES.items():
            with self.subTest(name):
                self.check_line(Insertion.START + steps, expected)

    # The default: the end of the word in column 80, here of 100.

    def test_default_last_word(self):
        rule = "‹" + "─" * 100 + "›"
        self.check_screen(
            self.START + ["echo X:" + PREV * 2],
            [
                rule,
                "‹" + " " * 52 + "echo cp -r src/app build/out›",
                "‹" + " " * 40 + "echo tar czf backup.tgz notes.txt photos›",
                "‹" + " " * 56 + "›echo git commit -m «fixup»",
                "‹" + " " * 73 + "echo ls›",
                rule,
                "P> echo X:fixup",
            ],
            cols=100,
            settings="",
        )

    def test_default_word_in_the_middle(self):
        rule = "‹" + "─" * 100 + "›"
        self.check_screen(
            self.START + ["echo X:" + PREV * 2 + LEFT * 2],
            [
                rule,
                "‹" + " " * 70 + "echo cp -r src/app build/out›",
                "‹" + " " * 68 + "echo tar czf backup.tgz notes.t…›",
                "‹" + " " * 65 + "›echo git «commit» -m fixup",
                "‹" + " " * 73 + "echo ls›",
                rule,
                "P> echo X:commit",
            ],
            cols=100,
            settings="",
        )

    def test_default_on_a_narrower_terminal_is_its_last_column(self):
        self.check_screen(
            self.START + ["echo X:" + PREV * 2 + LEFT],
            ["‹" + "─" * 60 + "›", "‹" + " " * 42 + "›echo git commit «-m»", "‹" + "─" * 60 + "›", "P> echo X:-m"],
            cols=60,
            settings="YANK_ANY_CONTEXT=0\n",
        )

    # A small offset cuts what is before the word.

    def test_end_of_word_near_the_left(self):
        self.check_screen(
            self.START + ["echo X:" + PREV * 2],
            [RULE, "‹…build/out›", "‹…xt photos›", "‹…› -m «fixup»", "‹   echo ls›", RULE, "P> echo X:fixup"],
            settings="YANK_ANY_PREVIEW_OFFSET=10\n",
        )

    def test_end_of_word_near_the_left_word_in_the_middle(self):
        self.check_screen(
            self.START + ["echo X:" + PREV * 2 + LEFT * 2],
            [
                RULE,
                "‹echo cp -r src/app build/out›",
                "‹…o tar czf backup.tgz notes.txt photos›",
                "‹…›it «commit» -m fixup",
                "‹   echo ls›",
                RULE,
                "P> echo X:commit",
            ],
            settings="YANK_ANY_PREVIEW_OFFSET=10\n",
        )

    # A negative column is counted from the right.

    def test_start_of_word_from_the_right(self):
        rule = "‹" + "─" * 49 + "›"
        self.check_screen(
            self.MULTI_LINE + [": " + PREV * 2 + LEFT],
            [
                rule,
                "‹              echo s1 s2›",
                '‹              ›echo «"one»',
                '‹              ›«  two three"» four',
                "‹              echo t1›",
                rule,
                'P> : "one',
                '  two three"',
            ],
            cols=49,
            settings="YANK_ANY_PREVIEW_OFFSET=-30\nYANK_ANY_PREVIEW_ALIGN=left\n",
        )

    def test_from_the_right_last_word(self):
        rule = "‹" + "─" * 49 + "›"
        self.check_screen(
            self.START + ["echo X:" + PREV * 2],
            [
                rule,
                "‹                    echo cp -r src/app build/out›",
                "‹        echo tar czf backup.tgz notes.txt photos›",
                "‹                        ›echo git commit -m «fixup»",
                "‹                                         echo ls›",
                rule,
                "P> echo X:fixup",
            ],
            cols=49,
            settings="YANK_ANY_PREVIEW_OFFSET=-2\n",
        )

    def test_from_the_right_leaves_room_for_the_mark(self):
        rule = "‹" + "─" * 49 + "›"
        self.check_screen(
            self.START + ["echo X:" + PREV * 2 + LEFT * 2],
            [
                rule,
                "‹                                      echo cp -r…›",
                "‹                                    echo tar czf…›",
                "‹                                 ›echo git «commit»‹…›",
                "‹                                         echo ls›",
                rule,
                "P> echo X:commit",
            ],
            cols=49,
            settings="YANK_ANY_PREVIEW_OFFSET=-2\n",
        )

    def test_from_the_right_word_in_the_middle(self):
        rule = "‹" + "─" * 49 + "›"
        self.check_screen(
            self.START + ["echo X:" + PREV * 2 + LEFT * 2],
            [
                rule,
                "‹                   echo cp -r src/app build/out›",
                "‹                 echo tar czf backup.tgz notes.t…›",
                "‹              ›echo git «commit» -m fixup",
                "‹                      echo ls›",
                rule,
                "P> echo X:commit",
            ],
            cols=49,
            settings="YANK_ANY_PREVIEW_OFFSET=-21\n",
        )

    def test_from_the_right_word_over_two_lines(self):
        # The word ends, for this, where its first line does.
        rule = "‹" + "─" * 49 + "›"
        self.check_screen(
            self.MULTI_LINE + [": " + PREV * 2 + LEFT],
            [
                rule,
                "‹                      echo s1 s2›",
                '‹                    ›echo «"one»',
                '‹                    ›«  two three"» four',
                "‹                      echo t1›",
                rule,
                'P> : "one',
                '  two three"',
            ],
            cols=49,
            settings="YANK_ANY_PREVIEW_OFFSET=-21\n",
        )


class Wrap(YankAnyTest):
    """YANK_ANY_PREVIEW_WRAP: what does not fit goes on other rows, or is cut."""

    START = commands("echo s1 s2", Display.LONG, "echo t1")
    rule = "‹" + "─" * 40 + "›"

    def check(self, keys, settings, rows, typed):
        self.check_screen(self.START + ["ls " + keys], [self.rule] + rows + [self.rule, "P> ls " + typed], cols=40, settings=settings)

    def test_unaligned_and_cut(self):
        self.check(
            PREV * 2 + LEFT * 3,
            "YANK_ANY_PREVIEW_ALIGN=none\nYANK_ANY_PREVIEW_OFFSET=5\n",
            ["‹    echo s1 s2›", "‹    ›echo word01 word02 word03 word04 wo‹…›", "‹    echo t1›"],
            "word09",
        )

    def test_end_of_word_in_the_last_column(self):
        self.check(
            PREV * 2 + LEFT * 3,
            "YANK_ANY_PREVIEW_WRAP=1\n",
            [
                "‹                              echo s1 s2›",
                "‹             ›echo word01 word02 word03 w",
                "ord04 word05 word06 word07 word08 «word09»",
                " word10 word11 word12",
                "‹                                 echo t1›",
            ],
            "word09",
        )

    def test_end_of_last_word_in_the_last_column(self):
        self.check(
            PREV * 2,
            "YANK_ANY_PREVIEW_WRAP=1\n",
            [
                "‹                              echo s1 s2›",
                "‹                                ›echo wor",
                "d01 word02 word03 word04 word05 word06 w",
                "ord07 word08 word09 word10 word11 «word12»",
                "‹                                 echo t1›",
            ],
            "word12",
        )

    def test_end_of_word_in_the_middle(self):
        self.check(
            PREV * 2 + LEFT * 3,
            "YANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=20\n",
            [
                "‹          echo s1 s2›",
                "‹                                 ›echo wo",
                "rd01 word02 word03 word04 word05 word06",
                "word07 word08 «word09» word10 word11 word1",
                "2",
                "‹             echo t1›",
            ],
            "word09",
        )

    def test_start_of_word(self):
        settings = "YANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=10\nYANK_ANY_PREVIEW_ALIGN=left\n"
        self.check(
            PREV * 2 + LEFT * 3,
            settings,
            [
                "‹ echo s1 s2›",
                "‹                            ›echo word01",
                "word02 word03 word04 word05 word06 word0",
                "7 word08 «word09» word10 word11 word12",
                "‹    echo t1›",
            ],
            "word09",
        )
        self.check(
            PREV * 2 + RIGHT * 3,
            settings,
            [
                "‹ echo s1 s2›",
                "‹                                     ›ech",
                "o word01 «word02» word03 word04 word05 wor",
                "d06 word07 word08 word09 word10 word11 w",
                "ord12",
                "‹    echo t1›",
            ],
            "word02",
        )

    def test_short_lines_are_as_without(self):
        self.check_screen(
            Align.MULTI_LINE + [": " + PREV * 2 + LEFT],
            [
                self.rule,
                "‹             echo s1 s2›",
                '‹           ›echo «"one»',
                '‹           ›«  two three"» four',
                "‹             echo t1›",
                self.rule,
                'P> : "one',
                '  two three"',
            ],
            cols=40,
            settings="YANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=20\n",
        )

    def test_tall_command(self):
        self.check_screen(
            commands(Display.TALL) + ["ls " + PREV + LEFT * 30],
            [
                self.rule,
                "‹…›",
                " w019 w020 w021 w022 w023 w024 w025 w026",
                " w027 w028 w029 «w030» w031 w032 w033 w034",
                "‹…›",
                self.rule,
                "P> ls w030",
            ],
            cols=40,
            lines=12,
            settings="YANK_ANY_PREVIEW_WRAP=1\nYANK_ANY_PREVIEW_OFFSET=20\n",
        )

    def test_insertion(self):
        for name, (steps, expected) in Insertion.CASES.items():
            with self.subTest(name):
                self.check_line(Insertion.START + steps, expected, settings="YANK_ANY_PREVIEW_WRAP=1\n")


class FullWidth(YankAnyTest):
    """Rows may fill the last column: the terminal only wraps on the next character."""

    def test_redrawn_at_the_bottom_of_the_screen(self):
        filler = [f"echo line{number}" for number in range(8)]
        rule = "‹" + "─" * 20 + "›"
        self.check_screen(
            commands(*filler, "echo " + "x" * 12) + ["ls " + PREV * 2 + LEFT + NEXT + PREV],
            [
                "line7",
                "P> echo xxxxxxxxxxxx",
                "xxxxxxxxxxxx",
                rule,
                "‹                ech…›",
                "‹                ›«echo»",
                "‹                ech…›",
                rule,
                "P> ls echo",
            ],
            cols=20,
            lines=10,
            settings="YANK_ANY_PREVIEW_OFFSET=-1\nYANK_ANY_CONTEXT=1\n",
        )

    def test_offset_past_the_last_column_is_the_last_column(self):
        for offset in ("20", "21", "-1"):
            with self.subTest(offset=offset):
                self.check_screen(
                    commands("echo a1 a2") + ["ls " + LEFT],
                    ["‹" + " " * 13 + "›echo «a1»", "P> ls a1"],
                    cols=20,
                    settings=f"YANK_ANY_PREVIEW_OFFSET={offset}\nYANK_ANY_CONTEXT=0\nYANK_ANY_BORDER=0\n",
                )


class Lazy(YankAnyTest):
    """No preview for a first M-. on a command of this shell, unless YANK_ANY_PREVIEW_LAZY=0."""

    settings = "YANK_ANY_CONTEXT=1\n"
    START = commands("echo a1 a2", "echo b1 b2")
    SAVED = ["echo s1 s2", "echo t1 t2"]
    rule = "‹" + "─" * 39 + "›"

    def check(self, steps, expected, **options):
        self.check_screen(steps, expected, cols=39, **options)

    def test_first_press_shows_nothing(self):
        self.check(self.START + ["ls " + PREV], ["P> echo b1 b2", "b1 b2", "P> ls b2"])

    def test_second_press_shows_it(self):
        self.check(
            self.START + ["ls " + PREV * 2],
            [self.rule, "‹" + " " * 29 + "›echo a1 «a2»", "‹" + " " * 29 + "echo b1 b2›", self.rule, "P> ls a2"],
        )

    def test_going_back_to_the_last_command_shows_it(self):
        self.check(
            self.START + ["ls " + PREV * 2 + NEXT],
            [self.rule, "‹" + " " * 29 + "echo a1 a2›", "‹" + " " * 29 + "›echo b1 «b2»", self.rule, "P> ls b2"],
        )

    def test_another_word_shows_it(self):
        expected = [self.rule, "‹" + " " * 32 + "echo a…›", "‹" + " " * 32 + "›echo «b1»", self.rule, "P> ls b1"]
        for name, keys in (("first key", LEFT), ("second key", PREV + LEFT)):
            with self.subTest(name):
                self.check(self.START + ["ls " + keys], expected)

    def test_next_prompt_is_lazy_again(self):
        self.check(self.START + ["echo c1 " + PREV * 2 + "\r", "ls " + PREV], ["c1 a2", "P> ls a2"])

    def test_command_from_the_history_file_is_shown(self):
        self.check(
            ["ls " + PREV],
            [self.rule, "‹" + " " * 29 + "echo s1 s2›", "‹" + " " * 29 + "›echo t1 «t2»", self.rule, "P> ls t2"],
            saved=self.SAVED,
        )

    def test_command_after_the_history_file_is_not(self):
        self.check(commands("echo b1 b2") + ["ls " + PREV], ["P> echo b1 b2", "b1 b2", "P> ls b2"], saved=self.SAVED)

    def test_duplicate_that_was_not_saved_is_shown(self):
        # Nothing was added, so the last command is still the one in the file.
        self.check(
            commands("echo t1 t2") + ["ls " + PREV],
            [self.rule, "‹" + " " * 29 + "echo s1 s2›", "‹" + " " * 29 + "›echo t1 «t2»", self.rule, "P> ls t2"],
            saved=self.SAVED,
        )

    def test_real_settings(self):
        screen, _ = run(self.START + ["ls " + PREV], profile=True, settings=self.settings)
        self.assertNotIn("─", "".join(screen))
        self.assertTrue(screen[-1].endswith("$ ls b2"), screen[-1])

    def test_can_be_turned_off(self):
        self.check(
            self.START + ["ls " + PREV],
            [self.rule, "‹" + " " * 29 + "echo a1 a2›", "‹" + " " * 29 + "›echo b1 «b2»", self.rule, "P> ls b2"],
            settings="YANK_ANY_PREVIEW_LAZY=0\nYANK_ANY_CONTEXT=1\n",
        )


class Disable(YankAnyTest):
    def test_disable_restores_the_default_keys(self):
        steps = commands(*HISTORY, "__yank_any_disable") + ["echo X:" + PREV + PREV]
        screen, _ = run(steps)
        self.assertEqual(screen[-2:], ["P> __yank_any_disable", "P> echo X:c4"])


class ProfileSettings(YankAnyTest):
    """The same again with the settings from .bash_profile."""

    def test_insertion(self):
        for name, (steps, expected) in Insertion.CASES.items():
            with self.subTest(name):
                self.check_line(Insertion.START + steps, expected, profile=True)

    def test_display(self):
        screen, _ = run(commands(*HISTORY) + ["echo X:" + PREV + LEFT], profile=True, settings=PLAIN)
        self.assertEqual(screen[-2], 'echo "c 1" c2 «c3» c4')

    def test_display_of_a_long_command(self):
        screen, _ = run(commands(Display.LONG) + ["ls " + PREV + PREV], profile=True, settings=PLAIN)
        long = Display.LONG
        self.assertEqual(screen[-3:-1], [long[:80].rstrip(), long[80:].replace("word12", "«word12»")])
        self.assertTrue(screen[-1].endswith("$ ls word12"), screen[-1])


class Isolation(YankAnyTest):
    """The shells under test must not be able to reach the real home directory."""

    def test_history_and_home_are_temporary(self):
        real_home = os.path.expanduser("~")
        for profile in (False, True):
            with self.subTest(profile=profile):
                screen, _ = run(commands('echo "$HISTFILE" ~ "$PWD"'), cols=600, profile=profile)
                paths = screen[-2].split()
                self.assertEqual(len(paths), 3, screen)
                for path in paths:
                    self.assertNotIn(real_home, path)
                    self.assertTrue(os.path.realpath(path).startswith(os.path.realpath(tempfile.gettempdir())), path)


class UnsupportedBash(YankAnyTest):
    """Before bash 4.1 the file must leave the default keys alone."""

    supported = False

    def test_default_keys_are_kept(self):
        screen, _ = run(commands(*HISTORY) + ["echo X:" + PREV + PREV])
        self.assertEqual(screen[-2:], ["c 1 c2 c3 c4", "P> echo X:b2"])


del YankAnyTest  # only a base class: do not collect it

if __name__ == "__main__":
    print(f"bash {'.'.join(map(str, BASH_VERSION))}: {BASH}")
    unittest.main()
