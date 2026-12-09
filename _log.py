"""
_log.py

Coloured terminal output for the scripts in this repository, without changing their print calls:
install() wraps stdout and stderr and colours each line by what it says.

  red     the label ERROR (and FAILED, UNREACHABLE), and the indented lines that follow "ERROR:"
  yellow  the label WARNING (and OUTDATED)
  cyan    a code in a message: <system>|<code>
  bold    a step of the generator: "[2/5] Reading the definitions"
  green   "Done in ...", "up to date", "ok", "added"
  red     "Stopped in ..."
  dim     "wrote ...", "removed ...", "already downloaded", "asking <server> ...", "(1.2 s)"

No colour when the output is not a terminal (a pipe or a file) or when NO_COLOR is set;
FORCE_COLOR forces it on. The ERROR and WARNING messages are counted either way (COUNTS).
Standard library only.
"""

import os
import re
import sys

RESET, RED, YELLOW, GREEN, DIM, BOLD = "\033[0m", "\033[31m", "\033[33m", "\033[32m", "\033[2m", "\033[1m"

CYAN = "\033[36m"
LABEL = re.compile(r"^(\s*)(ERROR|WARNING)\b(:?)(.*)$")
CODE = re.compile(r"((?:https?://|urn:)[^\s|()'\"]+\|[^\s()'\":,]+)")


def _label_line(m):
    """Only the label in its colour, codes in cyan, the rest as it is."""
    indent, label, colon, rest = m.groups()
    col = BOLD + RED if label == "ERROR" else BOLD + YELLOW
    return indent + col + label + RESET + colon + CODE.sub(BOLD + CYAN + r"\1" + RESET, rest)


COUNTS = {"ERROR": 0, "WARNING": 0}  # messages printed so far (lines that start with the label)

RULES = [
    (re.compile(r"^\[\d+/\d+\] "), BOLD),  # a step of the generator
    (re.compile(r"^Done in "), BOLD + GREEN),
    (re.compile(r"^Stopped in "), BOLD + RED),
    (re.compile(r"^\s+\(\d+\.\d s\)$|^\s+asking "), DIM),  # duration of a step, a question to a server
    (re.compile(r"\bERROR\b|\bFAILED\b|\bUNREACHABLE\b"), BOLD + RED),
    (re.compile(r"\bWARNING\b|\bOUTDATED\b"), YELLOW),
    (re.compile(r"\bup to date\b|^\s*(ok|added)\b"), GREEN),
    (re.compile(r"^\s+(wrote|removed)\s|already downloaded"), DIM),
]


def _enable_windows_ansi():
    """Turn on ANSI escape handling in a classic Windows console (Windows Terminal has it already)."""
    if os.name != "nt":
        return True
    try:
        import ctypes
        k = ctypes.windll.kernel32
        ok = True
        for handle in (-11, -12):  # STD_OUTPUT_HANDLE, STD_ERROR_HANDLE
            h = k.GetStdHandle(handle)
            mode = ctypes.c_uint32()
            if k.GetConsoleMode(h, ctypes.byref(mode)):
                ok &= bool(k.SetConsoleMode(h, mode.value | 0x0004))  # ENABLE_VIRTUAL_TERMINAL_PROCESSING
        return ok
    except Exception:
        return False


class _Colouring:
    """A text stream wrapper that colours complete lines."""

    def __init__(self, stream, colour=True):
        self.stream, self.buf, self.in_error, self.colour = stream, "", False, colour

    def write(self, s):
        self.buf += s
        *lines, self.buf = self.buf.split("\n")
        for line in lines:
            self.stream.write(self._colour(line) + "\n")
        return len(s)

    def _colour(self, line):
        m = LABEL.match(line)
        if m and not m.group(3):  # a message (ERROR / WARNING followed by text), not the final "ERROR:"
            COUNTS[m.group(2)] += 1
        if not self.colour:
            return line
        if self.in_error and line.startswith(" "):  # detail lines under "ERROR: ...:"
            return RED + line + RESET
        self.in_error = False
        if m:
            self.in_error = line.startswith("ERROR:")
            return _label_line(m)
        for pat, col in RULES:
            if pat.search(line):
                self.in_error = col.endswith(RED) and line.startswith("ERROR")
                return col + line + RESET
        return line

    def flush(self):
        if self.buf:
            self.stream.write(self._colour(self.buf))
            self.buf = ""
        self.stream.flush()

    def __getattr__(self, name):
        return getattr(self.stream, name)


def _colour_wanted():
    if os.environ.get("NO_COLOR"):
        return False
    if os.environ.get("FORCE_COLOR"):
        _enable_windows_ansi()
        return True
    return sys.stdout.isatty() and _enable_windows_ansi()


def install():
    """Wrap stdout and stderr: count the ERROR and WARNING messages (COUNTS), and colour them when
    the output is a terminal."""
    colour = _colour_wanted()
    for name in ("stdout", "stderr"):
        stream = getattr(sys, name)
        if isinstance(stream, _Colouring):
            continue
        try:
            stream.reconfigure(encoding="utf-8")  # NZa descriptions contain characters outside cp1252
        except (AttributeError, ValueError):
            pass
        setattr(sys, name, _Colouring(stream, colour))
