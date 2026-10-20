#!/usr/bin/env python3
"""Compare live terminal colours with Exposed/Shady, without setting any colours.

Run in the affected terminal BEFORE reloading Ghostty. Python 3.9+, macOS/Linux.
Use --theme exposed or --theme shady if the terminal reports the wrong appearance.
This checks terminal-reported defaults/ANSI colours, not rendered pixels or TUIs'
explicit truecolour output. It does not reload settings or change appearance.
"""
import argparse
import json
import os
from pathlib import Path
import re
import select
import sys
import termios
import time
import tty

THEMES = Path(__file__).resolve().parent / 'themes'
REPLY = re.compile(
    rb'\x1b\](?:(10|11);|4;(\d+);)rgb:'
    rb'([0-9a-fA-F]{1,4})/([0-9a-fA-F]{1,4})/([0-9a-fA-F]{1,4})(?:\x07|\x1b\\)'
)
APPEARANCE = re.compile(rb'\x1b\[\?997;([12])n')
QUERIES = (b'\x1b[?996n\x1b]10;?\x1b\\\x1b]11;?\x1b\\'
           + b''.join(f'\x1b]4;{i};?\x1b\\'.encode() for i in range(16)))


def parse_replies(data):
    colours = {}
    for match in REPLY.finditer(data):
        key = ('foreground' if match[1] == b'10' else 'background'
               if match[1] == b'11' else f'palette.{int(match[2])}')
        components = [round(int(c, 16) * 255 / (16 ** len(c) - 1))
                      for c in match.group(3, 4, 5)]
        colours[key] = '#' + ''.join(f'{c:02x}' for c in components)
    reports = APPEARANCE.findall(data)
    theme = ('shady' if reports[-1] == b'1' else 'exposed') if reports else None
    return colours, theme


def query(fd, timeout=2):
    """Own this terminal briefly, restoring its input settings on all exits."""
    saved = termios.tcgetattr(fd)
    data = bytearray()
    try:
        # TCSANOW is intentional: unlike setraw's default, don't flush input.
        tty.setraw(fd, termios.TCSANOW)
        pending = QUERIES
        while pending:
            pending = pending[os.write(fd, pending):]
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            colours, theme = parse_replies(data)
            if len(colours) == 18 and theme:
                return colours, theme
            ready, _, _ = select.select([fd], [], [], max(0, deadline - time.monotonic()))
            if ready:
                chunk = os.read(fd, 4096)
                if not chunk:
                    break
                if b'\x03' in chunk:
                    raise KeyboardInterrupt
                data.extend(chunk)
        return parse_replies(data)
    finally:
        termios.tcsetattr(fd, termios.TCSANOW, saved)


def expected_colours(theme):
    text = (THEMES / theme).read_text()
    colours = dict(re.findall(r'^(foreground|background) = (#[0-9a-f]{6})$', text, re.M))
    colours.update({f'palette.{i}': colour for i, colour in
                    re.findall(r'^palette = (\d+)=(#[0-9a-f]{6})$', text, re.M)})
    if len(colours) != 18:
        raise ValueError(f'Expected foreground, background and 16 ANSI colours in {THEMES / theme}')
    return colours


def audit(colours, theme):
    return {key: {'expected': expected, 'actual': colours.get(key)}
            for key, expected in expected_colours(theme).items()
            if colours.get(key) != expected}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--theme', choices=['exposed', 'shady'], help='Override the reported appearance')
    parser.add_argument('--json', action='store_true', help='Print the complete colour evidence as JSON')
    args = parser.parse_args()
    try:
        fd = os.open('/dev/tty', os.O_RDWR | os.O_NOCTTY)
        try:
            colours, reported = query(fd)
        finally:
            os.close(fd)
    except (OSError, termios.error) as exc:
        print(f'Cannot query this terminal: {exc}', file=sys.stderr)
        return 2
    theme = args.theme or reported
    if not theme:
        print('No appearance report. Rerun with --theme exposed (light) or --theme shady (dark).', file=sys.stderr)
        return 2
    mismatches = audit(colours, theme)
    result = {'theme': theme, 'reportedTheme': reported, 'terminal': os.environ.get('TERM_PROGRAM'),
              'colours': colours, 'mismatches': mismatches}
    if args.json:
        print(json.dumps(result, indent=2))
    else:
        print(f'{"FAIL" if mismatches else "PASS"}: {len(colours)}/18 reported colours; '
              f'expected {theme}, reported appearance {reported or "unavailable"}')
        for key, values in mismatches.items():
            print(f'  {key}: expected {values["expected"]}, got {values["actual"] or "no reply"}')
        print('This tests reported colours, not rendered pixels or application truecolour output.')
    return 1 if mismatches else 0


if __name__ == '__main__':
    try:
        sys.exit(main())
    except KeyboardInterrupt:
        sys.exit(130)
