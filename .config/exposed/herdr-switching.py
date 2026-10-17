#!/usr/bin/env python3
"""Real Herdr client/server → Pi appearance regression in a private named session.
Emulates a host notification arriving 80 ms before its refreshed OSC colors.
No system appearance changes or access/control of the user's Herdr session.
Use --expect-stale for the unmodified-Pi negative control; --extension PATH for a fix.
"""
import argparse
import fcntl
import importlib.util
import json
import os
from pathlib import Path
import pty
import select
import shlex
import struct
import subprocess
import sys
import tempfile
import termios
import time

ROOT = Path(__file__).resolve().parents[2]
sys.dont_write_bytecode = True
spec = importlib.util.spec_from_file_location('terminal_probe', ROOT / '.config/exposed/terminal-switching.py')
probe = importlib.util.module_from_spec(spec)
spec.loader.exec_module(probe)
args = argparse.ArgumentParser(description=__doc__)
args.add_argument('--expect-stale', action='store_true')
args.add_argument('--extension', type=Path)
args.add_argument('--fixed-theme', choices=['exposed', 'shady'], help='Verify a manual CLI theme stays fixed')
args = args.parse_args()
assert not (args.expect_stale and args.fixed_theme)


def rgb(index, mode):
    if index < 16:
        path = ROOT / f'.config/ghostty/themes/{"exposed" if mode == "light" else "shady"}'
        for line in path.read_text().splitlines():
            if line.startswith(f'palette = {index}='):
                return line.split('=')[-1].lstrip('#')
        raise AssertionError(index)
    if index >= 232:
        values = [8 + 10 * (index - 232)] * 3
    else:
        n, cube = index - 16, [0, 95, 135, 175, 215, 255]
        values = [cube[n // 36], cube[n // 6 % 6], cube[n % 6]]
    return ''.join(f'{v:02x}' for v in values)


def osc_rgb(hex):
    return '/'.join(hex[i:i+2] * 2 for i in (0, 2, 4)).encode()


with tempfile.TemporaryDirectory(prefix='exposed-herdr-', dir='/tmp') as directory:
    root = Path(directory)
    config = root / 'conf/herdr'
    config.mkdir(parents=True)
    (config / 'config.toml').write_text((ROOT / '.config/herdr/config.toml').read_text())
    agent = root / 'agent'
    (agent / 'themes').mkdir(parents=True)
    for name in ['exposed', 'shady']:
        (agent / 'themes' / f'{name}.json').symlink_to(ROOT / f'.pi/agent/themes/{name}.json')
    (agent / 'settings.json').write_text(json.dumps({'theme': 'exposed/shady', 'quietStartup': True, 'packages': []}))
    extension = root / 'probe.ts'
    extension.write_text(probe.PROBE)
    state = root / 'pi.json'
    env = {k: v for k, v in os.environ.items() if not k.startswith('HERDR_') and k not in ['PI_SESSION_ID', 'PI_SESSION_FILE']}
    env.update(XDG_CONFIG_HOME=str(root / 'conf'), XDG_STATE_HOME=str(root / 'state'),
               HERDR_CONFIG_PATH=str(config / 'config.toml'), PI_CODING_AGENT_DIR=str(agent),
               EXPOSED_PROBE_FILE=str(state), TERM='xterm-256color', COLORTERM='truecolor', PI_OFFLINE='1')
    prefix = ['herdr', '--session', 'exposed-' + root.name.rsplit('-', 1)[-1]]
    def api(*argv):
        return subprocess.run([*prefix, *argv], env=env, capture_output=True, text=True, timeout=5)
    master, slave = pty.openpty()
    fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack('HHHH', 40, 160, 0, 0))
    client = subprocess.Popen(prefix, stdin=slave, stdout=slave, stderr=slave, cwd=root,
                              env=env, start_new_session=True)
    os.close(slave)
    mode, observed, buffer = 'light', [], b''
    queue, transcript = [], bytearray()
    # Let the client's initial host-color negotiation finish BEFORE starting
    # Pi. Delay only transition replies, not startup discovery.
    launched, next_api, transition_at = False, time.monotonic() + 1, None
    settled_at = time.monotonic() + 1.2
    last_state = None
    color_queries = 0
    deadline = time.monotonic() + 35
    try:
        while time.monotonic() < deadline:
            if client.poll() is not None:
                raise AssertionError(f'Private Herdr client exited {client.returncode}: {transcript[-1000:]!r}')
            if select.select([master], [], [], .01)[0]:
                data = os.read(master, 65536)
                buffer += data
                transcript.extend(data)
                while match := probe.QUERY.search(buffer):
                    if match[1] in [b'10', b'11']:
                        color = '303030' if match[1] == b'10' else 'ffffff'
                        if mode == 'dark': color = 'ffffff' if match[1] == b'10' else '000000'
                        answer = b'\x1b]' + match[1] + b';rgb:' + osc_rgb(color) + b'\x1b\\'
                        color_queries += 1
                    elif match[3] is not None:
                        answer = b'\x1b]4;' + match[3] + b';rgb:' + osc_rgb(rgb(int(match[3]), mode)) + b'\x1b\\'
                    elif match[0] == b'\x1b[?2031$p': answer = b'\x1b[?2031;2$y'
                    elif match[0] in [b'\x1b[c', b'\x1b[0c']: answer = b'\x1b[?62;22c'
                    else: answer = b'\x1b[?997;' + (b'2' if mode == 'light' else b'1') + b'n'
                    # Ordered host replies, delayed behind the appearance event.
                    # Herdr queries the real host asynchronously; Pi queries its VT.
                    queue.append((time.monotonic() + (.08 if transition_at is not None else 0), answer))
                    buffer = buffer[match.end():]
                buffer = buffer[-4096:]
            now = time.monotonic()
            while queue and queue[0][0] <= now:
                os.write(master, queue.pop(0)[1])
            if not launched and now >= next_api and color_queries >= 2 and not queue:
                next_api = now + .5
                result = api('api', 'snapshot')
                if result.returncode == 0:
                    snapshot = json.loads(result.stdout)['result']['snapshot']
                    pane = snapshot.get('focused_pane_id')
                    if pane:
                        command = ['env', f'PI_CODING_AGENT_DIR={agent}', f'EXPOSED_PROBE_FILE={state}', 'PI_OFFLINE=1',
                                   'pi', '--no-approve', '--no-extensions', '--no-skills', '--no-prompt-templates', '--no-context-files',
                                   '--extension', str(extension), '--provider', 'exposed-probe', '--model', 'idle', '--thinking', 'off']
                        if args.extension: command += ['--extension', str(args.extension.resolve())]
                        if args.fixed_theme: command += ['--use-theme', args.fixed_theme]
                        result = api('pane', 'run', pane, shlex.join(command))
                        assert result.returncode == 0, result.stderr
                        launched = True
            if state.exists():
                try:
                    last_state = json.loads(state.read_text())
                    current = last_state['theme']
                except json.JSONDecodeError: continue
                expected = [args.fixed_theme] * 3 if args.fixed_theme else ['exposed', 'shady', 'exposed']
                if current == expected[len(observed)] and now >= settled_at:
                    observed.append(current)
                    if len(observed) == 3: break
                    mode = 'dark' if len(observed) == 1 else 'light'
                    transition_at = time.monotonic()
                    settled_at = transition_at + 1.2
                    # Exactly one notice per transition. Repeated notices would
                    # mask the race this regression is intended to reproduce.
                    os.write(master, b'\x1b[?997;' + (b'1' if mode == 'dark' else b'2') + b'n')
                if args.expect_stale and len(observed) == 1 and now - transition_at > 2:
                    assert current == 'exposed'
                    print('PASS negative control: real Herdr notification/palette race leaves Pi on Exposed after switching the host to dark', flush=True)
                    break
        else:
            raise AssertionError(f'Timed out: launched={launched}, observed={observed}, state={last_state}, host queries={color_queries}, trace={transcript[-1000:]!r}')
        assert json.loads((agent / 'settings.json').read_text())['theme'] == 'exposed/shady', 'Saved auto setting changed'
        if not args.expect_stale:
            expected = [args.fixed_theme] * 3 if args.fixed_theme else ['exposed', 'shady', 'exposed']
            assert observed == expected, observed
            print(f'PASS real Herdr client/server → Pi: {observed}; no reload, saved auto setting unchanged; {color_queries} host color queries', flush=True)
        else:
            assert observed == ['exposed'], f'Negative control did not reproduce the failure: {observed}'
    finally:
        # Every command below is explicitly scoped to the PRIVATE named session.
        assert env['XDG_CONFIG_HOME'].startswith('/tmp/exposed-herdr-')
        stopped = api('server', 'stop')
        assert stopped.returncode == 0, f'Private server cleanup failed: {stopped.stderr}'
        # Server shutdown closes the client connection and its pane PTYs. Allow
        # the client to exit normally; process-group signalling can be denied.
        client.wait(timeout=5)
        os.close(master)
