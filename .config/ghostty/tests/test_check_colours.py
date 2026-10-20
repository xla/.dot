"""Offline tests: all terminal I/O uses owned PTYs, never the caller's terminal."""
import importlib.util
import os
from pathlib import Path
import pty
import select
import termios
import threading
import unittest
from unittest import mock

SPEC = importlib.util.spec_from_file_location('check_colours', Path(__file__).parents[1] / 'check-colours.py')
probe = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(probe)


def replies(theme):
    result = b'\x1b[?997;' + (b'2' if theme == 'exposed' else b'1') + b'n'
    for key, colour in probe.expected_colours(theme).items():
        number = '10' if key == 'foreground' else '11' if key == 'background' else '4;' + key.split('.')[1]
        rgb = '/'.join(colour[i:i + 2] * 2 for i in (1, 3, 5))
        result += f'\x1b]{number};rgb:{rgb}\x1b\\'.encode()
    return result


class ColourProbeTests(unittest.TestCase):
    def assert_input_restored(self, fd, before):
        after = termios.tcgetattr(fd)
        before = before.copy()
        # macOS sets PENDIN when canonical mode resumes to reprocess pending
        # input. It is kernel-managed state, not a changed input preference.
        # Don't flush input or clear that state just to satisfy an equality test.
        after[3] &= ~getattr(termios, 'PENDIN', 0)
        before[3] &= ~getattr(termios, 'PENDIN', 0)
        self.assertEqual(after, before)

    def test_real_palettes_and_negative_control(self):
        self.assertEqual(probe.expected_colours('exposed')['foreground'], '#303030')
        self.assertEqual(probe.expected_colours('shady')['palette.1'], '#b03060')
        for theme in ['exposed', 'shady']:
            with self.subTest(theme=theme):
                colours, appearance = probe.parse_replies(replies(theme))
                self.assertEqual(appearance, theme)
                self.assertEqual(probe.audit(colours, theme), {})
                colours['palette.1'] = '#123456'
                self.assertEqual(set(probe.audit(colours, theme)), {'palette.1'})

    def test_bel_and_variable_precision_rgb(self):
        colours, appearance = probe.parse_replies(b'\x1b]10;rgb:f/80/0000\x07\x1b[?997;2n')
        self.assertEqual(colours, {'foreground': '#ff8000'})
        self.assertEqual(appearance, 'exposed')
        colours, _ = probe.parse_replies(b'\x1b]11;rgb:0000/0000/0000\x1b')
        self.assertEqual(colours, {})

    def test_fragmented_pty_replies_and_exact_input_restoration(self):
        for theme in ['exposed', 'shady']:
            with self.subTest(theme=theme):
                master, slave = pty.openpty()
                before = termios.tcgetattr(slave)
                sent, errors = bytearray(), []

                def terminal():
                    try:
                        while len(sent) < len(probe.QUERIES):
                            if not select.select([master], [], [], 1)[0]:
                                raise RuntimeError('Timed out waiting for colour queries')
                            sent.extend(os.read(master, 4096))
                        # Tiny chunks exercise assembling split escape sequences.
                        data = replies(theme)
                        for i in range(0, len(data), 3):
                            os.write(master, data[i:i + 3])
                    except Exception as exc:
                        errors.append(exc)

                worker = threading.Thread(target=terminal, daemon=True)
                worker.start()
                try:
                    colours, reported = probe.query(slave, timeout=1)
                    worker.join(timeout=2)
                    self.assertFalse(worker.is_alive())
                    self.assertFalse(errors, errors)
                    self.assertEqual(bytes(sent), probe.QUERIES)
                    self.assertEqual(reported, theme)
                    self.assertEqual(probe.audit(colours, theme), {})
                    self.assert_input_restored(slave, before)
                    # All traffic is queries: no colour setters, mode changes or reloads.
                    self.assertEqual(bytes(sent).count(b'?'), 19)
                    self.assertNotIn(b'2031', sent)
                finally:
                    os.close(master)
                    os.close(slave)

    def test_timeout_restores_input_settings(self):
        master, slave = pty.openpty()
        before = termios.tcgetattr(slave)
        try:
            self.assertEqual(probe.query(slave, timeout=.01), ({}, None))
            self.assert_input_restored(slave, before)
        finally:
            os.close(master)
            os.close(slave)

    def test_exception_and_ctrl_c_restore_input_settings(self):
        for error in [OSError('deliberate write failure'), KeyboardInterrupt()]:
            master, slave = pty.openpty()
            before = termios.tcgetattr(slave)
            try:
                with mock.patch.object(probe.os, 'write', side_effect=error):
                    with self.assertRaises(type(error)):
                        probe.query(slave, timeout=.01)
                self.assert_input_restored(slave, before)
            finally:
                os.close(master)
                os.close(slave)

    def test_missing_colours_are_not_a_pass(self):
        self.assertEqual(len(probe.audit({}, 'exposed')), 18)
        self.assertTrue(probe.audit(probe.expected_colours('exposed'), 'shady'))


if __name__ == '__main__':
    unittest.main()
