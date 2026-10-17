#!/usr/bin/env node
// Isolated, offline metadata/lifecycle test. Node 22.18+ strips type-only TS.
import assert from 'node:assert/strict';
import { mock } from 'node:test';
import appearanceSync from '../agent/extensions/appearance-sync.ts';

const events = new Map();
const originalHerdr = process.env.HERDR_ENV;
const originalTTY = Object.getOwnPropertyDescriptor(process.stdin, 'isTTY');
const baseline = process.stdin.listenerCount('data');
let observed = [];
const capture = (chunk) => observed.push(chunk.toString());
const start = (mode = 'tui') => events.get('session_start')({}, { mode });
const stop = () => events.get('session_shutdown')({});
const emit = (data) => process.stdin.emit('data', Buffer.from(data));
const dark = '\x1b[?997;1n', light = '\x1b[?997;2n';

try {
  appearanceSync({ on: (name, handler) => events.set(name, handler) });
  assert.equal(process.stdin.listenerCount('data'), baseline, 'factory has no side effects');
  Object.defineProperty(process.stdin, 'isTTY', { value: true, configurable: true });
  delete process.env.HERDR_ENV;
  start();
  assert.equal(process.stdin.listenerCount('data'), baseline, 'direct terminals unchanged');
  process.env.HERDR_ENV = '1';
  for (const mode of ['rpc', 'print', 'json']) {
    start(mode);
    assert.equal(process.stdin.listenerCount('data'), baseline, `${mode} has no stdin observer`);
  }
  mock.timers.enable({ apis: ['setTimeout'] });
  process.stdin.on('data', capture);
  start();
  assert.equal(process.stdin.listenerCount('data'), baseline + 2);
  emit(dark);
  mock.timers.tick(250);
  mock.timers.tick(750);
  assert.deepEqual(observed, [dark, dark, dark], 'two bounded retries, no recursive retry loop');
  mock.timers.tick(5000);
  assert.equal(observed.length, 3);

  observed = [];
  emit(dark);
  mock.timers.tick(100);
  emit(light);
  mock.timers.tick(250);
  mock.timers.tick(750);
  assert.deepEqual(observed, [dark, light, light, light], 'new appearance cancels old retries');

  observed = [];
  emit('\x1b[?99');
  emit('7;1n');
  mock.timers.tick(250);
  mock.timers.tick(750);
  assert.deepEqual(observed, ['\x1b[?99', '7;1n', dark, dark], 'fragmented reports work');

  observed = [];
  emit('ordinary input');
  emit('\x1b[200~' + dark);
  emit(light + '\x1b[201~');
  mock.timers.tick(2000);
  assert.equal(observed.length, 3, 'normal and bracketed-pasted input is untouched, not replayed');

  observed = [];
  emit(dark);
  stop();
  mock.timers.tick(2000);
  assert.deepEqual(observed, [dark], 'shutdown cancels pending retries');
  assert.equal(process.stdin.listenerCount('data'), baseline + 1, 'observer removed');
  start();
  start();
  assert.equal(process.stdin.listenerCount('data'), baseline + 2, 'session replacement cannot stack observers');
  stop();
  stop();
  assert.equal(process.stdin.listenerCount('data'), baseline + 1, 'cleanup is idempotent');
  console.log('PASS appearance-sync: scoped observer, bounded/debounced retries, fragments, paste/input preservation, lifecycle cleanup');
} finally {
  stop();
  process.stdin.off('data', capture);
  mock.timers.reset();
  if (originalTTY) Object.defineProperty(process.stdin, 'isTTY', originalTTY);
  else delete process.stdin.isTTY;
  if (originalHerdr === undefined) delete process.env.HERDR_ENV;
  else process.env.HERDR_ENV = originalHerdr;
}
