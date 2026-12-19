// Manual check (not run by sbt): node test/js/netprobe-check.js
'use strict';
const fs = require('fs');
const path = require('path');
const vm = require('vm');
const assert = require('assert');

const root = path.join(__dirname, '..', '..');
const mainJs = fs.readFileSync(path.join(root, 'app/assets/js/main.js'), 'utf8');

function makeTimerStubs() {
  let nextId = 1;
  const timers = new Map();
  return {
    timers,
    setTimeout: (fn, ms) => {
      const id = nextId++;
      timers.set(id, { fn, ms, cleared: false });
      return id;
    },
    clearTimeout: (id) => {
      const entry = timers.get(id);
      if (entry) entry.cleared = true;
      timers.delete(id);
    },
    fireAll: () => {
      const entries = Array.from(timers.values());
      timers.clear();
      entries.forEach((e) => { if (!e.cleared) e.fn(); });
    }
  };
}

function makeCtx(extra) {
  const ctx = Object.assign({ Date, Math, JSON, String, Number, Array, Object }, extra);
  vm.createContext(ctx);
  vm.runInContext(mainJs, ctx);
  return ctx;
}

// 1. Pure qfShouldReportNetProbe rules
{
  const ctx = makeCtx({});
  const cfg = { submitStaleSec: 60, heartbeatSec: 900 };

  // First report (no prevState) -> always true
  assert.strictEqual(ctx.qfShouldReportNetProbe('init', null, ['yandex'], 10000, cfg), true);
  assert.strictEqual(ctx.qfShouldReportNetProbe('periodic', undefined, [], 10000, cfg), true);

  // post_submit -> always true even if unchanged and immediate
  assert.strictEqual(ctx.qfShouldReportNetProbe('post_submit', { reportedAt: 10000, reachable: ['yandex'] }, ['yandex'], 10001, cfg), true);

  // Unchanged within stale/heartbeat -> false
  assert.strictEqual(ctx.qfShouldReportNetProbe('periodic', { reportedAt: 10000, reachable: ['yandex'] }, ['yandex'], 50000, cfg), false);
  assert.strictEqual(ctx.qfShouldReportNetProbe('submit_page', { reportedAt: 10000, reachable: ['yandex'] }, ['yandex'], 69999, cfg), false);

  // submit_page after submitStaleSec -> true
  assert.strictEqual(ctx.qfShouldReportNetProbe('submit_page', { reportedAt: 10000, reachable: ['yandex'] }, ['yandex'], 70000, cfg), true);

  // Unchanged after heartbeatSec -> true
  assert.strictEqual(ctx.qfShouldReportNetProbe('periodic', { reportedAt: 10000, reachable: ['yandex'] }, ['yandex'], 910000, cfg), true);

  // Reachability transition -> true immediately
  assert.strictEqual(ctx.qfShouldReportNetProbe('periodic', { reportedAt: 10000, reachable: ['yandex'] }, ['google', 'yandex'], 10001, cfg), true);
  assert.strictEqual(ctx.qfShouldReportNetProbe('visible', { reportedAt: 10000, reachable: ['yandex'] }, [], 10001, cfg), true);
}

// 2. qfProbeImage: minWidth, expectedWidth, cacheBust, error, timeout
{
  const timers = makeTimerStubs();
  const created = [];
  function FakeImage() {
    this.src = '';
    this.naturalWidth = 0;
    this.onload = null;
    this.onerror = null;
    this.referrerPolicy = '';
    created.push(this);
  }
  const ctx = makeCtx({ Image: FakeImage, setTimeout: timers.setTimeout, clearTimeout: timers.clearTimeout });

  // Succeeds when naturalWidth >= minWidth and cacheBust appends ?_=
  let res = null;
  ctx.qfProbeImage({ id: 'y', url: 'https://yandex.ru/favicon.ico', minWidth: 16, cacheBust: true }, 4000, (ok) => { res = ok; });
  const img1 = created[0];
  assert.strictEqual(img1.referrerPolicy, 'no-referrer');
  assert(img1.src.startsWith('https://yandex.ru/favicon.ico?_='));
  img1.naturalWidth = 16;
  img1.onload();
  assert.strictEqual(res, true);
  assert.strictEqual(timers.timers.size, 0);

  // Fails when naturalWidth < minWidth (e.g. 1x1 stub)
  res = null;
  ctx.qfProbeImage({ id: 'y', url: 'https://yandex.ru/favicon.ico?v=1', minWidth: 16, cacheBust: true }, 4000, (ok) => { res = ok; });
  const img2 = created[1];
  assert(img2.src.startsWith('https://yandex.ru/favicon.ico?v=1&_='));
  img2.naturalWidth = 1;
  img2.onload();
  assert.strictEqual(res, false);

  // expectedWidth must match exactly
  res = null;
  ctx.qfProbeImage({ id: 'e', url: 'https://example.org/p.png', minWidth: 1, expectedWidth: 32, cacheBust: false }, 4000, (ok) => { res = ok; });
  const img3 = created[2];
  assert.strictEqual(img3.src, 'https://example.org/p.png');
  img3.naturalWidth = 16;
  img3.onload();
  assert.strictEqual(res, false);

  res = null;
  ctx.qfProbeImage({ id: 'e2', url: 'https://example.org/p.png', minWidth: 1, expectedWidth: 32, cacheBust: false }, 4000, (ok) => { res = ok; });
  const img4 = created[3];
  img4.naturalWidth = 32;
  img4.onload();
  assert.strictEqual(res, true);

  // Timeout clears handlers, resets src, reports false once
  let calls = 0;
  res = null;
  ctx.qfProbeImage({ id: 't', url: 'https://slow.example/a.ico', minWidth: 16 }, 1000, (ok) => { calls++; res = ok; });
  const img5 = created[4];
  timers.fireAll();
  assert.strictEqual(res, false);
  assert.strictEqual(calls, 1);
  assert.strictEqual(img5.src, '');
  assert.strictEqual(img5.onload, null);
  assert.strictEqual(img5.onerror, null);
}

// 3. qfProbeCors: ok + expectBody, mismatch, abort on timeout
async function testCors() {
  const timers = makeTimerStubs();
  let aborted = 0;
  let lastCall = null;
  function FakeAbortController() {
    this.signal = { aborted: false };
    this.abort = () => { aborted++; this.signal.aborted = true; };
  }
  const fetchImpl = (url, opts) => {
    lastCall = { url, opts };
    if (url.includes('good')) {
      return Promise.resolve({ ok: true, text: () => Promise.resolve('{"ok":true}') });
    }
    if (url.includes('badbody')) {
      return Promise.resolve({ ok: true, text: () => Promise.resolve('<html>captive</html>') });
    }
    if (url.includes('http500')) {
      return Promise.resolve({ ok: false, text: () => Promise.resolve('{"ok":true}') });
    }
    return new Promise(() => {}); // hangs until timeout
  };
  const ctx = makeCtx({
    fetch: fetchImpl,
    AbortController: FakeAbortController,
    setTimeout: timers.setTimeout,
    clearTimeout: timers.clearTimeout
  });

  const runCors = (target, ms) => new Promise((resolve) => ctx.qfProbeCors(target, ms, resolve));

  assert.strictEqual(await runCors({ id: 'c1', url: 'https://good.example/probe.json', expectBody: '"ok":true', cacheBust: false }, 2000), true);
  assert.strictEqual(lastCall.url, 'https://good.example/probe.json');
  assert.strictEqual(lastCall.opts.mode, 'cors');
  assert.strictEqual(lastCall.opts.credentials, 'omit');
  assert.strictEqual(lastCall.opts.cache, 'no-store');
  assert.strictEqual(lastCall.opts.referrerPolicy, 'no-referrer');

  assert.strictEqual(await runCors({ id: 'c2', url: 'https://badbody.example/probe.json', expectBody: '"ok":true', cacheBust: false }, 2000), false);
  assert.strictEqual(await runCors({ id: 'c3', url: 'https://http500.example/probe.json', expectBody: '"ok":true', cacheBust: false }, 2000), false);

  const timeoutPromise = runCors({ id: 'c4', url: 'https://hang.example/probe.json', cacheBust: false }, 500);
  timers.fireAll();
  assert.strictEqual(await timeoutPromise, false);
  assert.strictEqual(aborted, 1);

  console.log('netprobe-check: OK');
}

// 4. qfStartNetProbe posts post_submit payload with X-Requested-With header
function testStartNetProbe() {
  const storage = new Map();
  const posts = [];
  const listeners = {};
  const FakeImage = function() {
    const self = this;
    Object.defineProperty(this, 'src', {
      set: (v) => {
        if (!v) return;
        if (v.includes('yandex')) {
          self.naturalWidth = 16;
          if (self.onload) self.onload();
        } else {
          if (self.onerror) self.onerror();
        }
      },
      get: () => ''
    });
  };
  const ctx = makeCtx({
    window: { addEventListener: (ev, fn) => { listeners['win:' + ev] = fn; } },
    document: { hidden: false, addEventListener: (ev, fn) => { listeners['doc:' + ev] = fn; } },
    navigator: { onLine: true },
    sessionStorage: {
      getItem: (k) => (storage.has(k) ? storage.get(k) : null),
      setItem: (k, v) => storage.set(k, v)
    },
    Image: FakeImage,
    setInterval: () => 1,
    setTimeout: () => 1,
    clearTimeout: () => {},
    fetch: (url, opts) => {
      posts.push({ url, opts });
      return Promise.resolve({ ok: true });
    }
  });

  ctx.qfStartNetProbe({
    postUrl: '/telemetry/net',
    submitId: 77,
    isSubmitPage: false,
    timeoutMs: 3000,
    intervalSec: 240,
    heartbeatSec: 900,
    submitStaleSec: 60,
    targets: [
      { id: 'yandex', kind: 'img', url: 'https://yandex.ru/favicon.ico', minWidth: 16 },
      { id: 'google', kind: 'img', url: 'https://www.google.com/favicon.ico', minWidth: 16 }
    ]
  });

  assert.strictEqual(posts.length, 1);
  assert.strictEqual(posts[0].url, '/telemetry/net');
  assert.strictEqual(posts[0].opts.method, 'POST');
  assert.strictEqual(posts[0].opts.keepalive, true);
  assert.strictEqual(posts[0].opts.headers['X-Requested-With'], 'XMLHttpRequest');
  const body = JSON.parse(posts[0].opts.body);
  assert.strictEqual(body.trigger, 'post_submit');
  assert.strictEqual(body.submitId, 77);
  assert.deepStrictEqual(body.reachable, ['yandex']);
  assert.deepStrictEqual(body.blocked, ['google']);
  assert(storage.has('qf_net_probe_state'));
}

testStartNetProbe();
testCors().catch((err) => {
  console.error(err);
  process.exit(1);
});
