import { test, expect } from '@playwright/test';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';
import * as vm from 'node:vm';

// What the browser code does with a failure or an answer it cannot read: says so on the console and goes on. The
// scripts run in node against a browser whose storage, network and DOM refuse; a template's inline functions are read
// out of the template by name.

const ASSETS = join(__dirname, '../../web/src/main/assets/js');
const VIEWS = join(__dirname, '../../web/src/main/twirl/views');
const asset = (name: string) => readFileSync(join(ASSETS, name), 'utf8');
const view = (name: string) => readFileSync(join(VIEWS, name), 'utf8');

// The source of the function `name` in `template`, its braces matched.
function functionSource(template: string, name: string): string {
  const head = new RegExp(`(async )?function ${name}\\(`).exec(view(template));
  if (!head) throw new Error(`no function ${name} in ${template}`);
  const text = view(template).slice(head.index);
  let depth = 0;
  for (let i = text.indexOf('{'); i < text.length; i++) {
    if (text[i] === '{') depth++;
    else if (text[i] === '}' && --depth === 0) return text.slice(0, i + 1);
  }
  throw new Error(`unclosed function ${name} in ${template}`);
}
const functions = (template: string, ...names: string[]) => names.map(n => functionSource(template, n)).join('\n');

const refuse = () => { throw new Error('refused'); };
const offline = () => Promise.reject(new Error('offline'));
const refusingStorage = () => ({ k1: '1', getItem: refuse, setItem: refuse, removeItem: refuse });
const quietDocument = () => ({
  cookie: '', hidden: false,
  addEventListener: () => {}, getElementById: () => null, querySelector: () => null, querySelectorAll: () => [],
});

// A context running `source` as a page script, with `globals` on it; `warned` is what it said on the console.
function page(source: string, globals: Record<string, unknown> = {}) {
  const warned: string[] = [];
  const context = vm.createContext({
    console: { warn: (message: unknown) => warned.push(String(message)) },
    URL, URLSearchParams, setTimeout, clearTimeout, setInterval: () => 0,
    document: quietDocument(), localStorage: refusingStorage(), sessionStorage: refusingStorage(),
    window: { addEventListener: () => {}, location: { href: 'https://kinowo.net/', origin: 'https://kinowo.net' } },
    ...globals,
  });
  vm.runInContext(source, context);
  return { warned, run: (code: string) => vm.runInContext(code, context) };
}

test.describe('a failure is said, not swallowed', { tag: '@agnostic' }, () => {
  test('a browser refusing storage is said at every read and write', () => {
    const { warned, run } = page(asset('shared/local-store.js'));
    for (const call of [
      "readStoredJson('k', decodeNames)", "storeJson('k', [])", "readStoredFlag('k')", "storeFlag('k', '1')",
      "forgetStored('k')", "forgetStoredWithPrefix('k')", "readSessionFlag('k')", "storeSessionFlag('k', '1')",
      "forgetSessionFlag('k')",
    ]) {
      const before = warned.length;
      run(call);
      expect(warned.length, call).toBeGreaterThan(before);
    }
    const language = page(asset('language-store.js'));
    language.run("readStoredLanguage(); storeLanguage('en')");
    expect(language.warned).toHaveLength(2);
  });

  test('a stored list is read as a list of names, and anything else is no list', () => {
    const stored: Record<string, string> = { names: '["a",1,"b"]', object: '{"a":1}' };
    const { warned, run } = page(asset('shared/local-store.js'), {
      localStorage: { getItem: (k: string) => stored[k] ?? null, setItem: () => {}, removeItem: () => {} },
    });
    expect(run("readStoredJson('names', decodeNames)")).toEqual(['a', 'b']);
    expect(run("readStoredJson('object', decodeNames)")).toBeNull();
    expect(warned).toHaveLength(1);
  });

  test('a session question the network drops is said', async () => {
    const { warned, run } = page(asset('shared/auth.js'), {
      HAS_OAUTH_PROVIDERS: true, pageState: {}, mountPrefix: () => '', sendRequest: offline,
    });
    await run('hydrateAuth()');
    run("document.querySelector = () => ({ action: 'https://kinowo.net/auth/logout' }); verifySessionOnReturn()");
    await expect.poll(() => warned.length).toBe(2);
    expect(run('decodeMe({ displayName: 7, email: "a@b.c" })')).toEqual({ displayName: '', email: 'a@b.c', avatarUrl: '' });
  });

  test('a language pick the network drops, and an account language it cannot fetch, are said', async () => {
    const { warned, run } = page(asset('shared/language-sync.js'), {
      readStoredFlag: (k: string) => (k === 'kinowo_lang' ? 'en' : null), storeFlag: () => {}, forgetStored: () => {},
      isLoggedIn: () => true, mountPrefix: () => '', sendRequest: offline, pageState: { languagePush: Promise.resolve() },
    });
    await run('pushStateToServer()');
    await run('reconcileLanguage()');
    expect(warned).toHaveLength(2);
    expect(run('decodeAccountLanguage({ language: 3 })')).toBe('');
  });

  test('a hidden-films write or read the network drops, and an unreadable answer, are said', async () => {
    const source = asset('shared/local-store.js') + asset('shared/hidden-films-sync.js');
    const { warned, run } = page(source, {
      localStorage: { getItem: () => null, setItem: () => {}, removeItem: () => {} },
      pageState: { hiddenFilmsEdits: {}, hiddenFilmsWrites: {} }, mountPrefix: () => '', sendRequest: offline,
      accountWriteRoute: () => 'send', isLoggedIn: () => true, sessionUnconfirmed: () => false,
    });
    await run("_writeHiddenFilms('PUT', 'pl', 'Matrix')");
    await run("_syncHiddenFilms('pl', 0)");
    expect(await run('_answeredHiddenFilms({ json: async () => { throw new Error("not JSON"); } })')).toBeNull();
    expect(warned).toHaveLength(3);
    expect(run('decodeHiddenFilms({})')).toEqual([]);
  });

  test('the image tracker says an unreadable image address and a batch it could not send', () => {
    const listeners: Record<string, (ev?: unknown) => void> = {};
    const window = { addEventListener: (type: string, f: () => void) => { listeners[type] = f; }, location: { href: 'https://kinowo.net/' } };
    const { warned, run } = page(asset('shared/image-uptime.js'), { window, sendBeaconJson: refuse, mountPrefix: () => '' });
    expect(run("window._imgOriginHost('http://[')")).toBe('unknown');
    expect(warned.length).toBeGreaterThan(0);
    const before = warned.length;
    run("window._peekImgEvents().push({})");
    listeners.pagehide();
    expect(warned.length).toBe(before + 1);
  });

  test('a refused copy and an unreadable language pack are said', () => {
    const area = { style: {}, select: () => {} };
    const copy = page(asset('shared/filter-url.js'), {
      navigator: {}, document: { ...quietDocument(), createElement: () => area, body: { appendChild: () => {}, removeChild: () => {} }, execCommand: refuse },
      history: {}, pageState: {},
    });
    copy.run("copyToClipboard('x', () => {})");
    expect(copy.warned).toHaveLength(1);
    const packs = page(asset('i18n.js'), {
      document: { ...quietDocument(), getElementById: () => ({ textContent: '{' }), documentElement: {}, readyState: 'loading' },
      readStoredLanguage: () => null, storeLanguage: () => {},
    });
    expect(packs.warned).toHaveLength(1);
  });

  test("the app banner's stamps and a picker's unreadable address or pane are said", async () => {
    const banner = page(functions('_appBanner.scala.html', 'get', 'set'));
    banner.run("get('k'); set('k', '1')");
    expect(banner.warned).toHaveLength(2);
    const address = page(functions('_landingScript.scala.html', 'sameOriginAs'));
    expect(address.run("sameOriginAs('http://[')")).toBe(false);
    expect(address.warned).toHaveLength(1);
    const element = { addEventListener: () => {} };
    const picker = page(functions('_landingScript.scala.html', 'initPicker'), {
      OPENING_COUNTRY: 'pl', PICKER_PANE_URLS: { de: '/pane' }, loadPane: offline, renderPickerBody: () => {},
      searchResults: () => element, document: { ...quietDocument(), getElementById: () => element },
    });
    picker.run('initPicker()');
    await expect.poll(() => picker.warned.length).toBe(1);
  });

  test('a referrer, a live feed or a clipboard the page cannot use is said', async () => {
    const referrer = page(functions('film.scala.html', 'sameOriginReferrer'), { document: { referrer: 'not a url' } });
    expect(referrer.run('sameOriginReferrer()')).toBeNull();
    expect(referrer.warned).toHaveLength(1);

    const frames = page(functions('debugCorpus.scala.html', 'bufferSseFrame', 'decodeFrame'), { scheduleSseFlush: () => {} });
    frames.run("var state = { moviePending: new Map() }; bufferSseFrame(state, '{'); bufferSseFrame(state, '{\"type\":\"delete\",\"id\":\"7\"}')");
    expect(frames.warned).toHaveLength(1);
    expect(frames.run("Array.from(state.moviePending)")).toEqual([['7', null]]);
    expect(frames.run("decodeFrame({ type: 'upsert', id: '7' })")).toBeNull();

    const table = { tBodies: [{ querySelectorAll: () => [] }], querySelectorAll: () => [] };
    const live = page(functions('debugCorpus.scala.html', 'init'), {
      document: { ...quietDocument(), getElementById: (id: string) => (id === 't' ? table : { focus: () => {} }) },
      wireExpandableTable: () => ({}), openEventStream: refuse,
    });
    live.run('init()');
    expect(live.warned).toHaveLength(1);

    const uptime = page(functions('uptime.scala.html', 'decodeBatch'));
    expect(uptime.run('decodeBatch({})')).toEqual([]);
    expect(uptime.warned).toHaveLength(1);

    const clicks: Record<string, () => Promise<void>> = {};
    const element = { style: {}, select: () => {}, addEventListener: () => {}, querySelector: () => ({}), insertBefore: () => {} };
    const script = [...view('_tunePanel.scala.html').matchAll(/<script>([\s\S]*?)<\/script>/g)][1][1];
    const tune = page(script, {
      window: { TUNE_CONTROLS: [] }, navigator: { clipboard: { writeText: offline } },
      document: { ...quietDocument(), getElementById: (id: string) => (id === 'copyBtn' ? { addEventListener: (_: string, f: () => Promise<void>) => { clicks.copy = f; } } : element) },
    });
    await clicks.copy();
    expect(tune.warned).toHaveLength(1);
  });

  test('an admin answer that does not read is a failure, not a half-drawn page', async () => {
    const knobs = page(functions('admin/envConfig.scala.html', 'load', 'decodeKnobs', 'errorOf', 'decodeError'), {
      setStatus: () => {}, refresh: offline,
    });
    await knobs.run('load()');
    expect(await knobs.run('errorOf({ json: async () => { throw new Error("not JSON"); } })')).toBe('');
    expect(knobs.warned).toHaveLength(2);
    expect(() => knobs.run('decodeKnobs({})')).toThrow('no knobs');

    const staging = page(functions('admin/identityStaging.scala.html', 'decodeStaging'));
    expect(() => staging.run('decodeStaging({ now: 1 })')).toThrow('not a staging answer');

    const tasks = page(functions('tasks.scala.html', 'decodeSnapshot', 'decodeRun'));
    expect(tasks.run('decodeSnapshot({ now: 5 })')).toEqual(
      { now: 5, counts: {}, active: [], lastResults: {}, shown: 0, limit: 0 });
    expect(tasks.run('decodeRun({ duplicate: 1 })')).toEqual({ error: '', duplicate: true });

    const review = page(functions('review.scala.html', 'jsonOrThrow', 'decodeAnswer', 'decodeCard'));
    await expect(Promise.resolve(review.run('jsonOrThrow({ ok: false, status: 502, json: async () => ({}) })'))).rejects.toThrow('502');
    expect(review.run('decodeAnswer({}).warnings')).toEqual([]);
    expect(review.run('decodeCard({ key: 1 })')).toEqual({ key: 1, listings: [] });
    expect(review.warned).toHaveLength(1);
  });
});
