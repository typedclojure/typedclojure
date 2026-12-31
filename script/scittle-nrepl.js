// A Scittle nREPL server in Node. Used by typed/*/script/repl (through
// typed/*/script/repl). Usage: node script/scittle-nrepl.js <nrepl-port> [source-file...]
// Source files are evaluated in the order given before the server starts.
//
// Loads Scittle from SCITTLE_DIR (set by the calling script, from script/fetch-scittle) into
// a VM with a stub DOM, then serves the nREPL protocol (bencode over TCP) on the
// port. Editors connect to that port. Supported ops: describe, clone, close,
// ls-sessions, eval, load-file. Output printed while evaluating is sent back as
// `out` messages. Values are printed with pr-str.
//
// Sessions share one Scittle VM, so namespaces and vars persist across evals,
// as they do in a browser Scittle page.
const fs = require('fs');
const net = require('net');
const path = require('path');
const vm = require('vm');
const crypto = require('crypto');

const root = path.resolve(__dirname, '..');
// The directory script/fetch-scittle printed, which the calling shell script exports.
const scittleDir = process.env.SCITTLE_DIR
  ? path.resolve(process.env.SCITTLE_DIR)
  : (() => { console.error('SCITTLE_DIR is not set. Run script/fetch-scittle and set SCITTLE_DIR to its output.'); process.exit(2); })();
const port = parseInt(process.argv[2] || '1339', 10);

// ---- Scittle VM -----------------------------------------------------------

const ctx = { console, setTimeout, clearTimeout };
ctx.window = ctx;
ctx.self = ctx;
ctx.document = {
  readyState: 'complete', querySelectorAll: () => [], querySelector: () => null,
  getElementById: () => null, addEventListener: () => {},
  createElement: () => ({ style: {}, setAttribute() {}, appendChild() {} }),
  body: { appendChild() {} },
};
ctx.navigator = { userAgent: 'node' };
ctx.location = { href: 'http://localhost/' };
vm.createContext(ctx);
for (const f of ['scittle.js', 'scittle.pprint.js']) {
  const p = path.join(scittleDir, f);
  if (!fs.existsSync(p)) {
    console.error(`Missing ${p}. Run script/test-scittle, which fetches Scittle.`);
    process.exit(2);
  }
  vm.runInContext(fs.readFileSync(p, 'utf8'), ctx, { filename: f });
}
const evalString = ctx.scittle.core.eval_string;
const prStr = evalString('pr-str');

// Files given after the port are evaluated in order before the server listens, so
// the REPL starts with those namespaces already loaded.
for (const f of process.argv.slice(3)) {
  try {
    evalString(fs.readFileSync(path.resolve(f), 'utf8'));
  } catch (e) {
    console.error(`Failed to load ${f}: ${e && (e.message || e)}`);
    process.exit(2);
  }
}

// Runs f with Scittle's console output captured. Returns {result, out}.
const capturingOutput = (f) => {
  const chunks = [];
  const saved = ctx.console;
  const capture = (...args) => chunks.push(args.map(String).join(' ') + '\n');
  ctx.console = { ...saved, log: capture, info: capture, warn: capture, error: capture };
  try {
    return { result: f(), out: chunks.join('') };
  } finally {
    ctx.console = saved;
  }
};

// ---- bencode --------------------------------------------------------------

// Returns [value, nextOffset], or null when buf does not yet hold a whole value.
const decode = (buf, offset = 0) => {
  if (offset >= buf.length) return null;
  const c = buf[offset];
  if (c === 0x69) { // i...e
    const end = buf.indexOf(0x65, offset);
    if (end < 0) return null;
    return [parseInt(buf.toString('ascii', offset + 1, end), 10), end + 1];
  }
  if (c === 0x6c || c === 0x64) { // l...e or d...e
    const list = [];
    let i = offset + 1;
    for (;;) {
      if (i >= buf.length) return null;
      if (buf[i] === 0x65) { i++; break; }
      const r = decode(buf, i);
      if (!r) return null;
      list.push(r[0]);
      i = r[1];
    }
    if (c === 0x6c) return [list, i];
    const dict = {};
    for (let k = 0; k < list.length; k += 2) dict[list[k].toString('utf8')] = list[k + 1];
    return [dict, i];
  }
  if (c >= 0x30 && c <= 0x39) { // <len>:<bytes>
    const colon = buf.indexOf(0x3a, offset);
    if (colon < 0) return null;
    const len = parseInt(buf.toString('ascii', offset, colon), 10);
    if (buf.length < colon + 1 + len) return null;
    return [buf.subarray(colon + 1, colon + 1 + len), colon + 1 + len];
  }
  throw new Error(`bad bencode at ${offset}`);
};

const encode = (v) => {
  if (typeof v === 'number') return Buffer.from(`i${v}e`);
  if (typeof v === 'string' || Buffer.isBuffer(v)) {
    const b = Buffer.isBuffer(v) ? v : Buffer.from(v, 'utf8');
    return Buffer.concat([Buffer.from(`${b.length}:`), b]);
  }
  if (Array.isArray(v)) return Buffer.concat([Buffer.from('l'), ...v.map(encode), Buffer.from('e')]);
  const parts = [Buffer.from('d')];
  for (const k of Object.keys(v).sort()) {
    if (v[k] !== undefined) parts.push(encode(k), encode(v[k]));
  }
  parts.push(Buffer.from('e'));
  return Buffer.concat(parts);
};

// ---- nREPL ----------------------------------------------------------------

const sessions = new Map(); // id -> {id}
const newSession = () => {
  const id = crypto.randomUUID();
  sessions.set(id, { id });
  return id;
};

const str = (v) => (v === undefined ? undefined : Buffer.isBuffer(v) ? v.toString('utf8') : String(v));

const ops = {
  describe: () => ({
    ops: { clone: {}, close: {}, describe: {}, eval: {}, 'load-file': {}, 'ls-sessions': {} },
    versions: { scittle: { 'version-string': '0.8.34' } },
  }),
  clone: (msg) => ({ 'new-session': newSession() }),
  close: (msg) => { sessions.delete(str(msg.session)); return {}; },
  'ls-sessions': () => ({ sessions: [...sessions.keys()] }),
  eval: (msg) => evaluate(str(msg.code)),
  'load-file': (msg) => evaluate(str(msg.file)),
};

// Evaluates code; returns the reply fields for the eval.
const evaluate = (code) => {
  try {
    const { result, out } = capturingOutput(() => evalString(code));
    const value = prStr(result);
    return { out, value, ns: 'user' };
  } catch (e) {
    const msg = (e && (e.message || String(e))) || 'error';
    return { err: msg + '\n', ex: e && e.name, 'eval-error': true };
  }
};

const handle = (socket, msg) => {
  const reply = (fields, status) => {
    const base = { id: msg.id, session: msg.session };
    socket.write(encode({ ...base, ...fields, ...(status ? { status } : {}) }));
  };
  if (msg.op === undefined) return;
  const op = str(msg.op);
  const handler = ops[op];
  if (!handler) {
    reply({}, ['unknown-op', 'done']);
    return;
  }
  // The eval-error flag is an internal marker and is not sent to the client.
  const fields = handler(msg) || {};
  const evalError = fields['eval-error'];
  delete fields['eval-error'];
  if (fields.out) {
    reply({ out: fields.out }, undefined);
    delete fields.out;
  }
  if (fields.err) {
    reply({ err: fields.err, ex: fields.ex }, undefined);
    delete fields.ex;
    delete fields.err;
  }
  const status = evalError ? ['eval-error', 'done'] : ['done'];
  reply(fields, status);
};

const server = net.createServer((socket) => {
  let buf = Buffer.alloc(0);
  socket.on('data', (chunk) => {
    buf = Buffer.concat([buf, chunk]);
    for (;;) {
      let r;
      try {
        r = decode(buf, 0);
      } catch (e) {
        socket.destroy();
        return;
      }
      if (!r) break;
      buf = buf.subarray(r[1]);
      try {
        handle(socket, r[0]);
      } catch (e) {
        console.error(`nREPL handler failed: ${e && e.stack}`);
      }
    }
  });
  socket.on('error', () => {});
});

server.listen(port, '127.0.0.1', () => {
  console.log(`Scittle nREPL listening on localhost:${port}`);
  // The terminal REPL starts only once the server is up, so its prompt comes last.
  if (process.stdin.isTTY) startTerminalRepl();
});

const shutdown = () => { server.close(); process.exit(0); };
process.on('SIGINT', shutdown);
process.on('SIGTERM', shutdown);

// ---- interactive terminal REPL ---------------------------------------------

// True when text has no unclosed brackets or strings, so it can be evaluated.
// Handles ; comments, string escapes and character literals.
const complete = (text) => {
  let depth = 0, inStr = false, inComment = false;
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (inComment) { if (c === '\n') inComment = false; continue; }
    if (inStr) {
      if (c === '\\') i++;
      else if (c === '"') inStr = false;
      continue;
    }
    if (c === ';') inComment = true;
    else if (c === '"') inStr = true;
    else if (c === '\\') i++;
    else if ('([{'.includes(c)) depth++;
    else if (')]}'.includes(c)) depth--;
  }
  return !inStr && depth <= 0;
};

const startTerminalRepl = () => {
  const readline = require('readline');
  const rl = readline.createInterface({ input: process.stdin, output: process.stdout });
  let pending = '';
  const prompt = () => rl.setPrompt(pending === '' ? 'scittle=> ' : '       | ');
  const printResult = (r) => {
    if (r.out) process.stdout.write(r.out);
    if (r.err) process.stdout.write(r.err);
    else console.log(r.value);
  };
  rl.on('line', (line) => {
    pending += (pending === '' ? '' : '\n') + line;
    if (pending.trim() === '') { pending = ''; prompt(); rl.prompt(); return; }
    if (!complete(pending)) { prompt(); rl.prompt(); return; }
    const code = pending;
    pending = '';
    printResult(evaluate(code));
    prompt();
    rl.prompt();
  });
  rl.on('close', shutdown);
  prompt();
  rl.prompt();
};

