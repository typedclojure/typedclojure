// Runs the portable tests under Scittle, in Node. Used by the typed/scittle.*
// modules' script/test-scittle (through script/test-scittle).
// Usage: node script/scittle-test.js <src.cljc>... -- <test.cljc>...
// The source files are evaluated in the order given, so list a module's
// dependencies before it. The test files are evaluated after them.
// Loads Scittle from target/scittle/ into a VM with a stub DOM, then the test shim
// (script/scittle/testing.cljs), then the sources and the tests.
// Exit status 0 when every assertion passes, 1 otherwise.
const fs = require('fs');
const path = require('path');
const vm = require('vm');

const root = path.resolve(__dirname, '..');
// The directory script/fetch-scittle printed, which the calling shell script exports.
const scittleDir = process.env.SCITTLE_DIR
  ? path.resolve(process.env.SCITTLE_DIR)
  : (() => { console.error('SCITTLE_DIR is not set. Run script/fetch-scittle and set SCITTLE_DIR to its output.'); process.exit(2); })();
const read = (p) => fs.readFileSync(path.resolve(root, p), 'utf8');

const args = process.argv.slice(2);
const sep = args.indexOf('--');
const srcs = sep < 0 ? args : args.slice(0, sep);
const tests = sep < 0 ? [] : args.slice(sep + 1);
if (tests.length === 0) {
  console.error('Usage: node script/scittle-test.js <src.cljc>... -- <test.cljc>...');
  process.exit(2);
}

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
    console.error(`Missing ${p}. Run script/fetch-scittle, which fetches Scittle.`);
    process.exit(2);
  }
  vm.runInContext(fs.readFileSync(p, 'utf8'), ctx, { filename: f });
}

const evalFile = (p) => {
  try {
    ctx.scittle.core.eval_string(read(p));
  } catch (e) {
    console.error(`Failed to load ${p}: ${e && (e.message || e)}`);
    process.exit(2);
  }
};

evalFile('script/scittle/testing.cljs');
srcs.forEach(evalFile);
tests.forEach(evalFile);

let failures;
try {
  failures = ctx.scittle.core.eval_string(
    '(let [t (scittle.testing/run-tests)] (+ (:fail t) (:error t)))');
} catch (e) {
  console.error(`Test run failed: ${e && (e.message || e)}`);
  process.exit(2);
}
process.exit(failures === 0 ? 0 : 1);
