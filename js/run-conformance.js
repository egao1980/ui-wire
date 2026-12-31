// run-conformance.js -- play ui-wire's conformance scripts for a view end against
// wire-view.js, under Node. It plays the run: sends what a step sends, and
// compares what the view says and shows with what the step expects, as
// conformance/runner.lisp does for the Lisp view end.
//
//   node js/run-conformance.js                 every view script and gallery session
//   node js/run-conformance.js FILE-OR-DIR...  those scripts
//   --expected FILE   a list of the scripts that have to pass, one name per line
//                     ("#" starts a comment); exit 1 when one of them fails, or
//                     when a script passes that the list does not have
//   --verbose         the first failure of each script, with what was expected
//
// Without --expected it exits 1 when any script fails.
'use strict';
const fs = require('fs');
const path = require('path');
const WireView = require('./wire-view.js');

const suite = path.join(__dirname, '..', 'tests', 'conformance');
const DEFAULTS = ['view', path.join('1.2', 'view'), path.join('1.3', 'view'), 'gallery'].map((d) => path.join(suite, d));

// ---- Patterns ----

function directive(tree) {
  if (tree && typeof tree === 'object' && !Array.isArray(tree)) {
    const keys = Object.keys(tree);
    if (keys.length === 1 && ['$any', '$bind', '$ref'].includes(keys[0])) return [keys[0], tree[keys[0]]];
  }
  return [null, null];
}
const kind = (x) => (x === null || x === undefined ? 'null' : Array.isArray(x) ? 'array' : typeof x === 'object' ? 'object' : typeof x === 'boolean' ? String(x) : typeof x);

// True when TREE fits PATTERN. A key that is not there is null.
function matches(pattern, tree, bindings) {
  const [name, value] = directive(pattern);
  if (name === '$any') return true;
  if (name === '$bind') { bindings.set(value, tree === undefined ? null : tree); return true; }
  if (name === '$ref') return matches(bindings.get(value), tree, bindings);
  const k = kind(pattern);
  if (k !== kind(tree)) return false;
  if (k === 'string' || k === 'number') return pattern === tree;
  if (k === 'array') return pattern.length === tree.length && pattern.every((p, i) => matches(p, tree[i], bindings));
  if (k === 'object') return Object.keys(pattern).every((key) => matches(pattern[key], tree[key], bindings));
  return true;
}
function filledIn(tree, bindings) {
  const [name, value] = directive(tree);
  if (name === '$ref') return bindings.get(value);
  if (Array.isArray(tree)) return tree.map((item) => filledIn(item, bindings));
  if (tree && typeof tree === 'object') return Object.fromEntries(Object.entries(tree).map(([k, v]) => [k, filledIn(v, bindings)]));
  return tree;
}

// ---- The state of the view ----

const same = (a, b) => JSON.stringify(a) === JSON.stringify(b);
function stateNode(tree, keyPath) {
  let node = null;
  for (const key of keyPath) {
    node = tree.find((n) => same(n.key, key));
    if (!node) return null;
    tree = node.children;
  }
  return node;
}
function stateProp(node, prop) {
  for (let i = 0; i < node.props.length; i += 2) if (node.props[i] === prop) return node.props[i + 1];
  return null;
}
function stateMatches(pattern, state, bindings) {
  return Object.keys(pattern).every((key) => {
    const value = pattern[key];
    if (key === 'values') {
      return value.every(([keyPath, prop, expected]) => {
        const node = stateNode(state.tree, keyPath);
        return node && matches(expected, stateProp(node, prop), bindings);
      });
    }
    if (key === 'missing') return !value.some((keyPath) => stateNode(state.tree, keyPath));
    return matches(value, state[key], bindings);
  });
}
function stateOf(view) {
  const classes = [];
  const rectangles = [];
  (function walk(node, above) {
    for (const child of node.children) {
      const keyPath = [...above, child.key];
      if (view.ancestors.has(child.class) && !classes.some((row) => row[0] === child.class)) {
        classes.push([child.class, view.ancestors.get(child.class)]);
      }
      if (child.rectangle) rectangles.push([keyPath, child.rectangle]);
      walk(child, keyPath);
    }
  })(view.tree.root, []);
  return {
    link: view.link, commit: view.commit, run: view.runId, view: view.id,
    outbox: view.outbox(), results: view.results, rules: view.rules, assets: view.assets,
    classes, rectangles, tree: view.snapshot(),
  };
}

// ---- The harness: the view under test and the suite's end of its channel ----

function makePair() {
  const toView = [];
  const toSuite = [];
  let open = true;
  return {
    view: {
      send(text) { if (!open) throw new Error('closed'); toSuite.push(text); },
      receive() { return toView.length ? toView.shift() : (open ? null : WireView.EOF); },
      close() { open = false; },
      isOpen() { return open; },
    },
    suite: {
      send(text) { if (open) toView.push(text); },
      receive() { return toSuite.length ? toSuite.shift() : (open ? null : WireView.EOF); },
      close() { open = false; },
    },
  };
}

function makeView(setup = {}) {
  const options = {};
  const take = (name, option, convert = (x) => x) => { if (setup[name] !== undefined && setup[name] !== null) options[option] = convert(setup[name]); };
  take('id', 'id'); take('class', 'class'); take('principal', 'principal'); take('token', 'token');
  take('minor', 'minor'); take('pairing', 'pairing'); take('versions', 'versions');
  take('catalog', 'capabilities', (catalog) => ({ catalog }));
  take('reports', 'reports'); take('reported', 'reports');
  return new WireView(options);
}

function play(script) {
  const view = makeView(script.setup);
  const bindings = new Map();
  let peer = null;
  const connect = () => { const pair = makePair(); view.connect(pair.view); peer = pair.suite; };
  const next = () => {
    const text = peer.receive();
    if (typeof text !== 'string') return text === WireView.EOF ? 'closed' : null;
    try { return JSON.parse(text); } catch (error) { return text; }
  };
  for (let number = 0; number < script.steps.length; number++) {
    const step = script.steps[number];
    if (!peer) connect();
    let failure = null;
    try {
      if ('send' in step) {
        peer.send(typeof step.send === 'string' ? step.send : JSON.stringify(filledIn(step.send, bindings)));
      } else if ('expect' in step) {
        const got = next();
        if (got === null || got === 'closed' || !matches(step.expect, got, bindings)) failure = { expected: step.expect, got };
      } else if ('expect-none' in step) {
        const got = next();
        if (got !== null && got !== 'closed') failure = { expected: 'nothing', got };
      } else if ('expect-closed' in step) {
        const got = next();
        if (got !== 'closed') failure = { expected: 'closed', got };
      } else if ('do' in step) {
        const op = step.do;
        if (op === 'connect') connect();
        else if (op === 'break') peer.close();
        else if (op === 'fire') view.fire(step.path, step.event, step.payload || []);
        else if (op === 'drop') view.drop(step.source, step.path, ...(step.payload || []));
        else if (op === 'resend') view.resend(step.id);
        else if (op === 'note') view.note(step.path, step.data);
        else if (op === 'fact') view.setFact(step.name, step.value);
        else if (op === 'close') view.close();
        else failure = { expected: step, got: 'a do step this runner does not know' };
      } else if ('state' in step) {
        const state = stateOf(view);
        if (!stateMatches(step.state, state, bindings)) failure = { expected: step.state, got: state };
      } else {
        failure = { expected: step, got: 'a step this runner does not know' };
      }
      if (!failure) view.pump();
    } catch (error) {
      failure = { expected: step, got: 'error: ' + (error.stack || error) };
    }
    if (failure) return { step: number, ...failure };
  }
  return null;
}

// ---- Main ----

const args = process.argv.slice(2);
const verbose = args.includes('--verbose');
const expectedAt = args.indexOf('--expected');
const expectedFile = expectedAt >= 0 ? args[expectedAt + 1] : null;
const named = args.filter((arg, i) => !arg.startsWith('--') && i !== expectedAt + 1);
const files = (named.length ? named : DEFAULTS).flatMap((entry) =>
  (fs.statSync(entry).isDirectory()
    ? fs.readdirSync(entry).filter((name) => name.endsWith('.json')).sort().map((name) => path.join(entry, name))
    : [entry]));

const passed = [];
const failed = [];
for (const file of files) {
  const script = JSON.parse(fs.readFileSync(file, 'utf8'));
  if (script.end !== 'view') continue;
  const name = path.relative(suite, file).replace(/\\/g, '/').replace(/\.json$/, '');
  const failure = play(script);
  (failure ? failed : passed).push(name);
  console.log(`${failure ? 'FAIL' : 'pass'}  ${name}${failure ? '  (step ' + failure.step + ')' : ''}`);
  if (failure && verbose) console.log('      expected ' + JSON.stringify(failure.expected) + '\n      got      ' + JSON.stringify(failure.got).slice(0, 2000));
}
console.log(`${passed.length} of ${passed.length + failed.length} view scripts pass`);

if (expectedFile) {
  const expected = fs.readFileSync(expectedFile, 'utf8').split(/\r?\n/).map((line) => line.replace(/#.*/, '').trim()).filter(Boolean);
  const broken = expected.filter((name) => !passed.includes(name));
  const extra = passed.filter((name) => !expected.includes(name));
  if (broken.length) console.log('listed, but failing: ' + broken.join(', '));
  if (extra.length) console.log('passing, but not listed: ' + extra.join(', '));
  process.exit(broken.length || extra.length ? 1 : 0);
}
process.exit(failed.length ? 1 : 0);
