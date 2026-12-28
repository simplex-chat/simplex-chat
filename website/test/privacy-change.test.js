const assert = require('node:assert');
const fs = require('node:fs');
const path = require('node:path');
const test = require('node:test');
const vm = require('node:vm');

const page = { URLSearchParams, document: { addEventListener() {} }, window: { addEventListener() {} } };
vm.runInNewContext(fs.readFileSync(path.join(__dirname, '../src/js/privacy-change.js'), 'utf8'), page);
const { parseVersions, policyBlocks, diffBlocks, changesHtml, inlineHtml } = page;

const plain = (value) => JSON.parse(JSON.stringify(value));
const policy = (...lines) => policyBlocks(['---', 'layout: layouts/privacy.html', '---', ...lines].join('\n'));
const kinds = (changes) => plain(changes.map((change) => change.kind));

test('the versions come from the fragment', () => {
  assert.deepStrictEqual(plain(parseVersions('#from=5cb85b9&to=cc5f9c252f7fe005db09b640fd597b5c3b8a836d')), {
    from: '5cb85b9',
    to: 'cc5f9c252f7fe005db09b640fd597b5c3b8a836d',
  });
  assert.strictEqual(parseVersions('#from=5cb85b9'), null);
  assert.strictEqual(parseVersions('#from=5cb85b9&to=master'), null);
  assert.strictEqual(parseVersions(''), null);
});

test('the paragraphs are the non-empty lines after the front matter', () => {
  assert.deepStrictEqual(plain(policy('# Title', '', 'Text.', '- item', '#### Sub')), [
    { tag: 'h1', text: 'Title' },
    { tag: 'p', text: 'Text.' },
    { tag: 'li', text: 'item' },
    { tag: 'h4', text: 'Sub' },
  ]);
});

test('a changed paragraph shows its changed words under its heading', () => {
  const changes = diffBlocks(
    policy('# T', 'SimpleX does not have information.'),
    policy('# T', 'SimpleX does not collect information.')
  );
  assert.deepStrictEqual(kinds(changes), ['same', 'mod']);
  assert.strictEqual(
    changesHtml(changes, false),
    '<h1 id="t" class="same">T</h1><p class="mod">SimpleX does not <del>have</del><ins>collect</ins> information.</p>'
  );
});

test('added and removed paragraphs, with a gap for the omitted text', () => {
  const added = diffBlocks(policy('# T', 'A.', 'B.'), policy('# T', 'A.', 'New.', 'B.'));
  assert.deepStrictEqual(kinds(added), ['same', 'same', 'ins', 'same']);
  assert.strictEqual(changesHtml(added, false), '<h1 id="t" class="same">T</h1><p class="gap">…</p><p class="ins"><ins>New.</ins></p>');
  const removed = diffBlocks(policy('# T', 'A.', 'Old.', 'B.'), policy('# T', 'A.', 'B.'));
  assert.deepStrictEqual(kinds(removed), ['same', 'same', 'del', 'same']);
  assert.strictEqual(changesHtml(removed, false), '<h1 id="t" class="same">T</h1><p class="gap">…</p><p class="del"><del>Old.</del></p>');
});

test('paragraphs are paired by similarity and kind', () => {
  assert.deepStrictEqual(kinds(diffBlocks(policy('One two three four.'), policy('One two three five.'))), ['mod']);
  assert.deepStrictEqual(kinds(diffBlocks(policy('One two three four.'), policy('Five six seven eight.'))), ['del', 'ins']);
  assert.deepStrictEqual(kinds(diffBlocks(policy('#### Old heading'), policy('Old heading'))), ['del', 'ins']);
  assert.deepStrictEqual(kinds(diffBlocks(policy('A one two.', 'B one two.'), policy('New.', 'A one two!', 'B one two!'))), ['ins', 'mod', 'mod']);
});

test('the whole document keeps the lists and the heading anchors', () => {
  const changes = diffBlocks(
    policy('## Privacy Policy', '- a', '- one two b', 'Text.'),
    policy('## Privacy Policy', '- a', '- one two c', 'Text.')
  );
  assert.strictEqual(
    changesHtml(changes, true),
    '<h2 id="privacy-policy" class="same">Privacy Policy</h2><ul><li class="same">a</li><li class="mod">one two <del>b</del><ins>c</ins></li></ul><p class="same">Text.</p>'
  );
  assert.strictEqual(changesHtml(changes, false), '<h2 id="privacy-policy" class="same">Privacy Policy</h2><p class="gap">…</p><ul><li class="mod">one two <del>b</del><ins>c</ins></li></ul>');
});

test('inline markdown of the policy', () => {
  assert.strictEqual(inlineHtml('**Legal usage**. *Please note*: `code`'), '<strong>Legal usage</strong>. <em>Please note</em>: <code>code</code>');
  assert.strictEqual(inlineHtml('via [email](mailto:chat@simplex.chat) <b>'), 'via <a href="mailto:chat@simplex.chat">email</a> &lt;b&gt;');
  assert.strictEqual(inlineHtml('[forward secrecy](/docs/GLOSSARY.md#forward-secrecy)'), '<a href="/docs/glossary.html#forward-secrecy">forward secrecy</a>');
  assert.strictEqual(inlineHtml('[x](javascript:alert(1))'), '[x](javascript:alert(1))');
});

test('a segment with unbalanced markup is shown as text', () => {
  assert.strictEqual(inlineHtml('**Legal'), '**Legal');
  assert.strictEqual(inlineHtml('usage**.'), 'usage**.');
  assert.strictEqual(inlineHtml('[email](mailto:a@b.c'), '[email](mailto:a@b.c');
});
