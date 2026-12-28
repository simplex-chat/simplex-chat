const assert = require('node:assert');
const fs = require('node:fs');
const path = require('node:path');
const test = require('node:test');
const vm = require('node:vm');

const page = { URLSearchParams, document: { addEventListener() {} }, window: { addEventListener() {} } };
vm.runInNewContext(fs.readFileSync(path.join(__dirname, '../src/js/privacy-change.js'), 'utf8'), page);
const { parseVersions, policyBlocks, diffBlocks, changesHtml, inlineHtml, updatedDate } = page;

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

test('the date of a version is its Updated line', () => {
  assert.strictEqual(updatedDate(policy('# T', 'Text.', 'Updated December 28, 2026')), 'December 28, 2026');
  assert.strictEqual(updatedDate(policy('# T', 'Text.')), undefined);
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
    changesHtml(changes),
    '<h1 id="t" class="same">T</h1><p class="mod">SimpleX does not <del>have</del> <ins>collect</ins> information.</p>'
  );
});

test('changed words are grouped, with the spaces outside the marks', () => {
  const changes = diffBlocks(
    policy('Reported by the users or discovered by the operators themselves.'),
    policy('Reported or discovered by the operators themselves. The blocking or removal decisions are made by people.')
  );
  assert.strictEqual(
    changesHtml(changes),
    '<p class="mod">Reported <del>by the users</del> or discovered by the operators themselves. <ins>The blocking or removal decisions are made by people.</ins></p>'
  );
});

const gap = (html) => `<div class="gap"><p class="gap-line"><button type="button" class="gap-link">Expand</button></p><div class="gap-content" hidden>${html}</div></div>`;

test('changed paragraphs are shown with their neighbours and the title, the rest behind a link', () => {
  const added = diffBlocks(policy('# T', 'A.', 'B.', 'C.', 'D.', 'E.'), policy('# T', 'A.', 'B.', 'C.', 'D.', 'New.', 'E.'));
  assert.deepStrictEqual(kinds(added), ['same', 'same', 'same', 'same', 'same', 'ins', 'same']);
  assert.strictEqual(
    changesHtml(added),
    '<h1 id="t" class="same">T</h1>' +
      gap('<p class="same">A.</p><p class="same">B.</p><p class="same">C.</p>') +
      '<p class="same">D.</p><p class="ins"><ins>New.</ins></p><p class="same">E.</p>'
  );
  const removed = diffBlocks(policy('# T', 'A.', 'B.', 'Old.', 'C.', 'D.'), policy('# T', 'A.', 'B.', 'C.', 'D.'));
  assert.deepStrictEqual(kinds(removed), ['same', 'same', 'same', 'del', 'same', 'same']);
  assert.strictEqual(
    changesHtml(removed),
    '<h1 id="t" class="same">T</h1><p class="same">A.</p><p class="same">B.</p><p class="del"><del>Old.</del></p><p class="same">C.</p><p class="same">D.</p>'
  );
  const long = 'word '.repeat(90).trim();
  const longAlone = diffBlocks(policy('# T', long, 'B.', 'Old.'), policy('# T', long, 'B.'));
  assert.strictEqual(
    changesHtml(longAlone),
    `<h1 id="t" class="same">T</h1>${gap(`<p class="same">${long}</p>`)}<p class="same">B.</p><p class="del"><del>Old.</del></p>`
  );
  const first = diffBlocks(policy('Intro.', 'A.', 'B.', 'C.', 'D.'), policy('Intro.', 'A.', 'B.', 'C.', 'D.', 'New.'));
  assert.strictEqual(
    changesHtml(first),
    '<p class="same">Intro.</p>' +
      gap('<p class="same">A.</p><p class="same">B.</p><p class="same">C.</p>') +
      '<p class="same">D.</p><p class="ins"><ins>New.</ins></p>'
  );
});

test('paragraphs are paired by similarity and kind', () => {
  assert.deepStrictEqual(kinds(diffBlocks(policy('One two three four.'), policy('One two three five.'))), ['mod']);
  assert.deepStrictEqual(kinds(diffBlocks(policy('One two three four.'), policy('Five six seven eight.'))), ['del', 'ins']);
  assert.deepStrictEqual(kinds(diffBlocks(policy('#### Old heading'), policy('Old heading'))), ['del', 'ins']);
  assert.deepStrictEqual(kinds(diffBlocks(policy('A one two.', 'B one two.'), policy('New.', 'A one two!', 'B one two!'))), ['ins', 'mod', 'mod']);
  assert.strictEqual(
    changesHtml(diffBlocks(policy('Updated November 1, 2026'), policy('Updated December 28, 2026'))),
    '<p class="mod">Updated <del>November 1</del> <ins>December 28</ins>, 2026</p>'
  );
});

test('lists and heading anchors', () => {
  const changes = diffBlocks(
    policy('## Privacy Policy', '- a', '- one two b', 'Text.'),
    policy('## Privacy Policy', '- a', '- one two c', 'Text.')
  );
  assert.strictEqual(
    changesHtml(changes),
    '<h2 id="privacy-policy" class="same">Privacy Policy</h2><ul><li class="same">a</li><li class="mod">one two <del>b</del> <ins>c</ins></li></ul><p class="same">Text.</p>'
  );
});

test('punctuation is compared apart from the words', () => {
  const changes = diffBlocks(policy('Preset servers and the number of badges.'), policy('Preset servers, the number of badges, and app stores.'));
  assert.strictEqual(
    changesHtml(changes),
    '<p class="mod">Preset servers <del>and</del><ins>,</ins> the number of badges<ins>, and app stores</ins>.</p>'
  );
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
