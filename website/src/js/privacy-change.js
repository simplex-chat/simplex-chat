const COMMIT = /^[0-9a-f]{7,40}$/i
const SAFE_LINK = /^(https?:|mailto:|\/|#)/i
const SIMILAR = 0.5

let changes = []

function parseVersions(hash) {
  const params = new URLSearchParams(hash.replace(/^#/, ""))
  const from = params.get("from")
  const to = params.get("to")
  return from && to && COMMIT.test(from) && COMMIT.test(to) ? { from, to } : null
}

function policyUrl(commit) {
  return `https://raw.githubusercontent.com/simplex-chat/simplex-chat/${commit}/PRIVACY.md`
}

function policyBlocks(markdown) {
  return markdown
    .replace(/^---\n[\s\S]*?\n---\n/, "")
    .split("\n")
    .filter((line) => line.trim() !== "")
    .map(parseBlock)
}

function parseBlock(line) {
  const heading = /^(#{1,6}) (.*)$/.exec(line)
  if (heading) return { tag: `h${heading[1].length}`, text: heading[2] }
  const item = /^- (.*)$/.exec(line)
  if (item) return { tag: "li", text: item[1] }
  return { tag: "p", text: line }
}

function lcsLengths(a, b, same) {
  const lengths = Array.from({ length: a.length + 1 }, () => new Uint16Array(b.length + 1))
  for (let i = a.length - 1; i >= 0; i--) {
    for (let j = b.length - 1; j >= 0; j--) {
      lengths[i][j] = same(a[i], b[j]) ? lengths[i + 1][j + 1] + 1 : Math.max(lengths[i + 1][j], lengths[i][j + 1])
    }
  }
  return lengths
}

function diffSequences(a, b, same) {
  const lengths = lcsLengths(a, b, same)
  const ops = []
  let i = 0
  let j = 0
  while (i < a.length || j < b.length) {
    if (i < a.length && j < b.length && same(a[i], b[j])) {
      ops.push({ kind: "same", a: a[i], b: b[j] })
      i++
      j++
    } else if (j < b.length && (i === a.length || lengths[i][j + 1] > lengths[i + 1][j])) {
      ops.push({ kind: "ins", b: b[j] })
      j++
    } else {
      ops.push({ kind: "del", a: a[i] })
      i++
    }
  }
  return ops
}

function sameBlock(a, b) {
  return a.tag === b.tag && a.text === b.text
}

function diffBlocks(from, to) {
  const result = []
  let removed = []
  let added = []
  const flush = () => {
    result.push(...pairBlocks(removed, added))
    removed = []
    added = []
  }
  for (const op of diffSequences(from, to, sameBlock)) {
    if (op.kind === "same") {
      flush()
      result.push({ kind: "same", block: op.b })
    } else if (op.kind === "del") {
      removed.push(op.a)
    } else {
      added.push(op.b)
    }
  }
  flush()
  return result
}

function pairBlocks(removed, added) {
  const result = []
  let next = 0
  for (const block of removed) {
    let partner = -1
    let best = SIMILAR
    for (let j = next; j < added.length; j++) {
      const s = similarity(block, added[j])
      if (s > best) {
        best = s
        partner = j
      }
    }
    if (partner < 0) {
      result.push({ kind: "del", block })
      continue
    }
    for (; next < partner; next++) result.push({ kind: "ins", block: added[next] })
    result.push({ kind: "mod", block: added[partner], segments: wordSegments(block.text, added[partner].text) })
    next = partner + 1
  }
  for (; next < added.length; next++) result.push({ kind: "ins", block: added[next] })
  return result
}

function words(text) {
  return text.split(/\s+/).filter(Boolean)
}

function similarity(a, b) {
  if (a.tag !== b.tag) return 0
  const wordsA = words(a.text)
  const wordsB = words(b.text)
  const counts = new Map()
  for (const w of wordsA) counts.set(w, (counts.get(w) || 0) + 1)
  let common = 0
  for (const w of wordsB) {
    const n = counts.get(w) || 0
    if (n > 0) {
      common++
      counts.set(w, n - 1)
    }
  }
  return (2 * common) / (wordsA.length + wordsB.length)
}

function wordSegments(from, to) {
  const segments = []
  for (const op of diffSequences(from.split(/(\s+)/), to.split(/(\s+)/), (a, b) => a === b)) {
    const text = op.kind === "ins" ? op.b : op.a
    const last = segments[segments.length - 1]
    if (last && last.kind === op.kind) last.text += text
    else segments.push({ kind: op.kind, text })
  }
  return segments
}

function escapeHtml(text) {
  return text.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;")
}

function balancedMarkup(text) {
  const withoutLinks = text.replace(/\[[^\]]+\]\([^)\s]+\)/g, "")
  const bolds = (text.match(/\*\*/g) || []).length
  const stars = (text.replace(/\*\*/g, "").match(/\*/g) || []).length
  const ticks = (text.match(/`/g) || []).length
  return bolds % 2 === 0 && stars % 2 === 0 && ticks % 2 === 0 && !/[[\]]/.test(withoutLinks)
}

function siteUrl(url) {
  return url.replace(/^(\/docs\/[^#]*)\.md/, (m, path) => `${path.toLowerCase()}.html`)
}

function inlineHtml(text) {
  if (!balancedMarkup(text)) return escapeHtml(text)
  return escapeHtml(text)
    .replace(/\[([^\]]+)\]\(([^)\s]+)\)/g, (m, label, url) => (SAFE_LINK.test(url) ? `<a href="${siteUrl(url)}">${label}</a>` : m))
    .replace(/`([^`]+)`/g, "<code>$1</code>")
    .replace(/\*\*([^*]+)\*\*/g, "<strong>$1</strong>")
    .replace(/\*([^*]+)\*/g, "<em>$1</em>")
}

function slug(text) {
  return text.toLowerCase().replace(/[^a-z0-9 -]/g, "").trim().replace(/\s+/g, "-")
}

function segmentHtml({ kind, text }) {
  const html = inlineHtml(text)
  return kind === "same" ? html : `<${kind}>${html}</${kind}>`
}

function blockHtml(change) {
  const { tag, text } = change.block
  const id = tag[0] === "h" ? ` id="${slug(text)}"` : ""
  const inner =
    change.kind === "same" ? inlineHtml(text)
    : change.kind === "mod" ? change.segments.map(segmentHtml).join("")
    : `<${change.kind}>${inlineHtml(text)}</${change.kind}>`
  return `<${tag}${id} class="${change.kind}">${inner}</${tag}>`
}

function shownChanges(all) {
  const shown = all.map((change) => change.kind !== "same")
  let heading = -1
  all.forEach((change, i) => {
    if (change.block.tag[0] === "h") heading = i
    else if (shown[i] && heading >= 0) shown[heading] = true
  })
  return shown
}

function changesHtml(all, whole) {
  const shown = whole ? all.map(() => true) : shownChanges(all)
  const parts = []
  let inList = false
  let previous = -1
  const endList = () => {
    if (inList) parts.push("</ul>")
    inList = false
  }
  all.forEach((change, i) => {
    if (!shown[i]) return
    if (previous >= 0 && i > previous + 1) {
      endList()
      parts.push('<p class="gap">…</p>')
    }
    if (change.block.tag === "li" && !inList) {
      parts.push("<ul>")
      inList = true
    }
    if (change.block.tag !== "li") endList()
    parts.push(blockHtml(change))
    previous = i
  })
  endList()
  return parts.join("")
}

function versionLink(commit) {
  return `<a href="https://github.com/simplex-chat/simplex-chat/blob/${commit}/PRIVACY.md">${commit.slice(0, 7)}</a>`
}

function render(versions) {
  const n = changes.filter((change) => change.kind !== "same").length
  const count = n === 0 ? "No changes" : n === 1 ? "1 changed paragraph" : `${n} changed paragraphs`
  document.getElementById("status").innerHTML = `${count} from version ${versionLink(versions.from)} to ${versionLink(versions.to)}.`
  document.getElementById("changes").innerHTML = changesHtml(changes, document.getElementById("whole").checked)
}

async function fetchPolicy(commit) {
  const response = await fetch(policyUrl(commit))
  if (!response.ok) throw new Error(`${response.status} for ${commit}`)
  return response.text()
}

async function loadChanges() {
  const versions = parseVersions(location.hash)
  const status = document.getElementById("status")
  document.getElementById("changes").innerHTML = ""
  if (!versions) {
    status.textContent = "The address must name two versions of the policy: #from=<commit>&to=<commit>."
    return
  }
  status.textContent = "Loading…"
  try {
    const [from, to] = await Promise.all([fetchPolicy(versions.from), fetchPolicy(versions.to)])
    changes = diffBlocks(policyBlocks(from), policyBlocks(to))
  } catch (e) {
    status.textContent = "The policy versions could not be loaded from GitHub."
    return
  }
  render(versions)
  document.getElementById("whole").onchange = () => render(versions)
}

document.addEventListener("DOMContentLoaded", loadChanges)
window.addEventListener("hashchange", loadChanges)
