import { readFileSync, writeFileSync } from "node:fs"
import { join } from "node:path"
import { pathToFileURL } from "node:url"

const PHASE_MS = 300_000
const NO_LINKS = { contact: "", channel: "" }

const [webapp, command, service, ...args] = process.argv.slice(2)
if (!webapp || !service) {
  console.error("usage: order.mjs <webapp dir> register <service url> <code> <label> <out .json> | <webapp dir> set-link <service url> <name-code .json> <address>")
  process.exit(1)
}

const ownFetch = globalThis.fetch
globalThis.fetch = (input, init) => typeof input === "string" && input.startsWith("/") ? ownFetch(`${service}${input}`, init) : ownFetch(input, init)
const site = (file) => import(pathToFileURL(join(webapp, "src", file)).href)
const api = await site("api.ts")
const flow = await site("flow.ts")
const config = await site("config.ts")

async function untilRegistered(signer, id, record) {
  const end = Date.now() + PHASE_MS
  let view = await api.readRegistration(signer, id)
  while (view.phase.type !== "registered") {
    if (["failed", "taken", "ended", "closed"].includes(view.phase.type) || Date.now() > end) {
      throw new Error(`registration ${id} is ${JSON.stringify(view.phase)}, not registered`)
    }
    if (api.toSignOf(view)?.type === "read") await flow.revealOrder(view, record)
    view = await api.readRegistration(signer, id, view.version)
  }
  console.log(`registration ${id}: registered`)
  return view
}

async function register(code, label, out) {
  const names = await config.namesSite()
  const quote = await flow.quoteOf(label)
  if (!quote) throw new Error(`${label} is not available`)
  const { years } = await api.checkCode(code)
  const draft = {
    label, links: NO_LINKS, chain: flow.chainOf(names), years: api.termYears(quote.community, years), termStart: names.termStart,
    ownerCode: flow.newOwnerCode(), terms: api.currentTerms(quote), method: "code",
  }
  const built = await flow.orderRequest(draft)
  const signer = flow.signerOf(draft.ownerCode)
  const { registrationId } = await api.registerWithCode(signer, built.request, code, names.chainId)
  await untilRegistered(signer, registrationId, flow.recordFor(draft, built, "code", 0, { registrationId, invoiceId: null }))
  const name = { name: `${label}.${names.tld}`, label, nameCode: draft.ownerCode, registrationId }
  writeFileSync(out, JSON.stringify(name, null, 2) + "\n")
  console.log(`${name.name} is registered, held by its name code`)
}

async function setLink(file, address) {
  const { nameCode } = JSON.parse(readFileSync(file, "utf8"))
  const names = await config.namesSite()
  const restored = await flow.restore(nameCode)
  if (!restored) throw new Error("the name code finds no order")
  const { record } = restored
  const { found } = await api.searchName(record.request.labelHash, record.label.length, names.chainId)
  if (found.type !== "registered" || found.records.type !== "own") throw new Error(`${record.label} has no records to edit: ${JSON.stringify(found)}`)
  const tx = await flow.saveLinks(record, names, found.records.nonce, { contact: address })
  console.log(`${record.label}.${names.tld} contact link set to ${address} in transaction ${tx}`)
}

try {
  switch (command) {
    case "register":
      await register(...args)
      break
    case "set-link":
      await setLink(...args)
      break
    default:
      throw new Error(`unknown command ${command}`)
  }
} catch (e) {
  console.error(e instanceof api.ApiError ? `error: ${e.code}, HTTP ${e.status} ${JSON.stringify(e.body)}` : e)
  process.exit(1)
}
