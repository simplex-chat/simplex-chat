// Media quality of a call from getStats of both peers, sampled while the call runs.
const {sleep} = require("./harness")

// Samples mediaStats of the peers every interval ms until stop() resolves with the samples of each peer.
function recordStats(peers, interval = 1000) {
  const samples = peers.map(() => [])
  let stopped = false
  const running = (async () => {
    while (!stopped) {
      const stats = await Promise.all(peers.map((p) => p.mediaStats().catch(() => undefined)))
      stats.forEach((s, i) => s && samples[i].push(s))
      await sleep(interval)
    }
  })()
  return {
    samples,
    stop: async () => {
      stopped = true
      await running
      return samples
    },
  }
}

const delta = (first, last, field) => (last?.[field] ?? 0) - (first?.[field] ?? 0)
const ratio = (x, y) => (y > 0 ? x / y : undefined)
const median = (xs) => {
  const s = xs.filter((x) => x !== undefined).sort((x, y) => x - y)
  return s.length ? s[Math.floor(s.length / 2)] : undefined
}
const mostFrequent = (xs) => {
  const counts = {}
  for (const x of xs) if (x !== undefined) counts[x] = (counts[x] ?? 0) + 1
  return Object.keys(counts).sort((x, y) => counts[y] - counts[x])[0]
}

// Quality of the media that one peer received (and of the video it sent) between the first and the last sample.
function summarize(samples) {
  const first = samples[0]
  const last = samples[samples.length - 1]
  if (!first || first === last) return {}
  const seconds = (last.time - first.time) / 1000
  const lossPercent = (s0, s1) => {
    const lost = delta(s0, s1, "packetsLost")
    const total = lost + delta(s0, s1, "packetsReceived")
    return total > 0 ? (100 * lost) / total : undefined
  }
  const jitterBufferMs = (s0, s1) => {
    const d = ratio(delta(s0, s1, "jitterBufferDelay"), delta(s0, s1, "jitterBufferEmittedCount"))
    return d === undefined ? undefined : d * 1000
  }
  const [v0, v1, a0, a1] = [first.videoIn, last.videoIn, first.audioIn, last.audioIn]
  const ms = (s) => (s === undefined ? undefined : s * 1000)
  const targetBitrate = median(samples.map((s) => s.videoOut?.targetBitrate))
  return {
    seconds,
    // without retransmissions, as Chrome also sends padding for bandwidth probing in retransmission packets
    videoKbps: ((delta(v0, v1, "bytesReceived") - delta(v0, v1, "retransmittedBytesReceived")) * 8) / seconds / 1000,
    fps: delta(v0, v1, "framesDecoded") / seconds,
    resolution: v1?.frameWidth ? `${v1.frameWidth}x${v1.frameHeight}` : undefined,
    codec: last.videoCodec,
    freezes: delta(v0, v1, "freezeCount"),
    freezeSeconds: delta(v0, v1, "totalFreezesDuration"),
    keyFrames: delta(v0, v1, "keyFramesDecoded"),
    plis: delta(v0, v1, "pliCount"),
    nacks: delta(v0, v1, "nackCount"),
    retransmittedPercent: ratio(100 * delta(v0, v1, "retransmittedBytesReceived"), delta(v0, v1, "bytesReceived")),
    videoLossPercent: lossPercent(v0, v1),
    videoJitterBufferMs: jitterBufferMs(v0, v1),
    audioKbps: (delta(a0, a1, "bytesReceived") * 8) / seconds / 1000,
    audioLossPercent: lossPercent(a0, a1),
    audioJitterMs: ms(a1?.jitter),
    audioConcealedPercent: ratio(100 * delta(a0, a1, "concealedSamples"), delta(a0, a1, "totalSamplesReceived")),
    rttMs: ms(median(samples.map((s) => s.pair?.currentRoundTripTime))),
    sentResolution: last.videoOut?.frameWidth ? `${last.videoOut.frameWidth}x${last.videoOut.frameHeight}` : undefined,
    targetKbps: targetBitrate && targetBitrate / 1000,
    qualityLimitation: mostFrequent(samples.map((s) => s.videoOut?.qualityLimitationReason)),
    encoder: last.videoOut?.encoderImplementation,
  }
}

const COLUMNS = {
  setup: (r) => r.timing?.connected,
  media: (r) => r.timing?.media,
  recv: (r) => r.resolution,
  fps: (r) => r.fps,
  kbps: (r) => r.videoKbps,
  "loss%": (r) => r.videoLossPercent,
  frz: (r) => r.freezes,
  "frz s": (r) => r.freezeSeconds,
  kf: (r) => r.keyFrames,
  pli: (r) => r.plis,
  nack: (r) => r.nacks,
  "rtx%": (r) => r.retransmittedPercent,
  "jb ms": (r) => r.videoJitterBufferMs,
  rtt: (r) => r.rttMs,
  "aud loss%": (r) => r.audioLossPercent,
  "conceal%": (r) => r.audioConcealedPercent,
  limit: (r) => r.qualityLimitation,
  target: (r) => r.targetKbps,
}

// rows: {scenario, peer, timing, ...summarize(samples)}
function formatTable(rows) {
  const cell = (v) => (v === undefined ? "-" : typeof v === "number" ? (Number.isInteger(v) ? String(v) : v.toFixed(1)) : String(v))
  const header = ["scenario", "peer", ...Object.keys(COLUMNS)]
  const lines = rows.map((r) => [r.scenario, r.peer, ...Object.values(COLUMNS).map((f) => cell(f(r)))])
  const widths = header.map((h, i) => Math.max(h.length, ...lines.map((l) => l[i].length)))
  const fmt = (l) => l.map((c, i) => (i < 2 ? c.padEnd(widths[i]) : c.padStart(widths[i]))).join("  ")
  return [fmt(header), widths.map((w) => "-".repeat(w)).join("  "), ...lines.map(fmt)].join("\n")
}

module.exports = {recordStats, summarize, formatTable}
