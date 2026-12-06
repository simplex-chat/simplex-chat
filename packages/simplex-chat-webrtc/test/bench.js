// Measures call setup time and media quality of video calls under network conditions of the relays (Link in
// harness.js) and prints a table. Run with `npm run bench`; set FAKE_VIDEO to a .y4m or .mjpeg file to send it
// as camera video, otherwise a 720p clip is made with ffmpeg if available. Media frames are encrypted, as in the
// apps, unless BENCH_UNENCRYPTED is set.
const fs = require("fs")
const os = require("os")
const path = require("path")
const {execFileSync} = require("child_process")
const {startCall, sleep} = require("./harness")
const {recordStats, summarize, formatTable} = require("./quality")

const DURATION = +(process.env.BENCH_SECONDS ?? 20) * 1000
const RUNS = +(process.env.BENCH_RUNS ?? 1)

const SCENARIOS = [
  {name: "clean"},
  {name: "2% loss", link: {loss: 2}},
  {name: "5% loss, 80ms rtt", link: {loss: 5, delay: 35, jitter: 10}},
  {name: "1 Mbps", link: {rate: 1000}},
  {name: "path change", pathChangeAt: DURATION / 2},
]

function fakeVideo(dir) {
  if (process.env.FAKE_VIDEO) return process.env.FAKE_VIDEO
  const file = path.join(dir, "camera.mjpeg")
  try {
    // a moving test pattern with sensor noise, so that the encoder works as with a camera
    const video = "testsrc2=size=1280x720:rate=24,noise=alls=12:allf=t"
    execFileSync("ffmpeg", ["-v", "error", "-f", "lavfi", "-i", video, "-t", "10", "-q:v", "3", "-y", file])
    return file
  } catch (e) {
    console.log(`ffmpeg failed (${e.message.split("\n")[0]}), the fake camera sends its test pattern`)
  }
}

async function runScenario({name, link, pathChangeAt}, video) {
  const call = await startCall({media: "video", encrypt: !process.env.BENCH_UNENCRYPTED, link, fakeVideo: video})
  const notes = []
  try {
    const {a, b, network, timing} = call
    await call.mediaDecoded
    const recorder = recordStats([a, b])
    if (pathChangeAt) {
      await sleep(pathChangeAt)
      const from = [a.messages.length, b.messages.length]
      const changed = Date.now()
      network.down = true
      network.changePath()
      network.down = false
      await Promise.all([a.waitForState("connected", 30000, from[0]), b.waitForState("connected", 30000, from[1])])
      notes.push(`reconnected in ${Date.now() - changed} ms`)
      await sleep(DURATION - pathChangeAt)
    } else {
      await sleep(DURATION)
    }
    const [qa, qb] = (await recorder.stop()).map(summarize)
    // each row has the quality of the received video and of its sender's encoder
    const sender = ({qualityLimitation, targetKbps, sentResolution}) => ({qualityLimitation, targetKbps, sentResolution})
    const rows = [
      {scenario: name, peer: "A", timing, ...qa, ...sender(qb)},
      {scenario: name, peer: "B", timing, ...qb, ...sender(qa)},
    ]
    return {rows, notes}
  } finally {
    await call.close()
  }
}

async function main() {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), "simplex-call-bench-"))
  try {
    const video = fakeVideo(dir)
    const rows = []
    for (const scenario of SCENARIOS) {
      if (process.env.BENCH_ONLY && !scenario.name.includes(process.env.BENCH_ONLY)) continue
      for (let run = 1; run <= RUNS; run++) {
        const name = RUNS > 1 ? `${scenario.name} #${run}` : scenario.name
        const result = await runScenario({...scenario, name}, video)
        rows.push(...result.rows)
        console.log(`${name}: done${result.notes.map((n) => ", " + n).join("")}`)
      }
    }
    const s0 = rows[0]
    console.log(`\nvideo calls, ${DURATION / 1000} s each, codec ${s0?.codec}, encoder ${s0?.encoder}, sent ${s0?.sentResolution}`)
    console.log(formatTable(rows))
    console.log(
      "\nsetup/media: ms from accepting the call to both peers connected / decoding video; peer: the receiving peer;" +
        "\nkbps: video without retransmissions; rtx%: retransmissions and probing padding in received video bytes;" +
        "\nfrz: video freezes; kf: key frames; jb: average jitter buffer delay;" +
        "\nlimit: most frequent qualityLimitationReason of the sender;" +
        "\ntarget: median target bitrate of the sender's encoder"
    )
  } finally {
    fs.rmSync(dir, {recursive: true, force: true})
  }
}

main().catch((e) => {
  console.error(e)
  process.exit(1)
})
