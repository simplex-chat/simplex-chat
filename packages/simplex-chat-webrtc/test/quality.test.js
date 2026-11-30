const {test} = require("node:test")
const assert = require("node:assert/strict")
const {startCall, sleep} = require("./harness")
const {recordStats, summarize} = require("./quality")

test("call quality measurement", {concurrency: true}, async (t) => {
  await t.test("measures setup time and received video", async () => {
    const call = await startCall({media: "video", encrypt: true})
    try {
      const {timing} = call
      assert.ok(timing.offer <= timing.answer && timing.answer <= timing.connected, JSON.stringify(timing))
      await call.mediaDecoded
      assert.ok(timing.media > 0, "no video decoded")
      const recorder = recordStats([call.a, call.b])
      await sleep(4000)
      for (const q of (await recorder.stop()).map(summarize)) {
        assert.ok(q.fps > 5, `fps ${q.fps}`)
        assert.match(q.resolution, /^\d+x\d+$/)
        assert.match(q.codec, /VP8/)
      }
    } finally {
      await call.close()
    }
  })

  await t.test("delays and drops packets of a lossy link", async () => {
    const call = await startCall({link: {delay: 100, loss: 10}})
    try {
      await sleep(2000)
      const recorder = recordStats([call.a, call.b])
      await sleep(5000)
      for (const q of (await recorder.stop()).map(summarize)) {
        assert.ok(q.rttMs >= 200 && q.rttMs < 400, `rtt ${q.rttMs}`)
        assert.ok(q.audioLossPercent > 3 && q.audioLossPercent < 25, `audio loss ${q.audioLossPercent}%`)
      }
    } finally {
      await call.close()
    }
  })

  await t.test("limits the rate of a link", async () => {
    const call = await startCall({media: "video", link: {rate: 300}})
    try {
      await sleep(3000)
      const recorder = recordStats([call.a, call.b])
      await sleep(5000)
      for (const q of (await recorder.stop()).map(summarize)) {
        assert.ok(q.videoKbps + q.audioKbps < 300, `received ${q.videoKbps} + ${q.audioKbps} kbps`)
      }
    } finally {
      await call.close()
    }
  })
})
