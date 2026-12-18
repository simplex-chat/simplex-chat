# WebView for WebRTC calls in SimpleX Chat

```
npm i
npm run build
```

## Tests

End-to-end tests run two headless Chromium peers with `call.js` and simulate network outages by relaying media via UDP sockets controlled by the test:

```
npx playwright-core install chromium
npm test
```

Set `CHROME` to use another Chromium executable, and `VERBOSE=1` to log signaling and connection states.

`npm run bench` measures call setup time and media quality of encrypted video calls under network conditions simulated by the relays (loss, delay, jitter, rate limit, path change) and prints a table, in about 3 minutes. The fake camera plays a 720p clip made with `ffmpeg`, or the file in `FAKE_VIDEO` (`.y4m` or `.mjpeg`). `BENCH_ONLY` selects scenarios by name, `BENCH_SECONDS` sets the duration of each (20 by default), and `BENCH_RUNS` repeats them, as results vary between runs.

Full-stack tests in `test/fullstack.test.js` also pass call signaling via two chat cores and a local SMP server. They run when `SIMPLEX_CHAT` and `SMP_SERVER` are set to `simplex-chat` and `smp-server` executables:

```
SIMPLEX_CHAT=path/to/simplex-chat SMP_SERVER=path/to/smp-server npm test
```
