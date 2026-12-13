# Pictures decoded in a sandbox: decisions

The user's decisions, made in the conversation of this work from 2026-11-27 to 2026-12-13.

## Scope

### D1. Pictures from others and from other apps decoded only in the sandbox
- Decision: every picture whose bytes the app did not make is decoded only in the core's sandbox,
  and the apps get these pictures from the core.
- Shapes: R1, R2

### D2. Order of work
- Decision: the picture sandbox first, then link previews in the core, then videos;
  video work waits until both are merged.
- Shapes: none in this plan

### D3. A new implementation
- Decision: the earlier branches are kept as they are; this work restarts from master with this plan,
  and takes parts from those branches only where they fit it.
- Shapes: R9

## Isolation

### D4 (S2). In the app's process
- Decision: software isolation inside the app's process on every platform.
- Shapes: R1

### D5 (S3). wasm2c
- Decision: the sandbox is a WebAssembly module translated to C by wasm2c, on every platform.
- Shapes: R1, R10

### D6 (S1). A deadline in proportion to pixels
- Decision: a call's CPU time is bounded by a deadline in proportion to the picture's pixels,
  without a count of work in the module.
- Shapes: R5

### D7. Guard pages
- Decision: memory accesses are checked by guard pages where the address space allows,
  with the Extended Virtual Addressing entitlement in the iOS app and share extension; 32-bit builds keep bounds checks.
- Shapes: R5, R8

## Quality and speed

### D8. Master's pipeline in one sandbox call
- Decision: master's whole picture pipeline (decode, resize, sharpen, size and quality search, encode),
  with its parameters, runs in one sandbox call.
- Shapes: R3, R8

### D9. Master's quality
- Decision: sent pictures and previews keep master's quality on every path;
  a degradation is accepted only as a trade-off the user has understood.
- Shapes: R3

### D10 (V1). Share-sheet previews
- Decision: the share sheet's previews are accepted as measured:
  higher than master's on 15 of 25 test pictures and lower on 10, median +0.08.
- Shapes: R3, R4

### D11. Faster than before
- Decision: preparing pictures is faster than before this work;
  library patches are kept only where their gain is measurable.
- Shapes: R8

## Share extension

### D12 (Q8). Large pictures within the extension's memory
- Decision: large TIFFs and progressive JPEGs shared from other apps are prepared within the extension's memory.
- Shapes: R4

### D13 (Q7). Send as file
- Decision: a picture too large to prepare in the share extension is offered to send as a file, with Cancel.
- Shapes: R4

## How the change is made

### D14. Third-party code and generated code
- Decision: third-party code only as git submodules; generated code is not committed without the user's agreement.
- Shapes: R10

### D15. Pull requests
- Decision: pull requests prepared by agents do not move code from one place to another; renaming a file is allowed.
- Shapes: R9

### D16. Simplicity over size
- Decision: minimalism and simplicity are the goal, not a number of lines;
  every change is checked for duplication and kept close to master's code,
  and existing APIs change only where necessary.
- Shapes: R9

### D17 (Q3). The sandbox in cbits/media-sandbox
- Decision: the sandbox is `cbits/media-sandbox` at the top level of simplex-chat, compiled by the core's library;
  its libraries are git submodules there.
- Shapes: R9, R10

### D18 (Q2). The earlier pull requests stay open
- Decision: simplex-chat #8315 and hs-jpeg-turbo #4 stay open until this work is merged.
- Shapes: none in this plan

### D19 (Q1). The module generated in each build
- Decision: the module's C is generated during each build of the core, from the submodules and patch files,
  without a cache: the generation took 32–102 s in CI.
- Shapes: R10
