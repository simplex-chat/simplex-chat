# Directory search over streamed service replies: open questions

Words and paths as in [1-people.md](1-people.md). The recommended option is first.
The numbers continue those of the streamed replies plan in simplexmq, `plans/2026-12-15-rpc-continuation/`;
Q4 and Q5 were questions of MCP over service RPC, which is paused (D1).

## Q6. The pictures of search results

Today, in #7939: each entry has the group's picture as the group has it, up to 12,500 characters,
and the apps show it in the row and on Open.
On the directory's listing, the pictures are 1.4 to 9.4 KB, 9.0 KB in the middle;
a page of 10 takes 7 messages (part 1, system design).
Thumbnails are measured as the same pictures cut to 4,000 bytes.

| Option | Messages for a page of 10 | All 10 shown, 1 s a round trip | At 100 ms | Pictures |
|---|---|---|---|---|
| A. As the groups have them | 7, from 6 to 8 | 8.5 s, from 7.5 to 9.5 | 0.85 s | as in #7939 |
| B. Thumbnails of up to 4,000 bytes | 4, from 3 to 4 | 5.5 s, from 4.5 to 5.5 | 0.55 s | smaller in the rows |

- In both, the first entry is shown at 2.5 s on a slow network, and at 0.25 s at 100 ms.
- B: the directory makes the thumbnails with the core's resizing ([Image.hs:219][img219]);
  the full picture is shown on Open, from the group's link data.

Recommendation: A. The rows look as in #7939, and on a network of 100 ms all 10 are shown within a second.

[img219]: ../../src/Simplex/Chat/Image.hs#L219
