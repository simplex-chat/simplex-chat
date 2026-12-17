# Directory search over streamed service replies: open questions

Words and paths as in [1-people.md](1-people.md). Principles first; the recommended option is first.
The numbers continue those of the streamed replies plan in simplexmq, `plans/2026-12-15-rpc-continuation/`,
whose Q7 is open there; Q4 and Q5 were questions of MCP over service RPC, which is paused (D1).

## Q8. A bound on a response, at the requester

Today: a reply is one message, so its size is bounded by the message.
With streamed replies, a reply of lines is bounded only by the exchange's 180 s, at a message for each round trip:
about 180 messages and 2.4 MB at 1 s a round trip;
about 1,800 messages and 24 MB at 100 ms.
A line is at most 65,536 bytes (R9); a reply of one object stays one message (R14).

| Option | Requester's core | A service that sends more |
|---|---|---|
| A. A line limit for each stream | cancels the request beyond it; 11 lines for a search | the app shows an error |
| B. No bound beyond the exchange's time | passes every line to the app | the app receives all lines in 180 s |

Recommendation: A. A service is not trusted with the requester's memory; a search needs 11 lines.

## Q9. An error inside a page of results

Today, in #7939: a page is one reply. After a failed request, the results shown stay
with "Search failed, tap to retry".
With streamed replies, a page can fail after some of its entries are shown.

| Option | What the person sees | Order of the lines |
|---|---|---|
| A. The entries found stay with Retry | Retry shows the rest of the page, without repeats | the page line last |
| B. The page is cleared | the search starts again from that page | either |

- A: the cursor and the count come at the end of the page, so after an error the cursor of the page before
  is kept, and Retry asks for the same page; entries already shown are skipped by their link, as #7939 skips them.

Recommendation: A. The results found are kept, as #7939 keeps them after a failed Load more.

## Q10. The base of this work: #7939

Today: #7939 by spaced4ndy is a draft, at 95283ac3a of 2026-11-06. This plan builds on:

- its core changes: service bodies, the option to answer service requests, rejection with a reason;
- its directory search and its cursor;
- its apps' search.

| Option | Branch | #7939 |
|---|---|---|
| A. Continue #7939 | `ep/directory-search` from its head, then this plan's work | reviewed with this pull request |
| B. Wait for #7939 to be merged | from master after it | merged first, as it is |

- B: this plan's changes to #7939's response and its apps' model come in a second pull request,
  after #7939 is merged, and are reviewed there.

Recommendation: A. This plan changes #7939's response and its apps' model, so one pull request reviews them once.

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
