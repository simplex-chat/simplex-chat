# Sign in from the chat: open questions

Q1 to Q6 are answered in [2-decisions.md](2-decisions.md).

## Q7. The shorter texts

D2 keeps the messages and stop lines of the decision page and makes them shorter; D6 adds the keypress. Proposed, as the code has them now; URL, LINK, TEXT and N are filled in:

| Message | Text |
|---|---|
| the link, replying to `/login` | ``🔑 [Sign in](URL), then paste the code here.`` and ``All sessions of `~/.claude` switch, 2 and 5 too.`` |
| signed in | `✅ Signed in as *alice@example.com*.`, or `✅ Signed in.` |
| refused | `❌ TEXT`, Claude Code's text |
| Claude Code missing | `❌ claude is not on the service's PATH.` |
| the project folder missing | ``❌ The project folder `/Users/alice/app` is missing.`` |
| `claude auth login` exits without an error text | `❌ claude auth login ended with 3.` |
| timed out | `⏹️ Sign-in timed out.` |
| replaced | `⏹️ Replaced by a newer /login.` |
| the service stops | `⏹️ Service stopped.` |
| from an admin | `Only owners can use /login.` |
| another code is checked | `Another sign-in is finishing.` |
| usage limit, line 2 | `Send a message after the reset, or after [more usage](LINK) or /login.` |
| usage limit, line 3, while the usage menu shows | `Press Esc in its terminal to close the usage menu first.` |
| usage limit, continuing by itself | `Continues at the reset; sooner after [more usage](LINK) or /login and a message.` |
| refused sign-in | `Send /login, then a message here.` |

Recommendation: as proposed.
