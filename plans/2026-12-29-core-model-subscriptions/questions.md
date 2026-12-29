# Questions

- Q3. How do the apps turn the model on, a public option or an app-only command?
  - The core starts the model only for the apps' main start: the CLI, bots, the Node.js library,
    the notification and share extensions and the temporary database of a migration start the chat too.
  - A, recommended: an option of `/_start`, `model=on`, off by default,
    shown in the bot API docs and in the TypeScript and Python types. Bots are unaffected.
  - B: a separate command for the apps, left out of the bot API docs,
    sent after each start, with its own state across a stop and a start of the chat.
